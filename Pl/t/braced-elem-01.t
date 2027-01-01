#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# braced-elem-01.t -- task #3864: `${name{KEY}}` / `${name[IDX]}` /
# `@{name[LIST]}` / `@{name{LIST}}` in CODE are the element / slice
# `$name{KEY}` ... (toke.c S_scan_ident: an identifier followed by `{` or `[`
# inside `${...}` is the subscripted variable), not a call of `name`.  PPI
# builds Word + Block / Constructor inside the deref block, so PCL emitted a
# call and died "Undefined subroutine &P::Q::L called" (Log::Log4perl's
# Logger.pm:731 `${Log::Log4perl::Level::LEVELS{$cust_prio}}`).  The fix is
# the `${name}` collapse's sibling in Pl::PExpr (_block_word_subscript).
# A quote-like NAME (`${m{q}}`) is PPI's lexing question, task #4102.
# `${sub {...}}` stays the deref of an anonymous sub: toke.c excludes exactly
# that name for the `{` spelling (r15); a declared sub or another keyword name
# is the element (r16).
# r17-r22 (task #4140): the same spellings INTERPOLATED -- `"@{name[0,2]}"`
# reached the string scanner's `@{ EXPR }` arm, which compiles only the guts
# (`name[0,2]`, a call); the reference now goes WHOLE through the pipeline
# when the block is the collapse's shape.  `"@{[ nm() ]}"` stays a call.
# Every expected value is perl's own: the program runs under perl AND pcl and
# each row compares its line.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);

my $project_root = "$RealBin/../..";
my $pcl_bin      = "$project_root/runpcl";

plan skip_all => "runpcl not found" unless -x $pcl_bin;
plan skip_all => "sbcl not found"   unless `which sbcl 2>/dev/null`;

my $prog = <<'PERL';
package P::Q; our %L = (5 => 'five'); our @A = (7, 8);
package main;
print "r1 ", (${P::Q::L{5}} // 'U'), "\n";
my %h = (k => 'v'); print "r2 ", ${h{k}}, "\n";
print "r3 ", ${P::Q::A[1]}, "\n";
our @a = (4, 5, 6); print "r4 ", join(",", @{a[0,1]}), "\n";
print "r5 ", ${ h{k} }, "\n";
${h{new}} = 9; print "r6 $h{new}\n";
my @l = (1, 2, 3); print "r7 ${l[2]}\n";
my $c = sub { ${h{k}} . ${l[0]} }; print "r8 ", $c->(), "\n";
print "r9 ", join(",", @{h{'k','new'}}), "\n";
my $x = 3; my $d = sub { ${x} }; print "r10 ", $d->(), "\n";
print "r11 ${h{k}}\n";
sub f { my %z = (q => 'r'); return ${z{q}} } print "r12 ", f(), "\n";
my $i = 1; print "r13 ", ${l[$i + 1]}, "\n";
our %g = (a => 1); { no strict 'refs'; print "r14 ", ${g{a}}, "\n"; }
our %sub = (7 => 'x'); print "r15 ", (eval { ${sub{7}} } ? "elem" : ($@ =~ /^Not a SCALAR reference/ ? "anon-sub deref" : "?")), "\n";
sub kk { 1 } our %kk = (1 => 'h'); our %do = (1 => 'd'); print "r16 ", ${kk {1}}, ${do{1}}, "\n";
print "r17 @{a[0,2]} @{h{'k','new'}}\n";
print "r18 @{P::Q::A[1,0]} ${P::Q::A[0]} ${P::Q::L{5}}\n";
print qq{r19 @{ l[1,2] } @{a[0..1]}\n};
my $s = "x4 6y"; (my $t = "Z") =~ s/Z/@{l[2,0]}/; print "r20 ", ($s =~ /@{a[0,2]}/ ? "m" : "n"), " $t\n";
sub nm { "CALLED" } our @nm = (1, 2); print "r21 @{nm[1,0]} @{[ nm() ]} ${\ nm()}\n";
{ local $" = "-"; print "r22 @{l[0,1,2]}\n"; }
our %m = (q => 'r'); our %s = (x => 'sx'); print "r23 ", ${m{q}}, ${s{x}}, "\n";
our @y = (5, 6, 7); our @q = (10, 20, 30); print "r24 ", ${y[1]}, " ", join(",", @{q[1,2]}), "\n";
our %tr = (k => 'trk'); our %qq = (a => 'qqa'); print "r25 ", ${tr{k}}, ${ qq{a} }, "\n";
sub g26 { my %m = (q => 'lex'); return ${m{q}} } $_ = "q"; print "r26 ", g26(), " ", (m{q} ? "match" : "no"), "\n";
# r27-r32 (#9270): the same of a FILE lexical in a named sub -- the spelling is a use of the container
{ package Q1; my @fa = (7, 8, 9); my %fh = (k => 'K', l => 'L'); my $i = 1; my $fa = [5, 6]; my $fh = { k => 'rk' };
  sub g27 { ${fa[1]} . ${fh{k}} . ${fa[$i + 1]} } print "r27 ", g27(), "\n";
  sub g28 { join ',', @{fa[0, 1]}, @{fh{qw(k l)}} } print "r28 ", g28(), "\n";
  sub g29 { my @own = (1); sub h29 { ${fh{l}} . ${$fa}[1] . ${$fh}{k} . $#{fa} } h29() } print "r29 ", g29(), "\n";
  sub g30 { ${fa[0]} = 'w'; "$fa[0]" } print "r30 ", g30(), " $fa[0]\n"; }
{ my @fb = (3, 4); package Q2; sub g31 { ${fb[1]} } package main; print "r31 ", Q2::g31(), "\n"; }
{ our %gl = (k => 'G'); sub r32 { local ${gl{k}} = 'L'; s32() } sub s32 { ${gl{k}} } print "r32 ", r32(), s32(), "\n"; }
# r33-r35 (#6662): a `state` variable and a name re-declared in an anonymous sub or a map block
{ use feature 'state'; no strict 'refs'; sub g33 { state @sa = (1, 2); state $sx = 5; state %sh = (k => 1); ${sh{k}}++; ${sx}++; push @{sa}, 3;
  package Foo33; ${sx}++; return "${sx} " . ${sx} . $#{sa} . ${sa[1]} . ${sh{k}} . ${sa}[2] } package main; g33(); print "r33 ", g33(), "\n"; }
{ my $y = 1; my @b = (1); my $c = sub { my $y = 2; my @b = (1, 2, 3); return ${y} . $#{b} . ${b[1]} . ${b}[2] . "${y}${b[0]}" }; print "r34 ", $c->(), $y, "@b\n"; }
{ my @b = (1); print "r35 ", join(',', map { my @b = ($_, 7); ${b[1]} . ${b}[0] . $#{b} } 1, 2), " ${b[0]}[1] @{b[0,0]}{k}\n"; }
PERL

# r23-r26 (#4102, s532e): a quote-like operator's NAME as the name of the
# element -- PCL's PPI lexes the word after `${` / `@{` as a Word when a
# subscript follows (docs/ppi-upstream-bugs.md §61), and the collapse above
# takes it; `m{q}` outside a deref block is still a match (r26).
my @labels = map { "r$_" } 1 .. 35;
plan tests => scalar(@labels);

my ($fh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $fh $prog;
close $fh;
my $perl = `perl $pl 2>&1 </dev/null`;
my $pcl  = `$pcl_bin $pl 2>&1 </dev/null`;

sub line_of {
  my ($out, $label) = @_;
  my ($l) = $out =~ /^(\Q$label\E\b.*)$/m;
  return $l // "<no line for $label>";
}
for my $label (@labels) {
  my $want = line_of($perl, $label);
  is(line_of($pcl, $label), $want, "$label (perl: $want)");
}
