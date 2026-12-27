#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# local-glob-slot-01.t — task #2080: `local *name = REF` localizes ONLY the
# slot REF names.
#
# perl replaces one slot of the glob and leaves the others alone.  PCL cleared
# all four, which is right for bare `local *name` and for `local *name =
# *other` and wrong for every reference form — and the slot it wrongly cleared
# most often was `@_`:
#
#     sub f { my $w = shift; local *_ = \my $a; ... foreach (@_) ... }
#
# is the opening of core File::Find's `_find_opt`, so `find(sub {...}, $dir)`
# called `wanted` ZERO times and said nothing.  `File::Find` is in most
# distributions' test suites, so this was a wide silent wrong.
#
# THE ONE READING is `%p-glob-rhs-slot-kind` — the classification
# `%p-glob-assign-slots` already made to decide WHERE to store, lifted out so
# `local` can ask it BEFORE the assignment.  All three localizers
# (p-local-glob, p-local-glob-if, p-local-glob-dynamic) consult it.
# p-local-glob gained the RHS in the same argument slot its two siblings
# already had it in, so the codegen's wrapping `let` + separate
# `p-glob-assign` first body form is gone: the macro is what knows that the
# RHS must be evaluated before the slots are touched.
#
# A second bug fell out of the same read (rule 12): `%p-glob-clear` unbound the
# CODE slot's function but left its `*p-declared-subs*` entry, so inside a bare
# `local *X` the guard `defined &X` was TRUE with nothing to call.  Save and
# restore had always carried that entry; only the clear half was missing.
#
# Every expectation is the live `perl` answer.  Inverse-verified on a 5ce155cb
# extraction: rows 1 and 3-5 fail there (row 2's file dies outright).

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
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub both_agree {
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, $desc);
}

# ONE glob name, so the rows really ask "what happened to the OTHER slots".
my $GLOB = <<'P';
our $X = "s-outer"; our @X = (1, 2, 3); our %X = (k => "v"); sub X { "f-outer" }
sub show { "\$X=$X \@X=@X \%X=" . join(",", map {"$_=$X{$_}"} sort keys %X)
         . " X()=" . X() }
our $Y = "s-other"; our @Y = (9); sub Y { "f-other" }
P

both_agree($GLOB . <<'P', 'each of the five reference forms replaces ONE slot');
print "0 ", show(), "\n";
{ local *X = \my $s; $s = "s-in"; print "1 ", show(), "\n"; }
{ local *X = \my @a; @a = (7, 8); print "2 ", show(), "\n"; }
{ local *X = \my %h; $h{n} = 1;   print "3 ", show(), "\n"; }
{ local *X = sub { "f-mock" };    print "4 ", show(), "\n"; }
{ local *X = \&Y;                 print "5 ", show(), "\n"; }
print "6 ", show(), "\n";
P

both_agree($GLOB . <<'P', 'glob-to-glob and bare local still take the WHOLE glob');
{ local *X = *Y; print "1 \$X=", (defined $X ? $X : "U"), " \@X=@X X()=", X(), "\n"; }
{ local *X;      print "2 \$X=", (defined $X ? $X : "U"), " \@X=", scalar(@X),
                       " X()=", (defined &X ? X() : "gone"), "\n"; }
print "3 ", show(), "\n";
P

both_agree(<<'P', '@_ survives `local *_ = \my $a` — the File::Find opening');
sub argtest { local *_ = \my $t; return scalar(@_) . ":" . ($_[0] // "U") }
print "1 ", argtest("p", "q"), "\n";
sub inner2 { return scalar(@_) }
sub outer2 { local *_ = \my $u; return &inner2 }
print "2 ", outer2(1, 2, 3), "\n";
sub h { local *_; return scalar(@_) }
print "3 ", h(1, 2, 3), "\n";
sub g { local $_ = "topic"; return scalar(@_) }
print "4 ", g(1, 2), "\n";
P

both_agree(<<'P', 'the test-mock idiom leaves the package scalar and array alone');
our $Cfg = "cfg"; our @Cfg = ("a"); sub Cfg { "real" }
{ local *Cfg = sub { "stub" }; print "1 ", Cfg(), " $Cfg @Cfg\n"; }
print "2 ", Cfg(), " $Cfg @Cfg\n";
my $cr = sub { "byref" };
{ local *Cfg = $cr; print "3 ", Cfg(), " $Cfg @Cfg\n"; }
print "4 ", Cfg(), " $Cfg @Cfg\n";
P

# ACCEPTANCE: core File::Find, which opens `_find_opt` with the broken shape.
both_agree(<<'P', 'core File::Find: find() visits every entry');
use File::Find;
my $root = "/tmp/pcl-s492b-find-$$"; mkdir $root; mkdir "$root/d";
for my $f ("$root/1.txt", "$root/d/2.txt") { open(my $o, ">", $f) or die; close $o }
my (@a, @b, @d);
find(sub { push @a, $_ }, $root);
find(sub { push @b, $File::Find::name if -f }, $root);
find({ wanted => sub { push @d, $File::Find::name if -f $File::Find::name },
       no_chdir => 1 }, $root);
print "1 all=", scalar(@a), " [@{[sort @a]}]\n2 files=", scalar(@b),
      "\n3 no_chdir=", scalar(@d), "\n";
unlink "$root/1.txt", "$root/d/2.txt"; rmdir "$root/d"; rmdir $root;
P

# A GLOB ALIAS SHARES THE GLOB'S BODY (#7993): a slot REPLACED through either
# name is seen through both.  On the base (eb0cd5693) all four rows fail; the
# fifth is the control that must not move -- one slot assigned is no alias.
both_agree(<<'P', '#7993: a reference assigned through a glob alias reaches the other name');
our ($y, @y, %y, $z); sub show { ($y // "U") . " @y " . ($y{k} // "U") . " " . (defined &y ? &{"y"}() : "none") }
*A = *y; my $v = "one"; *A = \$v; *A = [1, 2]; *A = { k => 3 }; *A = sub { "sub" };
print "1 ", show(), "\n"; *y = \"back"; our $A; print "2 $A\n";
*B = *A; *B = \"chain"; print "3 $y $A\n";
*A = *z; *A = \"left"; print "4 $y $z\n";
{ my $g = \*y; *$g = \"ref"; our $B; print "5 $y $B\n"; }
*N = *never; our (@N, @never); @N = (4, 5); print "6 @never\n";
undef *B; *B = \"own"; print "7 $y\n";
P

both_agree(<<'P', '#7993: `local *SYM = *{"PKG::name"}; *SYM = REF` installs into PKG (a template module\'s way)');
sub install { my ($dest, %h) = @_;
  for my $name (sort keys %h) { my $val = $h{$name};
    local *SYM = *{"${dest}::$name"};
    if (ref $val) { *SYM = $val } else { *SYM = \$val } } }
install("T1", name => "Bob", list => [1, 2], hash => { k => "v" }, code => sub { "c@_" });
print "1 ", eval('package T1; "$name @list $hash{k} " . code(7)'), "\n";
install("T1", name => "Eve"); print "2 ", eval('package T1; $name'), "\n";
our ($SYM, @SYM); print "3 ", $SYM // "U", " [@SYM]\n";
P

both_agree(<<'P', '#7993: the end of a `local` puts the alias back, with what the other name holds then');
our ($A, $y) = ("a", "y"); { local *A = *y; *A = \"in"; print "1 $A $y\n"; } print "2 $A $y\n";
*A = *y; { local *A = \"slot"; print "3 $A $y\n"; } print "4 $A $y\n";
{ local *A; *y = \"new"; print "5 ", $A // "U", " $y\n"; } print "6 $A $y\n";
*A = \"after"; print "7 $y\n";
P

both_agree(<<'P', '#7993: a handle opened through a glob alias is the other name\'s too');
sub openit { local *F = shift; open(F, "<", \"line1\nline2\n") or die }
openit(*IN); print "1 ", scalar(<IN>); print "2 ", scalar(<IN>); close IN;
P

both_agree(<<'P', '#7993 control: one slot assigned is an import, no alias; a stash delete ends one');
{ package Ex; our $x = "ex"; sub f { "f1" } } *f = \&Ex::f; *x = \$Ex::x;
*f = sub { "f2" }; *x = \"mine"; our $x; print "1 ", f(), Ex::f(), " $x $Ex::x\n";
our $y = "old"; *A = *y; delete $main::{y}; *{"main::y"} = \"fresh"; our $A; print "2 $A ${'main::y'}\n";
P

# `local` of ONE variable of an aliased glob localizes the slot of the shared
# body (#8230): the other name reads the local value and both get the old one
# back.  On e244f692c only the name written in the `local` changed.
both_agree(<<'P', '#8230: local $A / @A / %A on a glob alias is seen through the other name, and ends for both');
our ($y, @y, %y) = ("old"); @y = (1); %y = (k => "o"); *A = *y; our ($A, @A, %A); sub rd { "$y @y $y{k}" }
{ local $A = "l"; local @A = (7, 8); local %A = (k => "h"); print "1 ", rd(), "\n"; $y .= "w"; push @y, 9; print "2 $A @A\n"; } print "3 ", rd(), " $A @A $A{k}\n";
{ local $y = "m"; print "4 $A\n"; { local $A = "n"; { local $y = "o"; print "5 $A\n"; } print "6 $y $A\n"; } print "7 $y $A\n"; } print "8 $y $A\n";
eval { local $A = "d"; die "x\n" }; print "9 $A $y\n"; sub rec { my $n = shift; local $A = $n; $n ? rec($n - 1) . $y : $y } print "10 ", rec(3), " $y\n";
for my $c (0, 1) { local $A = "c" if $c; print "11 $A $y\n"; } eval q{local $A = "ev"; print "12 ", rd(), "\n"}; print "13 $A $y\n";
P

both_agree(<<'P', '#8230: a chain, a glob replaced inside the scope, a my of the same name; a slot alias stays one name\'s');
our ($A, $B, $y) = (1, 2, "old"); *A = *y; *B = *A; { local $B = "b"; print "1 $A $B $y\n"; } print "2 $A $B $y\n";
{ local $A = "k"; my $new = "n"; *A = \$new; print "3 $A $y\n"; } print "4 $A $y\n";
{ my $y = "my"; local $A = "g"; print "5 $y $main::y\n"; } our ($S, $t) = (0, "t"); *S = \$t; { local $S = "s"; print "6 $S $t\n"; } print "7 $S $t\n";
undef *B; { local $B = "own"; print "8 $A $B\n"; } print "9 $y\n";
P

# A glob alias made and left in a LOOP: every ended scope whose glob had been
# taken as a value (a `*S = REF' answers the glob) used to leave one more name
# in the body of the aliased glob, and a replaced slot is stored under every
# name: 200,000 rounds took hours.  The values of ended scopes share one name.
both_agree(<<'P', '#7993: glob values taken in aliased scopes stay one body, and keep it when the name leaves');
our ($v, $other) = ("old", "oth"); my @g; sub vals { join " ", map { ${*{$_}} } @g }
for my $i (1 .. 3) { my $x = "x$i"; local *S = *v; *S = \$x; push @g, *S } print "1 $v ", vals(), "\n";
{ my $y = "new"; *v = \$y } print "2 $v ", vals(), "\n";
*v = *other; print "3 $v ", vals(), "\n";
${*{$g[1]}} = "kept"; print "4 $v ", vals(), "\n";
P

# The body must not grow with the rounds, and THAT is measured: each loop at N
# and at 8N rounds in one program, t(8N) <= 24 x t(N) + 0.02 s, N = 250.  Read
# with this program: LINEAR (ten runs, box loaded) 8.0 to 9.4; the tree before
# #7993's fix 59.5 and 60.0.  Why 8N: a round costs more as N grows (#8461), so
# a linear loop reads above its nominal factor -- at N against 4N a CI runner
# read 6.7 against a bound of 6 (#8870); 8N puts the growing body so far away
# that the bound stands more than a factor two from both.  Why N = 250: at 500
# the growing body needs 42 s for its 8N loops, at 250 it needs 9.
# Both times come from the same machine and the same run, so a slow one moves
# both (#8460: a bound of 8 x perl + 0.5 s was an absolute half second, perl
# needing 9 ms).  The best of five runs of each loop drops the runs a collection
# or another process hit; no new run starts after five seconds, so a body that
# does grow is measured once.
my $loops = <<'P';
use Time::HiRes qw(time); my $f = sub { 1 }; my $n = 250; my $start = time; my @best;
my @loops = (
  sub { for my $i (1 .. $_[0]) { my $v = $i; local *S = *{"Pk::v"}; *S = \$v } },
  sub { for my $i (1 .. $_[0]) { local *S = *Pk::c; *S = $f } },
  sub { for my $i (1 .. $_[0]) { my $v = $i; local *{"S"} = *Pk::d; *S = \$v } },
  sub { *T = *Pk::n; for my $i (1 .. $_[0]) { local *S = *T; local *T = *S; *T = \$i } },
  sub { *a1 = *b1; for my $i (1 .. $_[0]) { *a1 = *b1; *b1 = *a1; *a1 = \$i } },
);
for my $run (1 .. 5) {
  for my $size (0, 1) {
    for my $k (0 .. $#loops) {
      my $t0 = time; $loops[$k]->($size ? 8 * $n : $n); my $t = time - $t0;
      $best[$size][$k] = $t if !defined $best[$size][$k] || $t < $best[$size][$k];
    }
  }
  last if time - $start > 5;
}
my @sum = (0, 0); for my $size (0, 1) { $sum[$size] += $_ for @{$best[$size]} }
printf "%s %.4f %.4f\n", ${"Pk::v"} + ${"Pk::d"}, @sum;
P
my ($perl_v)               = split ' ', `perl @{[ write_pl($loops) ]} 2>&1`;
my ($pcl_v, $t_n, $t_8n)   = split ' ', run_cl($loops);
is($pcl_v, $perl_v, 'loops of aliased scopes end with perl\'s values');
my $timed = 2 == grep { defined && /^\d+\.\d+$/ } $t_n, $t_8n;
ok($timed && $t_n > 0 && $t_8n <= 24 * $t_n + 0.02,
   sprintf('#7993 scaling: a glob body does not grow with the rounds of a loop: t(8N) <= 24 x t(N) + 0.02 s (t(N) %s s, t(8N) %s s)',
           $t_n // 'NEVER', $t_8n // 'NEVER'));
