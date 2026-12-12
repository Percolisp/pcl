#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# method-dispatch-01.t: what method dispatch must still answer after #73's
# speed work, and SUPER::'s resolution order (#533).
#
# #73 (s446m) put a FAST PATH in p-method-call (a plain method name found in
# the invocant's own class package returns straight away) and memoized the two
# lookups a dispatch repeats (class name -> CL package, method name -> pl-NAME
# symbol name).  Nothing about the RESOLUTION is cached, deliberately: perl
# programs redefine methods, glob-assign them and rewrite @ISA at run time, and
# every one of those must be visible on the very next call.  The first family
# below is that requirement, row by row.
#
# The second family is #533: a SUPER:: call whose parent chain has nothing
# finishes its lookup the way any other method call does -- UNIVERSAL and
# UNIVERSAL's own @ISA, then the isa/can/DOES built-ins, then import/unimport
# as no-ops, then AUTOLOAD in the PARENTS (with $AUTOLOAD spelled
# Current::SUPER::method), and only then a perl-shaped, trappable
# "Can't locate object method".  It used to die with a raw CL error --
# `No SUPER::isa found from Solo` -- that no eval could recognise.
#
# EVERY expected string below is real perl's output for the same program
# (perl 5.40.3), taken before the change.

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

plan skip_all => "pl2cl not found" if ! -x $pl2cl;
plan skip_all => "sbcl not found"  if ! `which sbcl 2>/dev/null`;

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
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

plan tests => 10;

# ── 1. dispatch stays live under runtime redefinition (#73) ───────────────
# One SBCL launch: each line is one requirement the fast path must not break.
my $redef = <<'EOF';
package P1; sub hello { "P1" } sub new { bless {}, shift }
package P2; sub hello { "P2" }
package Kid; sub new { bless {}, shift }
package main;
@Kid::ISA = ('P1');
my $k = Kid->new;
print "1 ", $k->hello, "\n";
@Kid::ISA = ('P2');
print "2 ", $k->hello, "\n";
*Kid::hello = sub { "own" };
print "3 ", $k->hello, "\n";
*Kid::hello = sub { "own2" };
print "4 ", $k->hello, "\n";
print "5 ", ($k->can('hello') ? "can" : "no"), " ", ($k->isa('P2') ? "isa" : "no"), "\n";
my $r = P1->new; print "6 ", $r->hello, "\n";
bless $r, "P2";  print "7 ", $r->hello, "\n";
bless $r, "Kid"; print "8 ", $r->hello, "\n";
my $cn = "P1"; print "9 ", $cn->hello, "\n";
$cn = "P2";    print "10 ", $cn->hello, "\n";
EOF
is(run_cl($redef),
   "1 P1\n2 P2\n3 own\n4 own2\n5 can isa\n6 P1\n7 P2\n8 own2\n9 P1\n10 P2\n",
   'dispatch follows @ISA edits, glob-assigned and REdefined methods, and rebless');

# A leaf class (empty @ISA, the CLOS branch) redefined after its first call,
# and a package that exists only because something was blessed into it.
my $leaf = <<'EOF';
package Leaf; sub new { bless {}, shift } sub v { "leaf" }
package main;
my $lf = Leaf->new;
print "1 ", $lf->v, "\n";
*Leaf::v = sub { "leaf2" };
print "2 ", $lf->v, "\n";
my $only = bless {}, "OnlyBlessed";
my $e = eval { $only->nope }; print "3 ", ($@ ? "died" : "ok:$e"), "\n";
*OnlyBlessed::nope = sub { "now-here" };
print "4 ", $only->nope, "\n";
package Odd; sub new { bless {}, shift } sub push { "odd-push" } sub print { "odd-print" }
package main;
my $od = Odd->new; print "5 ", $od->push, " ", $od->print, "\n";
my $bad = eval { $od->pop }; print "6 ", ($@ ? "died" : "ok:$bad"), "\n";
EOF
is(run_cl($leaf),
   "1 leaf\n2 leaf2\n3 died\n4 now-here\n5 odd-push odd-print\n6 died\n",
   'leaf class redefined after its first call; bless-only package; builtin-named methods');

# Two levels of inheritance, shadowed at the MIDDLE level at run time, plus the
# qualified spellings that must keep bypassing the fast path.
my $deep = <<'EOF';
package A1; sub new { bless {}, shift } sub w { "A1" }
package B1; our @ISA = ('A1');
package C1; our @ISA = ('B1');
package main;
my $c1 = bless {}, "C1"; print "1 ", $c1->w, "\n";
*B1::w = sub { "B1" };   print "2 ", $c1->w, "\n";
print "3 ", ($c1->UNIVERSAL::isa('A1') ? "y" : "n"), " ", $c1->A1::w, "\n";
print "4 ", "A1"->w, " ", "main::A1"->w, "\n";
EOF
is(run_cl($deep), "1 A1\n2 B1\n3 y A1\n4 A1 A1\n",
   'inherited method shadowed at the middle level; UNIVERSAL:: and PKG:: qualified calls');

# ── 2. SUPER:: resolution order (#533) ────────────────────────────────────
my $super_universal = <<'EOF';
package Solo;
sub new { bless {}, shift }
sub tisa  { $_[0]->SUPER::isa('Solo')  ? "y" : "n" }
sub tcan  { $_[0]->SUPER::can('tisa')  ? "y" : "n" }
sub tdoes { $_[0]->SUPER::DOES('Solo') ? "y" : "n" }
sub tmiss { my $r = eval { $_[0]->SUPER::nope }; $@ ? "die" : "ok:$r" }
sub timp  { my $r = eval { $_[0]->SUPER::import }; $@ ? "die" : "ok" }
package main;
my $s = Solo->new;
print "1 ", $s->tisa, "\n";
print "2 ", $s->tcan, "\n";
print "3 ", $s->tdoes, "\n";
print "4 ", $s->tmiss, "\n";
print "5 ", $s->timp, "\n";
EOF
is(run_cl($super_universal), "1 y\n2 y\n3 y\n4 die\n5 ok\n",
   'SUPER:: from a package with no @ISA reaches UNIVERSAL (isa/can/DOES), import is a no-op, a real miss dies');

# The die is perl-shaped and trappable, and it names the CURRENT class.
my $super_die = <<'EOF';
package Base; sub new { bless {}, shift } sub hello { "base" }
package Kid2; our @ISA = ('Base');
sub hello { "kid" }
sub thello { $_[0]->SUPER::hello }
sub tisa   { $_[0]->SUPER::isa('Base') ? "y" : "n" }
sub tmiss  { eval { $_[0]->SUPER::nope }; $@ }
package main;
my $k = bless {}, "Kid2";
print "1 ", $k->thello, "\n";
print "2 ", $k->tisa, "\n";
my $err = $k->tmiss;
print "3 ", ($err =~ /^Can't locate object method "nope" via package "Kid2"/ ? "shaped" : "RAW:$err"), "\n";
EOF
is(run_cl($super_die), "1 base\n2 y\n3 shaped\n",
   'SUPER:: finds the parent, still reaches UNIVERSAL::isa, and a miss dies perl-shaped naming the current class');

# A parent's own isa outranks UNIVERSAL's; AUTOLOAD in the parent chain answers
# a missing SUPER:: method, with perl's $AUTOLOAD spelling; and UNIVERSAL's own
# @ISA is searched.
my $super_rest = <<'EOF';
package B2; sub isa { "parent-isa" }
package K2; our @ISA = ('B2'); sub new { bless {}, shift }
sub t { $_[0]->SUPER::isa('whatever') }
package B3; our $AUTOLOAD;
sub AUTOLOAD { my $n = $AUTOLOAD; return if $n =~ /DESTROY$/; "auto[$n]" }
package K3; our @ISA = ('B3'); sub new { bless {}, shift }
sub t { $_[0]->SUPER::zork }
package LastChance; sub lastditch { "last" }
package UNIVERSAL; our @ISA = ('LastChance');
package Solo2; sub new { bless {}, shift } sub t { $_[0]->SUPER::lastditch }
package main;
print "1 ", K2->new->t, "\n";
print "2 ", K3->new->t, "\n";
print "3 ", Solo2->new->t, "\n";
EOF
is(run_cl($super_rest), "1 parent-isa\n2 auto[K3::SUPER::zork]\n3 last\n",
   "a parent's own isa wins over UNIVERSAL's; parent-chain AUTOLOAD answers with \$AUTOLOAD = Current::SUPER::method; UNIVERSAL's own \@ISA is searched");

# ── 3. the no-op import/unimport RESULT is the EMPTY LIST (#534) ───────────
# All four arms that answer "no such import/unimport method" (p-method-call's
# three -- MRO exhausted, unknown package, @ISA walk exhausted -- and
# %pcl-super-fallback) used to return a p-flatten-marker wrapping an empty
# array.  A marker is recognised only by the argument-SPREADING walkers
# (push/unshift/p-flatten-args/%p-collect-list); EVERY other list consumer
# reaches its scalar arm, so a bare one was stored as ONE element.  The
# discriminating measurement (an instrumented arm printing *wantarray*) said
# `t` at every one of them: the context read was never the bug, the VALUE was.
# One shared helper now answers all four with an empty VECTOR -- the shape
# `sub { return () }` yields, which spreads correctly in every consumer.
# Every expected string is real perl 5.40.3's output for the same program.
my $import_empty = <<'EOF';
package Q4; sub new { bless {}, shift }
package main;
my @r = Q4->import;              print "1 ", scalar(@r), "\n";
my @s = Q4->new->unimport;       print "2 ", scalar(@s), "\n";
my ($p) = Q4->import;            print "3 ", (defined $p ? "def" : "undef"), "\n";
my $v = Q4->import;              print "4 ", (defined $v ? "def" : "undef"), "\n";
my $n = 0; for my $q (Q4->import) { $n++ }  print "5 ", $n, "\n";
my %h = (Q4->import);            print "6 ", scalar(keys %h), "\n";
print "7 [", join(",", Q4->import), "]\n";
print "8 [", Q4->import, "]\n";
sub relay { return Q4->import } my @g = relay();  print "9 ", scalar(@g), "\n";
my @u = (Q4->import, "z");       print "10 ", scalar(@u), " @u\n";
my @e; push @e, Q4->import;      print "11 ", scalar(@e), "\n";
EOF
is(run_cl($import_empty),
   "1 0\n2 0\n3 undef\n4 undef\n5 0\n6 0\n7 []\n8 []\n9 0\n10 1 z\n11 0\n",
   '#534 a no-op ->import/->unimport is the EMPTY LIST in every list consumer, undef in scalar');

# The other three arms: an UNKNOWN package, the @ISA-walk exhaustion, and
# %pcl-super-fallback (`$self->SUPER::import` with nothing above).
my $import_arms = <<'EOF';
package Base9; sub new { bless {}, shift }
package Kid9;  our @ISA = ('Base9');
sub si { my $s = shift; my @r = $s->SUPER::import();   return scalar(@r) }
sub su { my $s = shift; my @r = $s->SUPER::unimport(); return scalar(@r) }
package main;
my @a = Never::Heard::Of::It->import;     print "1 ", scalar(@a), "\n";
my @b = Never::Heard::Of::It->unimport;   print "2 ", scalar(@b), "\n";
print "3 ", Kid9->new->si, "\n";
print "4 ", Kid9->new->su, "\n";
my @c = Base9->import(qw(x y));           print "5 ", scalar(@c), "\n";
EOF
is(run_cl($import_arms), "1 0\n2 0\n3 0\n4 0\n5 0\n",
   '#534 the unknown-package, @ISA-exhausted and SUPER:: arms answer the same empty list');

# ── 4. a QUALIFIED SUPER:: call (#6305, s550b) ─────────────────────────────
# perl's gv_fetchmethod rule: the method is the part after the LAST "::";
# a class part that ENDS in "::SUPER" searches the parents of the class
# before it, from ANY package and with any number of name parts (Moo's
# constructor calls `$invoker->My::Kid::SUPER::new(...)`); a class part
# that IS "SUPER" (a string method name) is the CALLER's package's parents;
# a qualified name inherits from its class.  The suffix test used to look
# only right after the FIRST "::", so `Foo::Kid::SUPER::new` died naming
# the package "Foo::Kid::SUPER".  Expected = perl 5.40.3's output.
my $qualified_super = <<'EOF';
package Base; our $AUTOLOAD; sub new { bless {}, shift } sub m { "Base::m(" . ref($_[0]) . ")" } sub who { "who(" . ref($_[0]) . ")" }
sub AUTOLOAD { my $n = $AUTOLOAD; return if $n =~ /DESTROY$/; "auto[$n]" }
package Foo::Kid; our @ISA = ('Base'); sub m { "Foo::Kid::m" }
sub inside { $_[0]->Foo::Kid::SUPER::m() }
package A::B::C; our @ISA = ('Foo::Kid'); sub m { "A::B::C::m" }
package Other; our @ISA = ('Base');
package Zed; our @ISA = ('Base');
sub dyn { my $s = "SUPER::m"; $_[1]->$s }
package main;
my $o = Foo::Kid->Foo::Kid::SUPER::new();
my $c = A::B::C->new;
print "1 ", ref($o), "\n";
print "2 ", $o->inside, "\n";
print "3 ", $c->A::B::C::SUPER::m(), "\n";
print "4 ", Other->new->Foo::Kid::SUPER::m(), "\n";
my $s = "A::B::C::SUPER::m"; print "5 ", $c->$s(), "\n";
print "6 ", $o->Foo::Kid::SUPER::zap(), "\n";
my $e = eval { $o->NoSuch::Pkg::SUPER::m(); 1 } ? "lived" : $@;
print "7 ", ($e =~ /^Can't locate object method "m" via package "NoSuch::Pkg"/ ? "shaped" : "RAW:$e"), "\n";
print "8 ", Zed->dyn($c), "\n";
print "9 ", $c->Foo::Kid::who(), "\n";
EOF
is(run_cl($qualified_super),
   "1 Foo::Kid\n2 Base::m(Foo::Kid)\n3 Foo::Kid::m\n4 Base::m(Other)\n5 Foo::Kid::m\n6 auto[Foo::Kid::SUPER::zap]\n7 shaped\n8 Base::m(A::B::C)\n9 who(A::B::C)\n",
   "#6305 A::B::SUPER::m searches A::B's parents from any package (literal, string, three parts, AUTOLOAD, a missing class); a string SUPER::m is the caller's; a qualified name inherits");

# ── 5. a QUALIFIED method name reaches AUTOLOAD (#6331, s550e) ─────────────
# perl's gv_fetchmethod_autoload: a name with `::` starts the lookup in the
# named package and its @ISA; found nowhere, that package's AUTOLOAD
# (inherited too) runs with $AUTOLOAD = the qualified name -- the step the
# unqualified lookup takes (core NEXT.pm, a pseudo-package with only an
# AUTOLOAD: Class::Role's PARENTCLASS).  import / unimport answer nothing;
# with no AUTOLOAD perl's die names the method and the package (it named
# "S::zed" via the invocant's class).  Expected = perl 5.40.3's output.
my $qualified_autoload = <<'EOF2';
package R; our $AUTOLOAD; sub AUTOLOAD { "R[$AUTOLOAD](@_[1..$#_])" }
package P; our @ISA = ('R');
package S; sub AUTOLOAD { our $AUTOLOAD; return if $AUTOLOAD =~ /DESTROY$/; "S[$AUTOLOAD]" }
package Q; sub new { bless {}, shift } sub has { "Q::has" }
package N; sub other { 1 }
package main;
my $o = Q->new;
print "1 ", $o->S::zed(1), "\n";
print "2 ", Q->S::zap, "\n";
my $m = "S::zed"; print "3 ", $o->$m(7), "\n";
print "4 ", $o->P::inh(2, 3), "\n";
my $e = eval { $o->N::zed(1); 1 } ? "lived" : $@;
print "5 ", ($e =~ /^Can't locate object method "zed" via package "N"/ ? "shaped" : "RAW:$e"), "\n";
my @r = $o->N::import; print "6 ", scalar(@r), "\n";
print "7 ", $o->Q::has, "\n";
EOF2
is(run_cl($qualified_autoload),
   "1 S[S::zed]\n2 S[S::zap]\n3 S[S::zed]\n4 R[P::inh](2 3)\n5 shaped\n6 0\n7 Q::has\n",
   "#6331 \$o->PKG::m with no m in PKG runs PKG's (inherited) AUTOLOAD; import answers nothing; no AUTOLOAD: perl's die");
