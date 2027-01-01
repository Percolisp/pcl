#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# stash-hash-01.t - a package stash read and written AS A HASH, inside the
# bounded design s522 ruled (docs/not-supported.md "Live symbol-table hashes"):
# every delete spelling that removes a sub goes through the one write-through
# path (#3511), the snapshot lists variables and filehandles too (#1510), a
# non-sub element's VALUE is its typeglob (perl's value; core Exporter reads
# `${$pkg . "::"}{EXPORT_FAIL}`), and DELETING a non-sub symbol removes its glob from the package
# (#3691, s523d: compiled names keep the old cells, run-time lookups miss).  Expected lines are perl 5.40.3's output (probed s522b)
# (rows 9-10 probed s523d).  Inverse: on the aff112d7 base every row fails
# (a,b,keep / the reader death on `@Pkg::{...}` / empty / the subs-only view
# / a-def / no glob value / the delete answers).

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

plan tests => 28;

sub run_cl {
    my ($code, $form) = @_;    # FORM: Lisp run after the program (a mechanism row)
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    print $cl_fh "\n$form\n" if defined $form;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    my $got = run_cl($code);
    ref $expected ? like($got, $expected, $name) : is($got, $expected, $name);
}

# Through ./runpcl: the program is loaded FORM BY FORM, as a user runs it.
sub test_pcl {
    my ($name, $code, $expected) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $got = `$project_root/runpcl $pl_file 2>&1`;
    is($got, $expected, $name);
}

my $subs = 'package Local::Class; sub a {1} sub b {2} sub keep {3} package main; my @imports = qw(a b); ';
my $left = 'print join(",", sort grep { defined &{"Local::Class::$_"} } qw(a b keep)), "\n";';

test_cl('#3511: delete @{"Pkg::"}{LIST} removes the subs (was a silent no-op)',
    $subs . 'delete @{"Local::Class::"}{@imports}; ' . $left,
    "keep\n");

test_cl('#3511: delete @Pkg::{LIST} transpiles (was a reader death) and removes the subs',
    $subs . 'delete @Local::Class::{@imports}; ' . $left,
    "keep\n");

test_cl('#1510: a package holding only @ISA has a non-empty stash',
    'package Foo; our @ISA = ("Bar"); package main; print scalar(keys %{"Foo::"}) ? "has" : "empty", "\n";',
    "has\n");

test_cl('#1510: keys of a stash list subs, package variables and filehandles',
    'package Foo; our $x = 1; our @y = (1); our %h = (a=>1); sub f {1} open FH, "<", "/dev/null";'
    . ' package Bar; sub g {1} package Baz; our @ISA = ("Bar"); package main;'
    . ' for my $p (qw(Foo Bar Baz)) { no strict "refs"; print "$p: ", join(",", sort keys %{"${p}::"}), "\n" }',
    "Foo: FH,f,h,x,y\nBar: g\nBaz: ISA\n");

test_cl('#1510: exists on a stash element answers for @ISA and a missing name',
    'package Foo; sub f {1} package Baz; our @ISA = ("Foo"); package main;'
    . ' print exists $Foo::{ISA} ? "e":"ne", exists $Baz::{ISA} ? "e":"ne", exists $Foo::{nope} ? "e":"ne", "\n";',
    "neene\n");

test_cl('#3511: delete $Pkg::{name} undefines the sub for defined, *{}{CODE} and method calls',
    'package Local::Class; sub a {1} package main; delete $Local::Class::{a};'
    . ' print defined &{"Local::Class::a"} ? "a-def" : "a-gone", " ", (defined *{"Local::Class::a"}{CODE} ? "code" : "nocode"), "\n";'
    . ' print eval { Local::Class->a; 1 } ? "ran\n" : "died\n";',
    "a-gone nocode\ndied\n");

test_cl('a stash slice READ of subs still answers',
    'package Q; sub b {2} sub keep {3} package main; my @x = @Q::{qw(b keep)}; print scalar(@x), "\n";',
    "2\n");

test_cl('the VALUE of a non-CODE stash element is its typeglob',
    'package Foo; our $x = 7; our @y = (1,2); package main; my $g = $Foo::{x};'
    . ' print "$g|", ref(\$Foo::{x}), "|", (defined $Foo::{y} ? 1 : 0), "|", scalar(@{*{$Foo::{y}}{ARRAY}}), "\n";',
    "*Foo::x|GLOB|1|2\n");

# #3691 (s523d): the glob LEAVES the package -- the stash view, exists and every
# run-time lookup by NAME (symbolic, the @ISA readers for isa / methods) miss
# it, while compiled $x / \$x / @ISA keep the old cells (perl's pinned glob),
# and delete returns the glob; nothing on stderr.  Expected = perl 5.40.3.
# Inverse: the 2534d7d0 base prints e / k / def / isa 1 and announces.
test_cl('#3691: DELETING a non-CODE symbol removes the glob from the stash; compiled names keep the old cell', <<'EOF',
no strict 'refs';
our $x = 1; my $r = \$x;
print exists $::{x} ? "e\n" : "ne\n";
my $g = delete $::{x};
print exists $::{x} ? "e\n" : "ne\n";
print((grep { $_ eq "x" } keys %main::) ? "k\n" : "nk\n");
print ${"main::x"} // "undef", "\n";
print "$x $$r\n";
print "g=", (defined $g ? "$g" : "undef"), "\n";
@Blength::ISA = 'Bladd'; @Bladd::ISA = ();
print Blength->isa("Bladd") ? 1 : 0, "\n";
delete $Blength::{ISA};
print Blength->isa("Bladd") ? 1 : 0, " ", scalar(@Blength::ISA), "\n";
our @y = (1, 2); my $gy = delete $Foo2::{nope}; print defined $gy ? "d\n" : "u\n";
print "ok\n";
EOF
    "e\nne\nnk\nundef\n1 1\ng=*main::x\n1\n0 1\nu\nok\n");

# The FIRST #3691 version UNINTERNED the symbols, and a top-level statement read
# AFTER the delete -- ./runpcl and the script cache load a program form by
# form -- interned a fresh UNBOUND symbol: a raw CL "The variable $x is
# unbound" (Fable's merge probe p523d/d3).  These rows run through ./runpcl.
# Inverse: that tree (0fe1038e) dies on both; the base announces.
test_pcl('#3691: top-level reads AFTER a delete (form-at-a-time loading) see the old cell; the view and isa miss it', <<'EOF',
our $x = 1; our @y = (1, 2); sub r { $x }
delete $main::{x};
print exists $main::{x} ? "exists" : "gone", "\n";
print defined ${"main::x"} ? "def" : "undef", "\n";
print "r=", r(), " top=", $x, "\n";
print join(",", grep { /^[xy]$/ } sort keys %main::), "\n";
my $g = delete $main::{y}; print ref(\$g), " $g\n";
print "@y\n";
print exists $main::{y} ? "exists" : "gone", "\n";
package P; sub meth { "P::meth" } package Q; our @ISA = ('P'); package main;
print Q->meth, "\n";
delete $Q::{ISA};
print eval { Q->meth } // "no-method", "\n";
print exists $Q::{ISA} ? "exists" : "gone", " ", scalar(@Q::ISA), "\n";
print "end\n";
EOF
    "gone\nundef\nr=1 top=1\ny\nGLOB *main::y\n1 2\ngone\nP::meth\nno-method\ngone 1\nend\n");

# s552c (Package::Stash remove_symbol, namespace::clean re-adds a cleaned
# name's other slots so): a glob install of a REFERENCE after the delete puts
# the name back.  The CODE arm did (%p-note-sub-install); the SCALAR / ARRAY /
# HASH arms left the mark, so the name stayed out of the view, `exists` and a
# symbolic read (cl/pcl-runtime.lisp %p-glob-var-slot-symbol).  The base
# answers a1=0 h1=0 s1=0 and lists only a2 c1 h2.  perl 5.40.3's output.
test_cl('#3691 / s552c: a glob install of a reference after a stash delete puts the name back', <<'EOF',
no strict 'refs';
@Foo::a1 = (1); %Foo::h1 = (a => 1); $Foo::s1 = 1; sub Foo::c1 { 1 }
for my $n (qw(a1 h1 s1 c1)) { delete $Foo::{$n} }
*{"Foo::a1"} = [5]; *{"Foo::h1"} = { b => 2 }; *{"Foo::s1"} = \7; *{"Foo::c1"} = sub { 2 };
*{"Foo::a2"} = [5]; *{"Foo::h2"} = { b => 2 };
print join(" ", map { "$_=" . (exists $Foo::{$_} ? 1 : 0) } qw(a1 h1 s1 c1 a2 h2)), "\n";
print join(" ", sort grep { /\d/ } keys %Foo::), "\n";
print "${\"Foo::s1\"} @{\"Foo::a1\"} ${\"Foo::h1\"}{b}\n";
EOF
    "a1=1 h1=1 s1=1 c1=1 a2=1 h2=1\na1 a2 c1 h1 h2 s1\n7 5 2\n");

# ... and the row that must NOT move (the reviewing session, s552c): a name that had a SUB and
# variables, deleted, then its variable slots put back by reference -- namespace::clean's own restore
# path -- leaves the sub GONE to every run-time lookup (can, a symbolic defined, a method call, `exists`
# compiled later by a string eval).  The un-mark is per SLOT.  perl 5.40.3's output.
test_cl('#3691 / s552c: putting the variable slots of a deleted name back does not bring its sub back', <<'EOF',
no strict 'refs';
package P; our $f = 'sv'; our @f = (1, 2); our %f = (k => 'v'); sub f { 'sub' }
package main;
my ($s, $a, $h) = (\$P::f, \@P::f, \%P::f);
delete $P::{f};
*{"P::f"} = $s; *{"P::f"} = $a; *{"P::f"} = $h;
print P->can('f') ? "can" : "gone", " ", defined &{"P::f"} ? "def" : "gone", " ",
      (eval { P->f; 1 } ? "called" : "nomethod"), " ", (eval 'exists &P::f' ? "exists" : "gone"), "\n";
print ${"P::f"}, " ", scalar(@{"P::f"}), " ", ${"P::f"}{k}, " ", (exists $P::{f} ? "key" : "nokey"), "\n";
EOF
    "gone gone nomethod gone\nsv 2 v key\n");

test_pcl('#3691: a delete inside a sub, then top-level reads', <<'EOF',
our $x = 1; sub r { $x }
sub go { delete $main::{x}; print "r=", r(), "\n"; print "in-sub=", $x, "\n"; }
go();
print "top=", $x, "\n";
print exists $main::{x} ? "exists" : "gone", "\n";
print "end\n";
EOF
    "r=1\nin-sub=1\ntop=1\ngone\nend\n");

# The residue (docs/not-supported.md "Live symbol-table hashes"): a SYMBOLIC
# access after the delete vivifies a NEW variable in perl; PCL un-marks the
# name and shares the old cell, so the compiled $x / @a see the write.
TODO: {
    local $TODO = '#3691 residue: a symbolic access after a stash delete shares the old cell (perl: a new variable)';
    test_pcl('#3691: a symbolic write after the delete is a NEW variable', <<'EOF',
our $x = 1; our @a = (1, 2);
delete $main::{x}; delete $main::{a};
${"main::x"} = 2; print "$x ${'main::x'}\n";
print scalar(@{"main::a"}), "\n";
push @{"main::a"}, 9; print "@a | @{'main::a'}\n";
EOF
        "1 2\n0\n1 2 | 9\n");
}

# #3321: a stash ALIAS `*A:: = *B::` redirects RUN-TIME name resolution (bless,
# method calls, isa, can) to B's stash; names bound at COMPILE time (r4's `sub
# later`, r6's `$A0::v`) stay with A's own stash, as in perl.  Program = Fable's
# s522 merge probe b3-stash-alias.pl; expected = perl 5.40.3.  Inverse: the
# aff112d7 base prints r1 `0 none`, r2 A0, r3 cannot, r5 none, r7 none.
test_cl('#3321: a stash alias redirects bless / methods / isa / can; compile-time names stay', <<'EOF',
package B0; sub hi { "hi" } package A0; *A0:: = *B0::; package main; my $o = bless {}, "A0";
print "r1 ", ($o->isa("B0") ? 1 : 0), " ", (eval { $o->hi } // "none"), "\n";
print "r2 ", ref($o), "\n";
print "r3 ", (A0->can("hi") ? "can" : "cannot"), " ", (A0->isa("A0") ? 1 : 0), "\n";
package A0; sub later { "later" } package main; print "r4 ", (eval { B0->later } // "none"), "\n";
package B0; our @ISA = ("Base0"); package Base0; sub bz { "bz" } package main; print "r5 ", (eval { A0->bz } // "none"), "\n";
$A0::v = 1; print "r6 ", ($B0::v // "undef"), "\n";
package JSON::PP::Boolean; sub new { bless {}, shift } sub val { "v" } package main; *Dummy::True:: = *JSON::PP::Boolean::; print "r7 ", (eval { Dummy::True->new->val } // "none"), "\n";
EOF
    "r1 1 hi\nr2 B0\nr3 can 1\nr4 none\nr5 bz\nr6 undef\nr7 v\n");

# #3321 + perl t/op/method.t "SUPER inside moved package": SUPER is relative to
# the package the code was COMPILED in, so code compiled under `package Mover`
# after `*Mover:: = *Mover2::` keeps its own @ISA for SUPER, while bless still
# names the alias target.  Expected = perl 5.40.3.  Inverse: the 8038fac6 base
# prints r2 Mover (the alias ignored); the pre-fix s522b tree printed r1 undef.
test_cl('#3321: SUPER inside an aliased package walks the @ISA its own code wrote', <<'EOF',
BEGIN { *Mover:: = *Mover2:: }
package Mover; no strict; @ISA = 'door'; sub door::dohtem { 'dohtem' }
print "r1 ", (eval { Mover->SUPER::dohtem } // "undef"), "\n";
package main; print "r2 ", ref(bless {}, "Mover"), "\n";
EOF
    "r1 dohtem\nr2 Mover2\n");

# #4020: the HASH slot of a STASH glob is the stash itself (perl: `*main::{HASH}`
# IS `\%main::`), so reads through it answer as `%Pkg::` -- both spellings, the
# compile-time `*Pkg::{HASH}` and the dynamic `*{"Pkg::"}{HASH}` -- and NAME /
# PACKAGE are the glob's own (`*Foo::Bar::` is `Bar::` in Foo).  A WRITE through
# it stays the deferred live-stash model (not-supported "Live symbol-table
# hashes").  Expected = perl 5.40.3; the ade297e7 base prints r1 ` `, r2
# `no-bar`, r3 empty, r4 `undef`, r5 four empty fields and r6 ` nox`.
test_cl('#4020: *Pkg::{HASH} is a reference to the stash view; NAME / PACKAGE', <<'EOF',
package Foo; sub bar { "bar" } our $v = 3; package Foo::Bar; sub y { 1 } package main;
print "r1 ", ref(*main::{HASH}), " ", ref(*Foo::{HASH}), "\n";
print "r2 ", (exists *Foo::{HASH}->{bar} ? "has-bar" : "no-bar"), " ", (exists *Foo::{HASH}->{nope} ? "has-nope" : "no-nope"), "\n";
print "r3 ", join(",", grep { /^(bar|v)$/ } sort keys %{*Foo::{HASH}}), "\n";
print "r4 ", (defined *Foo::{HASH}->{bar} ? "def" : "undef"), "\n";
print "r5 ", *Foo::Bar::{NAME}, " ", *Foo::Bar::{PACKAGE}, " ", *main::{NAME}, " ", *Foo::{PACKAGE}, "\n";
my $h = *{"Foo::"}{HASH}; print "r6 ", ref($h), " ", (exists $h->{bar} ? "bar" : "nox"), "\n";
*slosh::{HASH}->{ISA} = []; eval { slosh->import }; print "r7 ", ($@ ? "err" : "ok"), "\n";
EOF
    "r1 HASH HASH\nr2 has-bar no-nope\nr3 bar,v\nr4 def\nr5 Bar:: Foo main:: main\nr6 HASH bar\nr7 ok\n");

# #3695 (s548a): the stash lists GLOBS, never a lexical.  A name a section
# binds only with `my` / `state` still gets a forward-declared cell (#291's
# dead cell), now marked `:lexical t` by the Binder's answer, so `keys %Pkg::`
# leaves it out -- HTTP-Tiny's "No unexpected subroutines defined" found `ok`
# from a sub's `my ($ok, $reason)`.  The same name ALSO used as a package
# variable keeps its glob: an interpolated global (S3 y), an `our` declared
# after the `my` (S3 z), a string eval's global (S4 e), a `local` (S6 l).  A
# file lexical a named sub captures is a promoted CELL and no glob either (S2
# fl, S5).  The Binder counts only what the document's references resolve to:
# a `my $k = join "-", 1, 2` (a list-operator initialiser) in a sub closing
# over a block lexical made a compiler query mint `$S7::k` (S7).
# Expected = perl 5.40.3; the 74de43a1 base lists the lexicals.
test_cl('#3695: keys %Pkg:: lists no lexical; a name also used as a package variable keeps its glob', <<'EOF',
no strict;
sub show { my ($p) = @_; my @k = sort grep { !/^(?:BEGIN|__ANON__)$/ } keys %{"${p}::"}; my @c = grep { *{"${p}::$_"}{CODE} } @k; print "$p @k | @c\n" }
package S1; sub f { my ($ok, $reason) = (1, ""); my %h; my @a; $ok }
package S2; use feature 'state'; sub st { state $s = 0; $s++ } my $fl = 1; sub u { $fl }
package S3; sub i1 { my $y = 1; $y } sub i2 { return "$y" } sub m { my $z = 1; $z } our $z;
package S4; sub f { my $e = 1; $e } eval '$e = 5; 1' or die $@;
package S5; my @list = (1); my %map = (a => 1); my $n = 0; sub g { $n++; scalar(@list) + $map{a} }
package S6; sub f { local $S6::l = 1; my $m = 2; $m }
package S7; { my %seen; sub g { my $k = join "-", 1, 2; $seen{$k}++ } }
package main;
show($_) for qw(S1 S2 S3 S4 S5 S6 S7);
print "ok-code ", (exists $S1::{ok} ? 1 : 0), (*{"S1::ok"}{CODE} ? 1 : 0), "\n";
EOF
    "S1 f | f\nS2 st u | st u\nS3 i1 i2 m y z | i1 i2 m\nS4 e f | f\nS5 g | g\nS6 f l | f\nS7 g | g\nok-code 00\n");

# #6311 (s550a): a WALK DOWN THE STASH TREE.  A child package's key in its
# parent's stash (`Foo::` in %main::) held a placeholder 1, so an is-it-loaded
# helper's `$t = $t->{"A::"}; exists $t->{"B::"}` died "Can't use string ("1")
# as a HASH ref" (CPAN Module-Locate).  The value is the child's stash GLOB
# now, and a stash glob's HASH slot is the stash (%p-glob-slot-place); a module
# PCL supplies itself (Test::More) registers its package, so `Test::` is a key.
# Expected = perl 5.40.3; the 61cc4dae base dies at the first walk.
test_pcl('#6311: a stash walk through $main::{"A::"}{"B::"}: the value is the child stash glob', <<'EOF',
use Test::More tests => 1;
package A::B::C; sub f { 1 }
package main;
sub loaded { my $t = \%main::; for (map "${_}::", split /::/, $_[0]) { return 0 if !exists $t->{$_}; $t = $t->{$_} } 1 }
print "# ", join(" ", map { loaded($_) } qw(A::B::C A::B Test::More No::Such)), "\n";
my $g = $main::{"A::"}{"B::"}; print "# ", ref(\$g), " ", join(",", sort keys %$g), " ", (exists $g->{"C::"}{f} ? "f" : "nof"), "\n";
print "# ", join(",", sort grep /::$/, keys %A::), " ", scalar(grep { ref(\$_) eq 'GLOB' } values %A::), "\n";
ok(1);
EOF
    "1..1\n# 1 1 1 0\n# GLOB C:: f\n# B:: 1\nok 1\n");

# #6521 (s551c): A STASH DELETE OF ONE KEY COSTS ONE KEY, AND THE GLOB IT
# REMOVES STAYS WITH THE VALUES THAT HOLD IT.  Symbol::gensym -- under every
# IO::Handle / IO::Socket object -- takes `\*{"Symbol::GENn"}` and deletes
# `$Symbol::{GENn}`: the delete built a snapshot of the whole package (every
# earlier GEN name included), and the slots the object used after it were
# interned in package Symbol by name, for good -- quadratic time, a heap that
# climbed per connection, a by-name lookup and `keys %Symbol::` that saw them.
# The element read / exists / delete ask the one key (%p-stash-entry); the
# glob values made from the name just before keep the glob under a private
# name (%p-glob-detach), released once none of them is alive.  Row a-d: the
# detach (a: gensym's slots out of the stash; b: two refs share; c: a CODE
# slot; d: 3,000 of them); e: a forward declaration is an element (#4561's
# rule, now shared by the one-key test); f: a held view's delete, the same
# path; g: a symbolic stash name.  Expected = perl 5.40.3; the 1754e489 base
# prints `a 11`, `b 1 eq e`, `c nocode 0`, `d 3001`, `e 01`.
test_cl('#6521: a stash delete detaches the glob its values hold; one-key element ops', <<'EOF',
no strict 'refs';
use Symbol ();
my $r = Symbol::gensym(); my $name = *$r{NAME};
${*$r}{t} = 1; ${*$r} = "s"; @{*$r} = (1, 2);
print "a ", (exists $Symbol::{$name} ? 1 : 0), scalar(grep { $_ eq $name } keys %Symbol::), " ${*$r}{t} ${*$r} ", scalar(@{*$r}), " ", "" . *$r, "\n";
my $r1 = \*{"P::X"}; my $r2 = \*{"P::X"}; delete $P::{X}; ${*$r1}{a} = 1;
print "b ", ${*$r2}{a} // "undef", " ", ($r1 == $r2 ? "eq" : "ne"), " ", (exists $P::{X} ? "e" : "ne"), "\n";
sub foo { 42 } my $cr = \*foo; delete $main::{foo};
print "c ", (*$cr{CODE} ? *$cr{CODE}->() : "nocode"), " ", (defined &{"main::foo"} ? 1 : 0), "\n";
my @keep; for my $i (1 .. 3000) { my $x = Symbol::gensym(); ${*$x}{t} = $i; push @keep, $x if $i % 1000 == 0 }
print "d ", scalar(grep { /^GEN/ } keys %Symbol::), " ", join(",", map { ${*$_}{t} } @keep), "\n";
sub fwd;
print "e ", (defined *{"main::fwd"} ? 1 : 0), (exists $main::{fwd} ? 1 : 0), "\n";
our $hx = 1; sub hz { 3 } my $st = \%main::; delete $$st{hx}; delete $st->{hz};
print "f ", (exists $$st{hx} ? 1 : 0), (exists $main::{hx} ? 1 : 0), (exists $main::{hz} ? 1 : 0), (defined &{"main::hz"} ? 1 : 0), "\n";
package Foo; our $v = 1; sub f { 1 } package main;
my $p = "Foo::";
print "g ", (exists $$p{f} ? 1 : 0), (exists $$p{v} ? 1 : 0), (exists $$p{nope} ? 1 : 0), " ", ${"Foo" . "::"}{v}, " ";
delete $$p{f}; print defined &{"Foo::f"} ? 1 : 0, (exists $$p{f} ? 1 : 0), "\n";
EOF
    "a 00 1 s 2 *Symbol::GEN0\nb 1 eq ne\nc 42 0\nd 0 1000,2000,3000\ne 11\nf 0000\ng 110 *Foo::v 00\n");

# #6521 TIMED: 4,000 Symbol::gensym + one slot each.  The bound is RELATIVE
# to perl's own time in this run (CLAUDE.md rule 6): 8 x perl + 0.5 s.
# Measured s551c: perl 0.002 s, PCL 0.016 s; the 1754e489 base 3.2 s
# (quadratic: 8,000 took 12.4 s).
{
    my $gen = 'use Symbol (); use Time::HiRes qw(time); my $t0 = time; my $n = 0; '
            . 'for (1 .. 4000) { my $x = Symbol::gensym(); ${*$x}{t} = 1; $n++ } '
            . 'printf "%d %.3f\n", $n, time - $t0;';
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $gen;
    close $fh;
    my ($perl_n, $perl_t) = split ' ', `perl $pl_file 2>&1`;
    my ($pcl_n, $pcl_t)   = split ' ', run_cl($gen);
    my $bound = 8 * $perl_t + 0.5;
    ok(defined $pcl_n && $pcl_n eq $perl_n && defined $pcl_t && $pcl_t <= $bound,
       sprintf('#6521 timed: 4,000 gensym + slot within 8x perl + 0.5 s = %.2f s (took %s s, perl %.3f s)',
               $bound, $pcl_t // 'NEVER', $perl_t));
}

# #6521 (s551c, the server hour): A STASH DELETE LEAVES NO ENTRY IN THE
# SUB-NAME MEMO.  Every IO::Handle / IO::Socket object is a Symbol::gensym,
# whose delete of `GENn' asked the memo (*pcl-cl-sub-name-table*) for that
# one-off name (%p-stash-entry-symbol, %p-resolve-sub-symbol): one entry per
# connection, emptied only at 65,536 -- a sawtooth of up to ~6 MB, period
# 5.5 minutes at 200 connections a second, that the first server hour's heap
# floor measured (Q2 at 11 % of its cycle, Q4 at 37 %: +1.6 MB).  A name
# being REMOVED from the stash builds its sub name without the memo
# (%pcl-sub-name-of); a read / exists keeps it.  A MECHANISM row: 3,000
# handles, then the memo is counted.  The 976f3b09 base counts about 3,000
# more than the tree.
is(run_cl(<<'PL', <<'LISP'), "made 3000 gen 0\nmemo bounded\n",
use IO::Handle;
my $made = 0;
for my $i (1 .. 3000) { my $h = IO::Handle->new; $made++ if ref $h eq 'IO::Handle' }
print "made $made gen ", scalar(grep { /^GEN/ } keys %Symbol::), "\n";
PL
(format t "memo ~a~%"
        (let ((n (hash-table-count pcl::*pcl-cl-sub-name-table*))) (if (< n 1000) "bounded" n)))
LISP
    '#6521: 3,000 gensym stash deletes leave no entry in the sub-name memo');

# #6724 (s553e): A SUB DEFINED LATER IS NO CODE SLOT YET.  namespace::clean
# snapshots, at its import, the stash names whose glob has a CODE slot; the
# slot of a sub PCL had only pre-declared answered its stub, so a sub whose
# name was also a VARIABLE of the package (any glob of that name) was taken and
# deleted at the end of the scope.  And the parameters / lexicals of a signature
# sub with a DEFAULT are no globs (#3695).  A forward declaration IS a slot.
# Expected text: live perl 5.40.3.  INVERSE: 620b4bb9 prints `before data`, a
# dead `->data` and `f data self tmp`.
is(run_cl(<<'PL'), "snap before fwd\n1 0\nf\nD\n", '#6724: a sub defined later has no CODE slot at BEGIN time; a signature sub\'s names are no globs');
package Snap; no strict "refs";
sub import { my $p = caller; my @s = grep { defined *{"${p}::$_"}{CODE} } sort keys %{"${p}::"};
  print "snap @s\n"; delete ${"${p}::"}{$_} for @s }
package P; our $data = 1; sub before { 1 } sub fwd;
BEGIN { Snap->import } sub data { "D" }
package Q; use feature "signatures"; no warnings; sub f($self, $data = undef) { my $tmp = 1; $data }
package main; print P->can("data") ? 1 : 0, " ", P->can("before") ? 1 : 0, "\n";
print join(" ", grep { !/^(?:BEGIN|__ANON__)$/ } sort keys %Q::), "\n", P->data, "\n";
PL

# #8628 (s556k): THE ELEMENT OF A SUB IS ITS GLOB, as every other symbol's; a sub
# main defines by name, and nothing else under that name, is perl's bare CODE
# reference.  Expected text: live perl 5.40.3.  INVERSE: the base answers a
# CODE reference everywhere and dies at row 2.
is(run_cl(<<'PL'), <<'OUT', '#8628: a stash element of a sub is its glob; delete takes the whole glob and hands it out');
no strict 'refs'; no warnings; use List::Util 'sum';
package Foo; our $v = 3; our @both = (4, 5); sub one { "one(@_)" } sub two { 2 } sub both { 'b' } sub pr($$) { 0 } sub new { bless {}, shift }
package Foo::Kid; sub k { 1 } package main; our $mv = 1; sub mf { 'mf' } sub mv { 1 }
my $s = \%{"Foo::"}; my $g = $s->{one};
print "1 ", ref(\$s->{one}), " $s->{one} ", ref($s->{one}) || '-', " ", *{$g}{NAME}, " ", *{$g}{PACKAGE}, "\n";
print "2 ", *{$s->{one}}{CODE}->(8), $s->{one}->(9), &{$s->{one}}(1), &{*{$s->{one}}{CODE}}(2), "\n";
print "3 ", join(',', sort map { "$_" } grep { *{$_}{CODE} } values %Foo::), "\n";
print "4 ", *{$Foo::{both}}{CODE}->(), "@{*{$Foo::{both}}{ARRAY}}\n";
print "5 ", Foo->$g(3), " ", prototype($s->{pr}), " ", (defined &$g ? 1 : 0), (\&$g == \&Foo::one ? 1 : 0), "\n";
print "6 ", join(',', map { ref(\$main::{$_}) . (ref($main::{$_}) || '-') } qw(mf mv sum)), " ", *{$main::{sum}}{CODE}->(1, 2), "\n";
sub walk { my ($p, @f) = @_; for my $n (sort keys %{"${p}::"}) { my $e = ${"${p}::"}{$n}; push @f, $n =~ /^(.*)::$/ ? walk("${p}::$1") : *{$e}{CODE} ? "${p}::$n" : () } @f }
print "7 ", join(',', walk('Foo')), "\n";
my $old = $s->{two}; my $d = delete $Foo::{two}; print "8 ", ref(\$d), " $d ", *{$d}{CODE}->(), *{$old}{CODE}->(), " ", (Foo->can('two') ? 1 : 0), "\n";
*{"Foo::two"} = $d; print "9 ", Foo->two, "\n"; delete $s->{both}; print "10 ", (exists $Foo::{both} ? 1 : 0), (Foo->can('both') ? 1 : 0), "\n";
print "11 ", eval { my $c = sub { 1 }; *{$c}{CODE}; 1 } ? 'lives' : $@ =~ /^(Not a GLOB reference)/, "\n";
PL
1 GLOB *Foo::one - one Foo
2 one(8)one(9)one(1)one(2)
3 *Foo::both,*Foo::new,*Foo::one,*Foo::pr,*Foo::two
4 b4 5
5 one(Foo 3) $$ 11
6 REFCODE,GLOB-,GLOB- 3
7 Foo::Kid::k,Foo::both,Foo::new,Foo::one,Foo::pr,Foo::two
8 GLOB *Foo::two 22 0
9 2
10 00
11 Not a GLOB reference
OUT

# core NEXT reads `*{$stash->{$m}}{CODE}` (#8628), and `local $NEXT{$key,$m}`
# on every call (#7821: the second call on one object reached no parent).
is(run_cl(<<'PL'), <<'OUT', '#8628 #7821: core NEXT walks every parent, on every call; EVERY too');
use strict; use warnings; use NEXT;
package A; sub go { print "A.go\n"; $_[0]->NEXT::go } package B; sub go { print "B.go\n"; $_[0]->NEXT::go }
package D; our @ISA = qw(A B); sub go { print "D.go\n"; $_[0]->NEXT::go }
package main; my $o = bless {}, 'D'; $o->go; $o->go; print "every\n"; $o->EVERY::go;
PL
D.go
A.go
B.go
D.go
A.go
B.go
every
D.go
A.go
B.go
A.go
B.go
B.go
OUT

# #2634: `%{Foo::}' names the stash, as `%Foo::' does.  INVERSE: the base dies
# under strict at row 1.
is(run_cl(<<'PL'), <<'OUT', '#2634: the braced stash spelling is the stash; undef %{Foo::} empties it');
use strict; package Foo; our $v = 3; our %h = (k => 'v'); sub f { 1 } sub g { 2 } package Foo::Bar; sub fb { 'fb' } package Foo; package main;
print "1 ", join(',', sort keys %{Foo::}), "|", join(',', sort keys %{Foo::Bar::}), "|", ${Foo::h}{k}, "\n";
print "2 ", ref(\${Foo::}{f}), (exists ${Foo::}{f} ? 1 : 0), (exists ${Foo::}{zz} ? 1 : 0), *{${Foo::}{g}}{CODE}->(), " ", join(",", map { "$_" } @{Foo::}{qw(f g)}), "\n";
print "3 ", (eval { my @k = keys %{"Foo::"}; 1 } ? 'lives' : $@ =~ /^(Can't use string \("Foo::"\) as a HASH ref)/), "\n";
delete ${Foo::}{f}; my $r = \%{Foo::}; print "4 ", (Foo->can('f') ? 1 : 0), (exists $r->{g} ? 1 : 0), "\n";
undef %{Foo::}; print "5 ", (Foo->can('g') ? 1 : 0), "\n";
PL
1 Bar::,f,g,h,v|fb|v
2 GLOB102 *Foo::f,*Foo::g
3 Can't use string ("Foo::") as a HASH ref
4 01
5 0
OUT

# #8628: `my $r = \$sym' of a stash element, then `*$r = CODE' -- the idiom of
# core Attribute::Handlers' findsym.  INVERSE: the base wrote a glob NAMED by
# the reference's string, so every call answered the old sub.
is(run_cl(<<'PL'), <<'OUT', '#8628: an assignment through a reference to a scalar that holds a glob writes that glob');
sub P::x {1} for my $sym (values %{"P::"}) { my $r = \$sym; *$r = sub { "new" } } print "1 ", P->x, "\n";
sub Q::y {1} for my $sym ($Q::{y}) { my $r = \$sym; *{$r} = sub { "ny" }; *$r = [5,6]; *$r = \"sc" } print "2 ", Q->y, " @Q::y $Q::y\n";
sub R::z {1} { my $s = *R::z; my $r = \$s; { local *$r = sub { "loc" }; print "3 ", R->z, "\n" } print "4 ", R->z, "\n"; }
{ my $s; my $r = \$s; $$r = *S::a; *$r = sub { "sa" }; print "5 ", S->a, " $s\n"; }
PL
1 new
2 ny 5 6 sc
3 loc
4 1
5 sa *S::a
OUT

# #6694 #8691: a package that compiled a BEGIN block or a `use' -- a pragma too --
# has the glob BEGIN, without a sub, from the block's start: its stash is not
# empty while the file is still loading.  `package X;' alone makes an empty one.
# Expected text: live perl 5.40.3.  INVERSE: 8840c506f lists no BEGIN.
is(run_cl(<<'PL'), <<'OUT', '#8691 #6694: BEGIN is a key of a package\'s stash from its first BEGIN block / `use`');
package K; BEGIN { print "1 ", join(",", sort keys %{"K::"}), "\n" } sub f { 1 } BEGIN { print "2 ", join(",", sort keys %{"K::"}), "\n" }
package P; use strict; package U; use File::Spec (); package E; package R; sub g { 1 }
package main; no strict 'refs';
print "3 ", join(" ", map { my $p = $_; "$p=" . join(",", sort keys %{"${p}::"}) . (%{"${p}::"} ? "t" : "f") } qw(P U E R)), "\n";
print "4 ", exists $K::{BEGIN} ? 1 : 0, defined &K::BEGIN ? 1 : 0, K->can("BEGIN") ? 1 : 0, *{$K::{BEGIN}}{CODE} ? 1 : 0, " ", ref(\$K::{BEGIN}), " ", $K::{BEGIN}, "\n";
delete $K::{BEGIN}; print "5 ", join(",", sort keys %K::), "\n"; eval q{package K; BEGIN { 1 }}; print "6 ", join(",", sort keys %K::), "\n";
PL
1 BEGIN
2 BEGIN,f
3 P=BEGINt U=BEGINt E=f R=gt
4 1000 GLOB *K::BEGIN
5 f
6 BEGIN,f
OUT
