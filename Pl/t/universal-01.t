#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# universal-01.t — THE UNIVERSAL BUILT-INS AS PERL VALUES, not CL booleans.
#
# `can` answers a CODE ref or FALSE, and PCL's false was CL NIL — which is not
# a perl value at all.  Crossing the return protocol in LIST context, NIL
# leaves ZERO values where perl leaves ONE:
#
#     sub r { my $x = shift; return $x->can("nope") }
#     my @a = r($obj);        # perl: 1 element (undef).  PCL: EMPTY.
#
# That is the Safe::Isa `$_can` idiom (`is_deeply [ $o->$_can("bar") ],
# [ undef ]`, safe_isa.t row 45) and the same family as #403's filetest false
# ("NIL is not a perl value").  It was invisible where the call sits in a list
# ITSELF — the emitter wraps a call site's value — and appeared only when the
# answer was a sub's RESULT.
#
# WHERE THE FIX IS NOT: `p-can` keeps answering NIL, because the RUNTIME asks
# it as a CL boolean (the die-PROPAGATE lookup, overload, DESTROY, AUTOLOAD)
# and `*p-undef*` is TRUE in CL.  The conversion belongs at the perl-visible
# boundary: every dispatch arm serving the method NAME `can`, plus
# UNIVERSAL::can — one returner, %p-can-answer, no new state.
#
# HALF THIS FILE IS THE OTHER DIRECTION.  `can` is on the hot path of every
# Moo/Role::Tiny program and its answer is read as a CONDITION everywhere, so
# the rows below check that the new false is still false in boolean, string
# and numeric context, that a HIT is still a callable code ref, and that
# overload resolution (a runtime consumer of the same lookup) is unmoved.
#
# THE ORACLE IS A LIVE PERL RUN for every row.

# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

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

plan skip_all => "pl2cl not found" if !-x $pl2cl;
plan skip_all => "sbcl not found"  if !`which sbcl 2>/dev/null`;

plan tests => 35;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw');
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    binmode($cl_fh, ':raw');
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

sub run_perl { my $f = write_pl($_[0]); return scalar `perl $f 2>&1` }

# ── #1912: how many VALUES a returned UNIVERSAL answer carries ─────────────
{
    my $prog = <<'PL';
package Foo; sub new { bless {}, shift } sub real { 42 }
package main;
my $o = Foo->new;
sub r1  { my $x = shift; return $x->can(@_) }
sub r2  { my ($x,$m) = (shift,shift); return $x->$m(@_) }
sub r3  { my ($x,$m) = (shift,shift); $x->$m(@_) }
sub r4  { my $x = shift; return $x->isa("Nope") }
sub r5  { my $x = shift; return UNIVERSAL::can($x, "nope") }
sub r6  { my $x = shift; return UNIVERSAL::isa($x, "Nope") }
sub r7  { my $x = shift; return $x->can("real") }
sub r8  { return Foo->can("nope") }
sub r15 { my $x = shift; return $x->DOES("Nope") }
my @a = r1($o, "nope");        print "r1  n=", scalar(@a), " d=", (defined $a[0] ? "def" : "undef"), "\n";
my @b = r2($o, "can", "nope"); print "r2  n=", scalar(@b), " d=", (defined $b[0] ? "def" : "undef"), "\n";
my @c = r3($o, "can", "nope"); print "r3  n=", scalar(@c), " d=", (defined $c[0] ? "def" : "undef"), "\n";
my @d = r4($o);                print "r4  n=", scalar(@d), " d=", (defined $d[0] ? "def" : "undef"), "\n";
my @e = r5($o);                print "r5  n=", scalar(@e), " d=", (defined $e[0] ? "def" : "undef"), "\n";
my @f = r6($o);                print "r6  n=", scalar(@f), " d=", (defined $f[0] ? "def" : "undef"), "\n";
my @g = r7($o);                print "r7  n=", scalar(@g), " d=", (ref $g[0] eq 'CODE' ? "CODE" : "other"), "\n";
my @h = r8();                  print "r8  n=", scalar(@h), " d=", (defined $h[0] ? "def" : "undef"), "\n";
my @p = r15($o);               print "r15 n=", scalar(@p), " d=", (defined $p[0] ? "def" : "undef"), "\n";
my @q = ($o->can("nope"));            print "dq n=", scalar(@q), "\n";
my @s = (UNIVERSAL::can($o, "nope")); print "ds n=", scalar(@s), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#1912: a returned `can` miss is ONE undef, not zero values (perl oracle)');
}

# The idiom that found it.
{
    my $prog = <<'PL';
package Foo; sub new { bless {}, shift } sub bar { "BAR" }
package main;
my $o = Foo->new;
my $_can = sub { my $x = shift; return unless ref $x; $x->can(@_) };
my @miss = $o->$_can("nope");
my @hit  = $o->$_can("bar");
print "miss:", scalar(@miss), ":", (defined $miss[0] ? "def" : "undef"), "\n";
print "hit:",  scalar(@hit),  ":", (ref $hit[0]), ":", $hit[0]->($o), "\n";
print "plain:", scalar(my @p = "str"->$_can("bar")), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#1912: the Safe::Isa `$_can` idiom — miss, hit and a non-ref (perl oracle)');
}

# ── THE OTHER DIRECTION: the new false must still be FALSE ─────────────────
{
    my $prog = <<'PL';
package Base;  sub new { bless {}, shift } sub hi { "hi" }
package Child; our @ISA = ('Base');       sub bye { "bye" }
package Over;  use overload '""' => sub { "OV" }, '+' => sub { 99 };
               sub new { bless {}, shift }
package main;
my $c = Child->new;
my $o = Over->new;
print "1 ", ($c->can("nope") ? "T" : "F"), ($c->can("hi") ? "T" : "F"),
            (UNIVERSAL::can($c,"nope") ? "T" : "F"), (UNIVERSAL::can($c,"bye") ? "T" : "F"),
            (Child->can("nope") ? "T" : "F"), (Child->can("hi") ? "T" : "F"), "\n";
print "2 ", (defined($c->can("nope")) ? "def" : "undef"), " ",
            (defined($c->can("hi")) ? "def" : "undef"), "\n";
print "3 ", (!$c->can("nope") ? "not" : "yes"), " ", ($c->can("nope") // "dflt"), "\n";
my $m = $c->can("hi"); print "4 ", (ref $m), " ", $m->($c), "\n";
my $m2 = UNIVERSAL::can($c, "bye"); print "5 ", (ref $m2), " ", $m2->($c), "\n";
print "6 ", (defined(Child->can("nope")) ? "def" : "undef"), " ",
            (defined(eval { my $x = {}; $x->can("nope") }) ? "def" : "undef"), " ",
            (defined(UNIVERSAL::can("NoSuchPkg1912", "x")) ? "def" : "undef"), " ",
            (defined(UNIVERSAL::can(undef, "x")) ? "def" : "undef"), "\n";
{ no warnings;
  my $f = $c->can("nope");
  print "7 [", (defined $f ? $f : ""), "] [", ($f ? 1 : 0), "] [", (0 + ($f || 0)), "]\n"; }
print "8 $o ", ($o + 1), " ", ($o->can("nope") ? "T" : "F"), "\n";
print "9 ", ($c->can("hi") ? "inh" : "no"), ($c->can("bye") ? "own" : "no"),
            ($c->can("isa") ? "uni" : "no"), ($c->can("can") ? "can" : "no"), "\n";
my @has = grep { $c->can($_) } qw(hi bye nope isa);
print "10 ", scalar(@has), " @has\n";
my %h = (a => $c->can("nope"), b => $c->can("hi"));
print "11 ", (exists $h{a} ? "k" : "-"), (defined $h{a} ? "d" : "u"), (defined $h{b} ? "d" : "u"), "\n";
my ($x, $y) = ($c->can("nope"), 7);
print "12 ", (defined $x ? "d" : "u"), " $y\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#1912 the other direction: the false is still false in every context, the hit still callable (perl oracle)');
}

# The runtime's OWN consumers read `can` as a CL boolean and must be unmoved:
# die-PROPAGATE, DESTROY and AUTOLOAD are all `can`-shaped lookups.
{
    my $prog = <<'PL';
package Ex; sub new { bless { m => $_[1] }, $_[0] }
            sub PROPAGATE { my ($s,$f,$l) = @_; return Ex->new($s->{m} . "+prop") }
package Plain; sub new { bless {}, shift }
package Auto; our $AUTOLOAD;
              sub new { bless {}, shift }
              sub AUTOLOAD { my $n = $AUTOLOAD; $n =~ s/.*:://; return "auto:$n" if $n ne 'DESTROY'; return }
package main;
eval { eval { die Ex->new("boom") }; die };
print "prop:", (ref($@) ? $@->{m} : "none"), "\n";
eval { eval { die Plain->new }; die };
print "plain:", (ref($@) ? ref($@) : "none"), "\n";
my $a = Auto->new;
print "auto:", $a->whatever, " can:", ($a->can("whatever") ? "T" : "F"), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#1912: the runtime consumers of the same lookup (PROPAGATE, AUTOLOAD) are unmoved (perl oracle)');
}

# ── s492c, tasks #1743 + #1818: UNIVERSAL::VERSION was a STUB ──────────────
# `(defun pl-VERSION (&rest args) nil)` — so `$obj->VERSION` was undef,
# `Class->VERSION(9)` SUCCEEDED on a 1.0 module (the stub returned undef, the
# eval succeeded, and `! undef` is true, which is how t/op/universal.t row 20
# "passed"), and `use Module VERSION` had nothing to call.
#
# perl compares version OBJECTS, not numbers, and the two spellings normalise
# differently — probed 5.40.3, and these two rows are the pair a numeric
# comparison gets backwards: $VERSION "2.7.18" FAILS a VERSION(2.719) check
# (v2.7.18 < v2.719.0) while $VERSION 2.718 SATISFIES a VERSION("2.7.19") one.
{
    my $prog = <<'PL';
package Alice; our $VERSION = 2.718; sub new { bless {}, shift }
package Nover;  sub new { bless {}, shift }
package Sub1;   our @ISA = ('Alice');
package main;
sub msg { my $e = shift; $e =~ s/ at .* line \d+\.?\n?\z//s; $e =~ s/\n\z//; $e }
my $a = Alice->new;
print "1 ", (eval { $a->VERSION } // 'undef'), "\n";
print "2 ", (eval { Alice->VERSION } // 'undef'), "\n";
eval { $a->VERSION(2.719) }; print "3 [", msg($@), "]\n";
print "4 ", (eval { $a->VERSION(2.718) } ? "ok" : "BAD"), "\n";
print "5 ", (eval { $a->VERSION(2.0) } ? "ok" : "BAD"), "\n";
eval { Nover->VERSION(1) }; print "6 [", msg($@), "]\n";
print "7 ", (eval { Nover->VERSION } // 'undef'), "\n";
print "8 ", (eval { UNIVERSAL::VERSION("Alice") } // 'undef'), "\n";
{ local $Alice::VERSION = "2.7.18";
  eval { $a->VERSION(2.719) }; print "9 [", msg($@), "]\n"; }
eval { $a->VERSION("2.7.19") }; print "10 [", msg($@), "]\n";
{ local $Alice::VERSION = "not-a-version";
  eval { $a->VERSION(1) }; print "11 [", msg($@), "]\n"; }
print "12 ", (eval { $a->VERSION("1.0") } ? "ok" : "BAD"), "\n";
print "13 ", (eval { Sub1->VERSION } // 'undef'), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#1743/#1818: ->VERSION reads $VERSION, compares as a VERSION OBJECT '
     . 'and raises perl\'s own two diagnostics (perl oracle, 13 rows)');
}

# ── s501b (task #2083): UNIVERSAL::isa is the BASE implementation ──────────
# An overriding `isa` method that calls UNIVERSAL::isa (Math::BigFloat's own
# `sub isa { … UNIVERSAL::isa($self, $class) }`) recursed until the binding
# stack ran out: the function spelling delegated back to the override.  Only
# the infix `isa` operator and DOES delegate (sv_isa_sv / sv_does_sv); the
# function, `->SUPER::isa` and `->UNIVERSAL::isa` answer from @ISA.  Both
# programs are compared with the live perl answer.
{
    my $prog = <<'PL';
package Base; sub new { bless {}, shift }
package Foo; our @ISA = ('Base');
my $n = 0;
sub isa { my ($self, $class) = @_; return if $class =~ /^Nope/; die "loop" if ++$n > 50; UNIVERSAL::isa($self, $class) }
package main;
my $o = Foo->new;
print "a ", (Foo->isa("Base") ? 1 : 0), "\n";
print "b ", ($o->isa("Foo") ? 1 : 0), "\n";
print "c ", (UNIVERSAL::isa($o, "Base") ? 1 : 0), "\n";
print "d ", (UNIVERSAL::isa("Foo", "Base") ? 1 : 0), "\n";
print "e ", (Foo->isa("Nope") ? 1 : 0), "\n";
print "n=$n\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#2083: an isa override calling UNIVERSAL::isa does not recurse (perl oracle)');
}
{
    my $prog = <<'PL';
package Base; sub new { bless {}, shift }
package Foo; our @ISA = ("Base"); my $n = 0;
sub isa { my ($s, $c) = @_; die "loop" if ++$n > 50; return 0 if $c eq "Nope"; $s->SUPER::isa($c) }
package main; use feature "isa"; no warnings;
my $o = Foo->new;
print(($o isa Base) ? 1 : 0, " ", ($o isa Nope) ? 1 : 0, " ", $o->DOES("Base") ? 1 : 0, " ",
      $o->DOES("Nope") ? 1 : 0, " ", $o->UNIVERSAL::isa("Nope") ? 1 : 0, " n=$n\n");
PL
    is(run_cl($prog), run_perl($prog),
       '#2083: infix isa and DOES delegate to the override, ->SUPER::isa and ->UNIVERSAL::isa do not (perl oracle)');
}
{
    # #3280: an ARRAY argument to the UNIVERSAL built-ins flattens, like any
    # perl sub's @_.  Type::Tiny's isa override is `$self->SUPER::isa(@_)` with
    # no @ISA, so SUPER:: ends at UNIVERSAL::isa -- which read the raw vector
    # as the class and answered FALSE (every Type::Tiny object "was not" one),
    # and `UNIVERSAL::isa(@two)` was a CL arity error.
    my $prog = <<'PL';
package Foo;
sub new { bless {}, shift }
sub hello { 1 }
sub i2 { my $self = shift; $self->SUPER::isa(@_) ? 1 : 0 }
sub c2 { my $self = shift; $self->SUPER::can(@_) ? 1 : 0 }
sub d2 { my $self = shift; $self->SUPER::DOES(@_) ? 1 : 0 }
package Kid; our @ISA = ('Foo');
sub isa { my $s = shift; $s->SUPER::isa(@_) }
package main;
my $f = Foo->new;
my @a = ('Foo'); my @m = ('hello'); my @two = ($f, 'Foo'); my @none = ();
print join(' ', $f->i2('Foo'), $f->i2('Nope'), $f->c2('hello'), $f->c2('nope'), $f->d2('Foo'),
  (UNIVERSAL::isa($f, @a) ? 1 : 0), (UNIVERSAL::can($f, @m) ? 1 : 0),
  (UNIVERSAL::isa(@two) ? 1 : 0), (UNIVERSAL::DOES(@two) ? 1 : 0),
  (Kid->new->isa(@a) ? 1 : 0), (Kid->new->isa('Nope') ? 1 : 0),
  (eval { UNIVERSAL::isa(@none); 1 } ? "lived" : "died: " . ($@ =~ /^(Usage: \S+)/)[0])), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3280: SUPER::isa/can/DOES(@_) and UNIVERSAL::isa/can/DOES(@list) flatten their arguments (perl oracle)');
}

{
    # #3392 (s518e): ->VERSION is a UNIVERSAL method like can/isa/DOES, valid on
    # ANY class name -- a package never declared answers undef.  Type-Tiny's
    # t/00-begin.t asks it of every optional module after a failed `use`, and
    # PCL died "Can't locate object method VERSION via package ...".
    my $prog = <<'PL';
package Exists; sub x { 1 }
package main;
my $m = "Return::Type";
eval "use $m ()";
my $v = $m->VERSION;
print join(' ', (defined $v ? "def" : "undef"), (defined(Exists->VERSION) ? 1 : 0),
  (defined(Nope::Deeper->VERSION) ? 1 : 0), (Nope->can("x") ? 1 : 0),
  (Nope->isa("UNIVERSAL") ? 1 : 0)), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3392: Class->VERSION on a package never declared is undef, not a method-not-found die (perl oracle)');
}

{
    # #3393 (s518e): `Pkg::f()->m` whose sub is installed at RUN time (Type::
    # Library's exports) is a CALL; the invocant resolver looked the name up
    # unqualified in the current package and used "Pkg::f" as a CLASS.  A
    # known package still wins, as in perl.
    my $prog = <<'PL';
package Q; sub m { "m:" . (ref($_[0]) || $_[0]) }
package Known::Cls; sub m { "class:" . $_[0] }
package main;
eval q{ *P::f = sub { bless {}, "Q" }; *Known::Cls = sub { die "called" }; 1 } or die;
print join(' ', P::f()->m, Known::Cls->m, (eval { No::Such()->m; 1 } ? "lived" : "died")), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3393: a qualified Pkg::f()->m whose sub exists at run time calls it; a known package stays a class (perl oracle)');
}

{
    # #3399 (s518e, the Type-Tiny census): caller() with a NEGATIVE level names
    # no frame -- perl answers the empty list / undef.  PCL took `nth` of the
    # negative index and died with a raw CL type error ("The value -1 is not of
    # type UNSIGNED-BYTE"); Error::TypeTiny::throw_cb reads `caller($level - 1)`
    # at level 0, so every Type::Tiny exception died that way and 90 census
    # files printed no TAP at all.
    my $prog = <<'PL';
sub f { my @c = caller(-1); my $s = caller(-1); my @d = caller(-2);
        print scalar(@c), " ", (defined $s ? "def" : "undef"), " ", scalar(@d), "\n" }
f();
my @t = caller(-1); print "top ", scalar(@t), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3399: caller(-1) inside a sub is the empty list / undef, not a CL type error (perl oracle)');
}

{
    # #3400 (s518e, the Type-Tiny census): a module written on
    # Test::Builder::Module asks its CLASS for the builder, then branches on
    # has_plan and calls skip / skip_all / is_passing -- Test::Requires's skip
    # path.  PCL answered none of them, so every file whose optional module is
    # absent DIED with no TAP instead of skipping.
    my $prog = <<'PL';
package Req; use Test::More (); our @ISA = ('Test::Builder::Module');
package main;
use Test::More;
my $b = Req->builder;
print "pre:", (defined $b->has_plan ? $b->has_plan : "undef"), "\n";
plan tests => 2;
print "has:", $b->has_plan, " same:", ($b == Test::More->builder ? 1 : 0), "\n";
$b->skip("no frob");
ok(1, "one");
print "passing:", $b->is_passing, "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3400: Test::Builder::Module->builder, has_plan, skip and is_passing answer as Test::Builder (perl oracle)');
    my $prog2 = <<'PL';
package Req; our @ISA = ('Test::Builder::Module');
package main;
use Test::More;
my $b = Req->builder;
$b->skip_all("needs Frob") if !defined $b->has_plan;
print "not reached\n";
PL
    like(run_cl($prog2), qr/\A1\.\.0 # skip needs Frob\n\z/i,
         '#3400: ->skip_all before a plan prints 1..0 # SKIP and exits (as perl)');
}

{
    # #3346 (s519b): Test::NoWarnings' shape in plain Perl -- `use
    # Test::Builder ()` loads PCL's bridge (never the Test2 stack), the
    # builder's ok / diag / current_test are the TAP layer's, and a module's
    # END block runs its assertion BEFORE the plan-count check, as perl's
    # Test::Builder END runs after a later module's END.
    my $prog = <<'PL';
package NW;
use Test::Builder ();
my $T = Test::Builder->new;
END { $T->ok(1, "no warnings") || $T->diag("there were warnings"); }
package main;
use Test::More;
BEGIN { plan tests => 3; }
ok(1, "a");
Test::Builder->new->ok(1, "b via builder");
note "current=" . Test::Builder->new->current_test;
PL
    is(run_cl($prog), run_perl($prog),
       '#3346: Test::Builder->new->ok / current_test and a module END assertion before the plan check (perl oracle)');
}

{
    # #3373 (s519b): `package P;` switches inside a block give P no class, and
    # Child's @ISA = 'P' left P FORWARD-REFERENCED in CLOS -- a method call on
    # P itself (Class::Method::Modifiers' `$into->can`) died with a raw SBCL
    # FINALIZE-INHERITANCE backtrace.
    my $prog = <<'PL';
do { package MyParent; sub foo { "P" } package Child; our @ISA = "MyParent"; };
print Child->foo, "\n";
my $c = "MyParent";
print $c->can("foo") ? "can" : "cannot", " ", MyParent->foo, " ", (Child->isa("MyParent") ? 1 : 0), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3373: a parent named by @ISA before it has a class answers its own methods (perl oracle)');
}

{
    # #3401 (s518e, the Type-Tiny census): a CORE BUILTIN before `->` is a
    # CALL -- perl's keyword wins over a class name.  `caller->isa("X")`
    # (Type::Utils::extends's "Not a type library" guard) read the CLASS
    # "caller"; 19 census files died there.  A real package still wins.
    my $prog = <<'PL';
package Base0; sub hi { "hi:" . (ref($_[0]) || $_[0]) }
package MyL; BEGIN { our @ISA = ("Base0") }
package main;
sub ext { print join(" ", (caller->isa("Base0") ? 1 : 0), caller->hi, (caller(0))[0]), "\n" }
package MyL; main::ext();
package main; print((time->can("nope") ? 1 : 0), " ", Base0->hi, "\n");
PL
    is(run_cl($prog), run_perl($prog),
       '#3401: caller->isa / caller->m call caller() (scalar: the package), as perl; a package name stays a class (perl oracle)');
}

{
    # #3397 (s520a, the Type-Tiny census's largest family, 50 files / 1,531
    # rows): a QUALIFIED bareword before `->` that the unit knows as a PACKAGE
    # is a CALL when a sub of that name exists at the unit's compile (load) --
    # perl's rule (perlobj: a known sub wins over the class).  Types::Standard
    # installs `Types::Standard::ArrayRef` as a sub, then requires the file
    # that is `package Types::Standard::ArrayRef;` and says
    # `Types::Standard::ArrayRef->inline_check(...)`; PCL read the class.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/Lib";
    open my $l, '>', "$dir/Lib.pm" or die;
    print $l 'package Lib; BEGIN { *Lib::Thing = sub { bless {}, "Obj" } } package Obj; sub hi { "obj" } 1;' . "\n";
    close $l;
    open my $t, '>', "$dir/Lib/Thing.pm" or die;
    print $t 'package Lib::Thing; sub hi { "class" } sub go { Lib::Thing->hi } 1;' . "\n";
    close $t;
    my $prog = qq{use lib "$dir"; use Lib; require Lib::Thing; print Lib::Thing::go(), "\\n";\n};
    is(run_cl($prog), "obj\n",
       '#3397: Pkg::Name->m in a unit loaded after a sub Pkg::Name was installed calls the sub (perl: obj)');
    my $prog2 = <<'PL';
package Foo::Bar; sub hi { "class" } sub new { bless {n => $_[1]}, $_[0] }
package Obj; sub hi { "obj" }
package Plain::K; sub hi { "plain" }
package main;
BEGIN { *Foo::Bar = sub { bless {}, "Obj" } }
my $o = Plain::K->hi;
print Foo::Bar->hi, " ", Foo::Bar::->hi, " ", $o, " ", Plain::K::->hi, "\n";
PL
    is(run_cl($prog2), run_perl($prog2),
       '#3397: a BEGIN-installed sub of a package name wins at the call site; Foo::Bar:: and a plain class stay classes (perl oracle)');
}

{
    # #3397 (s520a, review of its own Type-Tiny runs): `NAME()->m` with
    # PARENTHESES is a CALL in perl whatever packages exist -- the run-time
    # resolver's "a known stash is a class" rule read
    # `Types::Standard::Tuple()->of(...)` as the class once Tuple.pm had
    # loaded (CycleTuple.t 69 -> 8 rows).  Undefined, it dies as perl does.
    my $prog = <<'PL';
package Foo::Bar; sub m { "class:" . (ref($_[0]) || $_[0]) }
package Obj; sub m { "obj" }
package main;
print Foo::Bar->m, "\n";
print eval { Foo::Bar()->m; 1 } ? "lived\n" : "died: " . ($@ =~ /^(Undefined subroutine &Foo::Bar called)/)[0] . "\n";
*Foo::Bar = sub { bless {}, "Obj" };
print Foo::Bar()->m, " ", Foo::Bar->m, "\n";
sub mk { bless {}, "Obj" } print mk()->m, " ", main::mk()->m, "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3397: NAME()->m with parentheses calls NAME even when a package NAME exists; NAME->m keeps the compile-time answer (perl oracle)');
}

{
    # #6707 (s552i): a USED module X::Y whose own package defines a `()` sub
    # named like its LAST component (`use constant Y`): `X::Y->m` read the
    # record of &X::Y::Y as the sub &X::Y ("Undefined subroutine &X::Y";
    # Mojo::IOLoop::TLS->can_tls).  An import's `A::Mk->hi` stays the call.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/X" or die;
    my %file = (
      'X/Y.pm' => 'package X::Y; use constant Y => 0; sub can_t { "can:$_[0]:" . Y } sub inside { X::Y->can_t . "/" . X::Y::->can_t } 1;',
      'X/Z.pm' => 'package X::Z; sub Z () { "Other" } sub m { "z:$_[0]" } package Other; sub m { "other:$_[0]" } 1;',
      'Imp.pm' => 'package Imp; require Exporter; our @ISA = "Exporter"; our @EXPORT = ("Mk", "mk"); '
                . 'sub Mk () { "Obj" } sub mk { "Obj" } package Obj; sub hi { "hi:$_[0]" } 1;');
    for my $f (sort keys %file) { open my $h, '>', "$dir/$f" or die; print $h "$file{$f}\n"; close $h }
    my $prog = qq{use lib "$dir";\n} . <<'PL';
package A; use Imp; package main; use X::Y; use X::Z;
print join(" ", X::Y->can_t, X::Y::->can_t, X::Y::inside(), X::Z->m, X::Y::Y(), X::Y::Y), "\n";
sub late { X::Y->can_t ? "t" : "f" }
my $m = "can_t"; print join(" ", late(), X::Y->$m, eval 'X::Y->can_t'), "\n";
print join(" ", A::Mk->hi, A::mk->hi, Imp::Mk->hi, A::Mk()->hi), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6707: X::Y->m with a constant Y inside module X::Y is the class; an imported qualified sub stays a call (perl oracle)');
}

{
    # #6850 (s553g): the same class name when ANOTHER module that uses X::Y is
    # loaded too: merging that module's facts recorded X::Y's own constant `Y`
    # under package X, so `X::Y->m` called a sub &X::Y.  A real import by the
    # using package (T re-exports C's constant) keeps its qualified call.  FAILS
    # on f894abd3.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/X" or die;
    my %file = (
      'C.pm'   => 'package C; use Exporter "import"; my @l = qw(cc); our @EXPORT = (@l); sub cc () { 3 } 1;',
      'T.pm'   => 'package T; use C; use Exporter "import"; our @EXPORT = qw(cc tt); sub tt { cc + 1 } 1;',
      'X.pm'   => 'package X; use X::Y; sub p { X::Y->can_t } 1;',
      'X/Y.pm' => 'package X::Y; use constant { Y => 5, U => 6 }; sub can_t { "c" . (Y + U) } 1;');
    for my $f (sort keys %file) { open my $h, '>', "$dir/$f" or die; print $h "$file{$f}\n"; close $h }
    my $prog = qq{use lib "$dir";\n} . <<'PL';
use X; use X::Y; use T;
print join(" ", X::Y->can_t, X::p(), X::Y::Y, X::Y::Y() + 1, eval { X::Y(); 1 } ? "lived" : "died"), "\n";
print join(" ", 2 * cc + 1, T::cc, T::cc() + 1, tt), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6850: X::Y->m is the class although X itself uses X::Y, whose constant is named Y (perl oracle)');
}

{
    # #7191 (s555j): the other side of #6850's mark.  MU installs its functions
    # by a RUN-TIME glob loop from a twin package, so the only parse fact of
    # `MU::part { ... } @l` -- the block form, a `(\@@)` slot -- is the
    # prototype MU over-imported from the twin (List::MoreUtils does this).  The
    # record crosses as a hint, also through a third module; it still is no sub
    # &X::Z for `X::Z->m` / `new X::Z(4)`.  FAILS on -166.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/$_" or die for qw(MU X);
    my %file = (
      'MU/PP.pm' => 'package MU::PP; sub part (&@) { my ($c, @l) = @_; my @p; push @{ $p[$c->($_)] }, $_ for @l; @p } '
                  . 'sub any (&@) { my $c = shift; $c->() && return 1 for @_; 0 } sub pushto (\@@) { my $r = shift; push @$r, @_ } 1;',
      'MU.pm'    => 'package MU; use strict; BEGIN { use MU::PP qw(); } my @n = qw(any part pushto); no strict "refs"; '
                  . 'MU->can($_) or *$_ = MU::PP->can($_) for @n; use Exporter (); our @ISA = "Exporter"; our @EXPORT_OK = (@n, ()); 1;',
      'User.pm'  => 'package User; use MU qw(any); sub m { my ($x, $y) = MU::part { $_ > 2 } @_; "@$x/@$y" } 1;',
      'X.pm'     => 'package X; use X::Z; sub p { X::Z->can_t } 1;',
      'X/Z.pm'   => 'package X::Z; sub Z ($) { "Z$_[0]" } sub new { bless { v => $_[1] }, $_[0] } sub can_t { "z" . Z(3) } 1;');
    for my $f (sort keys %file) { open my $h, '>', "$dir/$f" or die; print $h "$file{$f}\n"; close $h }
    my $prog = qq{use lib "$dir";\n} . <<'PL';
use User; use MU qw(any); use X; use X::Z;
my ($e, $o) = MU::part { $_ % 2 } 1 .. 5;
my @a = (1); MU::pushto @a, 2, 3;
print "@$e|@$o @a ", User::m(1 .. 4), " ", (MU::any { $_ == 3 } 1, 3), (any { $_ > 4 } 1, 2), "\n";
my $z = new X::Z(4); print ref $z, $z->{v}, " ", X::Z->can_t, " ", X::p(), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#7191: a qualified block-form call of a sub the module installs from a twin package at run time (perl oracle)');
}

{
    # #6979 (s555j): an assignment whose TARGET IS A CALL.  The value came
    # back as the place and the store was lost without a word, in every door
    # but `f() = V` / `$r->() = V`.  It dies when it is REACHED, as perl does for
    # a sub that is not `:lvalue`: the right side of `=` ran, the sub did not.
    # `local $o->m = V` localized $o itself.  FAILS on -166.
    my $prog = <<'PL';
package Base; sub nolv { print "[ran]"; $_[0]{a} } sub AUTOLOAD { print "[auto]"; 1 } sub DESTROY {}
package Acc; our @ISA = "Base"; sub new { bless { a => 1 }, shift } sub up { my $s = shift; $s->SUPER::nolv = 2 }
package main; my $o = Acc->new; my $m = "nolv"; my $cr = \&Base::nolv; my $x = 1;
sub rhs { print "[rhs]"; 5 } sub f { print "[ran]"; 1 }
sub t { my ($n, $c) = @_; print "$n: "; my $r = eval { ref $c ? $c->() : eval($c) // die $@; 1 }; print $r ? "ok" : "died: " . ($@ =~ /^(.*?(?:&[\w:]+|value))/)[0], " a=$o->{a} x=$x\n" }
t('=',       sub { $o->nolv = rhs() });       t('()=',  sub { $o->nolv(1) = rhs() });
t('dynamic', sub { $o->$m = rhs() });         t('code', sub { $o->$cr = rhs() });
t('class',   sub { Acc->nolv = rhs() });      t('SUPER', sub { $o->up });
t('+=',      sub { $o->nolv += rhs() });      t('.=',   sub { $o->nolv .= rhs() });
t('||=',     sub { $o->nolv ||= rhs() });     t('//=',  sub { $o->nolv //= rhs() });
t('post++',  sub { $o->nolv++ });             t('pre--', sub { --$o->nolv });
t('list',    sub { ($o->nolv, $x) = (rhs(), 4) }); t('(one)', sub { ($o->nolv) = rhs() });
t('ternary', sub { ($x ? $o->nolv : $x) = 12 });   t('AUTOLOAD', sub { $o->zork = rhs() });
t('+(m) =',  sub { +($o->nolv) = rhs() });    t('(+m) =', sub { (+$o->nolv) = rhs() });  t('+(m) +=', sub { +($o->nolv) += rhs() });
t('(+(m) x 2) =', '(+($o->nolv) x 2) = (1, 2); 1'); t('(undef) x 2', sub { (+(undef) x 2, my $z) = (1, 2, 3); print "$z " });
t('undef',   sub { my $u; $u->zork = rhs() });
t('coderef', sub { $cr->($o) += 4 });         t('f()++', 'f()++; 1');  t('f() +=', 'f() += 1; 1');
t('(f(),)',  '(f(), $x) = (3, 4); 1');
t('not reached', sub { $o->nolv = 5 if $o->{none} });
t('elements', sub { sub self { $_[0] } self($o)->{q} = 1; main->can('self')->($o)->{q}++; ($o->{r}, undef) = (7, 8); print "$o->{q}$o->{r} " });
PL
    my $strip = sub { my $s = shift; $s =~ s/ \(PCL: [^)]*\)//g; $s };
    is($strip->(run_cl($prog)), run_perl($prog),
       '#6979: assigning to a call dies where perl does, in every door: = op= ++ list ternary (perl oracle)');
    is(run_cl(<<'PL'), "died a=1 | died x=10 | died 1 A\n", '#6979: a :lvalue method (ns-lvalue-subs): the store dies in `=`, `++` and a substr window');
package A; my $x = 10; sub alpha :lvalue { $_[0]{a} } sub lx :lvalue { $x }
package main; my $o = bless { a => 1 }, "A"; my $re = qr/^Can't modify non-lvalue subroutine call of &A::/;
print eval { $o->alpha = 5; 1 } ? "ok" : $@ =~ $re ? "died" : $@, " a=$o->{a} | ";
print eval { A->lx++; 1 } ? "ok" : $@ =~ $re ? "died" : $@, " x=", A->lx, " | ";
print eval { substr($o->alpha, 0, 1) = "Q"; 1 } ? "ok" : $@ =~ $re ? "died" : $@, " $o->{a} ", ref $o, "\n";
PL
}

{
    # #3369 (s521d): the SINGLE-segment half -- a sub NAME in the CURRENT
    # package makes `NAME->m` a call, as perl compiled the site: one defined
    # ABOVE it (or BEGIN-installed) wins, one defined only BELOW it does not,
    # one installed at RUN time does not; `K::->m`, `'K'->m` and a sub of the
    # name in ANOTHER package keep the class.
    my $prog = <<'PL';
package Obj; sub m { 'obj' }
package K; sub m { 'class' }
package L; sub m { 'L' }
package J; sub m { 'J' }
package M2; sub m { 'M2' }
package M3; sub m { 'M3' }
package main;
sub K { bless {}, 'Obj' }
print join(' ', K->m, K::->m, 'K'->m, L->m, J->m), "\n";
package Other; sub J { 'x' }
package main;
sub L { bless {}, 'Obj' }
BEGIN { *main::M2 = sub { bless {}, 'Obj' } }
*main::M3 = sub { bless {}, 'Obj' };
print join(' ', L->m, M2->m, M3->m), "\n";
package Foo; sub K { bless {}, 'Obj' } print K->m, "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#3369: a same-named sub in the CURRENT package makes NAME->m a call when perl compiled the site after it (perl oracle)');
}

{
    # #6330 (s550e): UNIVERSAL::VERSION with a version OBJECT in $VERSION
    # (version->new / declare / qv, a subclass) or as the requirement uses the
    # object as it is -- its "" text, a leading `v' read dotted whatever the
    # dot count -- where the referent was read and every check died "Invalid
    # version format"; the value is the object's TEXT, never the object; the
    # message prints both normalised when the requirement is dotted-decimal;
    # any OTHER reference still dies (perl's upg_version, overload or not).
    my $prog = <<'PL';
package Foo; use version; our $VERSION = version->new('1.2.3');
package Bar; use version; our $VERSION = version->declare('0.004');
package Baz; use version; our $VERSION = qv('2.3');
package Sv; our @ISA = ('version');
package Qux; our $VERSION = Sv->new('2.0');
package Q; our $VERSION = 'v1.2';
package U; our $VERSION = '1.02_03';
package MyV; use overload '""' => sub { "1.1" }, fallback => 1; sub new { bless {}, shift }
package main;
sub msg { my $e = shift; $e =~ s/ at .* line \d+\.?\n?\z//s; $e =~ s/\n\z//; $e }
sub chk { my ($c, $r) = @_; my $ok = eval { $c->VERSION($r); 1 }; $ok ? "ok" : "[" . msg($@) . "]" }
print "1 ", chk("Foo", "1.2.0"), " ", chk("Foo", "1.3"), "\n";
print "2 ", chk("Bar", "0.003"), " ", chk("Bar", "0.005"), " ", chk("Bar", v0.0.5), "\n";
print "3 ", chk("Baz", "2.2"), " ", chk("Baz", "v2.4"), "\n";
print "4 ", chk("Qux", "1.9"), " ", chk("Qux", "2.1"), "\n";
print "5 ", chk("Q", "1.1"), " ", chk("Q", "1.002"), " ", chk("Q", "2.7.19"), "\n";
print "6 ", join(",", map { my $v = $_->VERSION; "$v:" . ref($v) } qw(Foo Bar Baz Qux)), "\n";
print "7 ", chk("Q", version->new("1.1")), " ", chk("Q", MyV->new), "\n";
my $r = Foo->VERSION("1.0"); print "8 $r:", ref($r), "\n";
print "9 ", chk("U", "1.01"), " ", chk("U", "1.03"), " ", chk("Foo", "1.2_1"), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6330: ->VERSION reads a version OBJECT ($VERSION or the requirement) as it is, answers its text, normalises a dotted message, drops an alpha _ (perl oracle)');
}

{
    # #6711 (s554v): a MUST-WIN shim answers for the copy it displaces.  When
    # the shim's own $VERSION fails a requirement, the first copy of the module
    # on @INC that is not the shim is READ (never run) and a literal version
    # that meets the requirement becomes $M::VERSION.  Doors: `use M V`,
    # `use M V LIST`, M->VERSION(V), UNIVERSAL::VERSION.  The fixtures are
    # plain .pm files shadowing three modules PCL ships as must-win (Hash::Util::FieldHash,
    # Unicode::Normalize, MIME::Base64); under perl they are what loads, so perl is the oracle.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    mkdir "$dir/$_" or die for qw(Hash Hash/Util Unicode MIME);
    my $put = sub { my ($rel, $text) = @_; open my $o, '>', "$dir/$rel" or die; print $o $text; close $o };
    $put->('Hash/Util/FieldHash.pm', <<'PM');
=head1 NAME

 package Hash::Util::FieldHash; $VERSION = '1';

=cut

{ package Hash::Util::FieldHash::Helper; our $VERSION = q(2); }
package Hash::Util::FieldHash;
# $VERSION = '3';
use vars qw($VERSION);
$VERSION = '907.25'; $VERSION = eval $VERSION;
sub import {}
1;
PM
    $put->('Unicode/Normalize.pm', "package Unicode::Normalize v908.1.2;\nsub import {}\n1;\n");
    $put->('MIME/Base64.pm', "package MIME::Base64;\nBEGIN { our \$VERSION = 909.5 }\nsub import {}\n1;\n");
    my $prog = <<"PL" . <<'PL';
use lib '$dir';
PL
use Hash::Util::FieldHash 907.2;
use Unicode::Normalize v908.1 ();
use MIME::Base64;
print "1 $Hash::Util::FieldHash::VERSION ", Hash::Util::FieldHash->VERSION, "\n";
print "2 ", Unicode::Normalize->VERSION, " ", (eval { Unicode::Normalize->VERSION("v908.1.3"); 1 } ? "ok" : "died"), "\n";
print "3 ", (eval { MIME::Base64->VERSION(909.6); 1 } ? "ok" : "died"), "\n";
print "4 ", (eval { MIME::Base64->VERSION(909.4) } || "died: $@"), " $MIME::Base64::VERSION\n";
print "5 ", (eval { UNIVERSAL::VERSION('MIME::Base64', 909.5); 1 } ? "ok" : "died"), "\n";
print "6 ", (eval "use MIME::Base64 910; 1" ? "ok" : "died"), " ", (eval "use MIME::Base64 909; 1" ? "ok" : "died"), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6711: a must-win shim whose version fails a requirement takes the literal version of the copy it displaced on @INC, by every door (perl oracle)');

    # Without a newer copy the check still dies: perl's one tidy line, the
    # statement trappable and the shim's $VERSION untouched.
    my $still = run_cl(<<'PL');
use Hash::Util::FieldHash;
my $before = $Hash::Util::FieldHash::VERSION;
print "1 ", (eval { Hash::Util::FieldHash->VERSION(907); 1 } ? "ok" : $@);
print "2 ", (eval "use Hash::Util::FieldHash 907; 1" ? "ok" : "died"), " ", ($Hash::Util::FieldHash::VERSION eq $before ? "same" : "moved"), "\n";
PL
    like($still, qr/\A1 Hash::Util::FieldHash version 907 required--this is only version [\d._]+ at \S+ line \d+\.\n2 died same\n\z/,
       '#6711: with no newer copy on @INC the requirement still dies, $VERSION unmoved');

    # A version that is not a literal gives no answer, and nothing of the file
    # is run to find it (perl, which loads the copy, is no oracle here).
    my %computed = (
        sprintf  => q{our $VERSION = sprintf '%d.%d', 907, 1;},
        concat   => q{our $VERSION = '907' . '.1';},
        other    => q{our $VERSION = $Carp::VERSION + 907;},
        branch   => q{if ($] > 5) { $VERSION = '907.1' }},
        lexical  => q{my $VERSION = '907.1';},
        later    => q{our $VERSION = do { '907.1' }; $VERSION = '907.2';},
    );
    my $code = '';
    for my $k (sort keys %computed) {
        mkdir "$dir/$k$_" or die for "", qw(/Hash /Hash/Util);
        $put->("$k/Hash/Util/FieldHash.pm", "package Hash::Util::FieldHash;\nBEGIN { print qq{RAN\\n} }\n$computed{$k}\n1;\n");
        $code .= qq({ local \@INC = ('$dir/$k', \@INC); print "$k ", (eval { Hash::Util::FieldHash->VERSION(907); 1 } ? "ok" : "died"), "\\n"; }\n);
    }
    is(run_cl("use Hash::Util::FieldHash;\n$code"), join('', map { "$_ died\n" } sort keys %computed),
       '#6711: a computed version line of the displaced copy gives no answer, the check dies and the file is never run');
}

{
    # #334 (s552h): `can` with a QUALIFIED name -- `can("Pkg::m")`,
    # `can("SUPER::m")`, `can("X::SUPER::m")` -- is split by the method call's
    # own reader (%p-split-method-name) and searched from where it says; the
    # name used to be looked up LITERALLY, so every such `can` was undef.
    # SUPER is the CALLER's package's parents (Helper has none: UNIVERSAL);
    # a package that does not exist searches UNIVERSAL alone and loads
    # nothing (ModZ.pm sits in a `use lib` directory).  The last three lines
    # are Mojo::DynamicMethods::import's shape: `$caller->can('SUPER::can')`
    # called later as `$self->$caller_can($method)`.
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    open my $m, '>', "$dir/ModZ.pm" or die;
    print $m 'package ModZ; sub foo { 1 } $main::modz_loaded = 1; 1;' . "\n";
    close $m;
    my $prog = <<'PL';
sub x { 42 }
package Parent; sub hello { "hi" } sub greet { "P-greet" } sub new { bless {}, shift }
package Child; our @ISA = ('Parent'); sub greet { "C-greet" }
package GrandKid; our @ISA = ('Child');
package Helper;
sub nm { my $f = shift; !defined $f ? 'undef' : !ref $f ? "'$f'" :
  $f == \&UNIVERSAL::can ? 'UNIVERSAL::can' : $f == \&UNIVERSAL::isa ? 'UNIVERSAL::isa' : $f == \&Parent::hello ? 'Parent::hello' :
  $f == \&Parent::greet ? 'Parent::greet' : $f == \&Child::greet ? 'Child::greet' : $f == \&main::x ? 'main::x' : "CODE" }
sub run {
  print "1 ", nm(main->can('main::x')), " ", nm(Child->can('Parent::hello')), " ", nm(Child->can('Child::hello')), " ", nm(GrandKid->can('Child::greet')), "\n";
  print "2 ", nm(Child->can('SUPER::can')), " ", nm(UNIVERSAL::can('Child', 'SUPER::can')), " ", nm(Child->can('SUPER::nosuch')), "\n";
  print "3 ", nm(main->can('ModZ::foo')), " loaded=", ($main::modz_loaded ? 1 : 0), " inc=", (exists $INC{'ModZ.pm'} ? 1 : 0), "\n";
  print "4 ", nm(main->can('No::Such::Pkg::x')), " ", nm(main->can('No::Such::Pkg::can')), " ", nm(Child->can('Parent::SUPER::isa')), " ", nm(Child->can('Child::SUPER::greet')), "\n";
  my $o = Child->new;
  print "5 ", nm($o->can('Parent::greet')), " ", nm($o->can('SUPER::isa')), " ", nm($o->can('greet')), " ", nm(Child->can('UNIVERSAL::can')), " ", nm(main->can('CORE::lc')), "\n";
  my @l = Child->can('SUPER::nosuch'); print "6 ", scalar(@l), "\n";
}
package Kid; our @ISA = ('Parent');
sub greet { "K-greet" }
sub run {
  my $c = Kid->UNIVERSAL::can('SUPER::hello');
  my $k = bless {}, 'Kid'; my $s = 'SUPER::greet';
  print "7 ", Helper::nm(Kid->can('SUPER::hello')), " ", Helper::nm(Kid->can('SUPER::greet')), " ", (defined $c ? $c->() : 'undef'), " ", Helper::nm($k->can('SUPER::greet')), " ", Helper::nm(Kid->can($s)), "\n";
}
package main;
Helper::run(); Kid::run();
package My::Base; sub new { bless {}, shift } sub real { "real" }
package My::App; our @ISA = ('My::Base');
package DM;
sub import {
  my $caller = $_[1];
  my $caller_can = $caller->can('SUPER::can');
  no strict 'refs';
  *{"${caller}::_Dynamic::can"} = sub { my ($self, $method, @rest) = @_; my $can = $self->$caller_can($method, @rest); return undef unless $can; return $can };
  unshift @{"${caller}::ISA"}, "${caller}::_Dynamic";
}
package main;
DM->import('My::App');
my $app = My::App->new;
print "8 ", ($app->can('real') ? 'yes' : 'no'), " ", (defined $app->can('nope') ? 'def' : 'undef'), " ", (My::App->can('real') == \&My::Base::real ? 'My::Base::real' : 'other'), "\n";
PL
    $prog = qq{use lib "$dir";\n} . $prog;
    is(run_cl($prog), run_perl($prog),
       '#334: can() with a qualified name -- Pkg::m, SUPER::m (the caller\'s parents), X::SUPER::m, CORE::m, a missing package (UNIVERSAL, nothing loaded), Mojo::DynamicMethods\' $caller->can(SUPER::can) called as a method (perl oracle)');
}

{
    # #6485 (s552h): a method call LOADS NOTHING.  It used to require the
    # class's file whenever the package did not exist, so a class nothing
    # loaded answered from a module the program never asked for:
    # `Getopt::Long->VERSION` was defined (perl: undef, nothing loaded) and
    # `Cwd->VERSION(3)` passed (perl dies).  What perl's INTERPRETER defines at
    # start-up stays callable without a `use`: version's methods (universal.c),
    # PerlIO::Layer->find (perlio.c).  And `require constant` loads
    # constant.pm (it used to emit nothing, hidden by the auto-require).
    # Lines 10-11: a module the program DID `use` but whose line the compiler
    # lowers without loading the file (parent, base, vars) is loaded at the first
    # method call that names it (p-note-lowered-use).
    # Inverse: on the 4e64edf6 base lines 1, 2, 5 and 8 differ.
    my $prog = <<'PL';
my $v = Getopt::Long->VERSION;
print "1 ", (defined $v ? "def" : "undef"), " ", ($INC{"Getopt/Long.pm"} ? "loaded" : "no"), "\n";
eval { Cwd->VERSION(3) };
print "2 ", ($@ =~ /^Cwd defines neither package nor VERSION--version check failed/ ? "ok" : "bad: $@"), "\n";
print "3 ", (ModX->can('new') ? "can" : "cannot"), "\n";
eval { Foo->bar };
print "4 ", ($@ =~ /^Can't locate object method "bar" via package "Foo" \(perhaps you forgot to load "Foo"\?\)/ ? "ok" : "bad: $@"), "\n";
print "5 ", scalar(grep { m{^(Getopt|Cwd|ModX|Foo)\b} } keys %INC), "\n";
my $vo = version->new("1.2.3");
print "6 $vo ", ($vo > version->parse("1.2") ? "gt" : "le"), " ", version->declare("1.2"), " ", version->qv("1.2"), "\n";
print "7 ", (PerlIO::Layer->find("perlio") ? "yes" : "no"), " ", (defined(PerlIO::Layer->find("nosuch")) ? "def" : "undef"), "\n";
BEGIN { require constant; print "8 ", ($INC{"constant.pm"} ? "inc" : "noinc"), " ", (defined &constant::import ? "import" : "none"), "\n"; constant->import(TWO => 2) }
print "9 ", TWO, "\n";
{ package PA; sub pa { 1 } package PB; sub pb { 1 } package PC; use parent -norequire, 'PA'; BEGIN { parent->import('-norequire', 'PB') } }
use vars '$vq'; print "10 ", (PC->can('pb') ? "can" : "cannot"), " ", (vars->can('import') ? "vars" : "no"), "\n";
eval q{package PD; use base 'PA'; base->import('PB'); 1} or print $@;
print "11 ", (PD->can('pb') ? "can" : "cannot"), " ", (base->can('import') ? "base" : "no"), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6485: a method call loads nothing -- an unloaded class answers VERSION undef, VERSION(N) dies "defines neither package nor VERSION", can() false, a method dies "perhaps you forgot to load"; version->new / PerlIO::Layer->find exist at start-up; require constant loads constant.pm (perl oracle)');
}

{
    # #6709 (s552h): next::method / next::can / maybe::next::method -- perl's
    # mro.pm wrappers over _nextcan, ported into lib/mro.pm: the C3 next
    # method after the RUNNING sub's package in the invocant's linearization,
    # the running sub read off caller() (an anonymous frame skipped, so a
    # closure inside a method finds the method; a set_subname'd anonymous sub
    # is a frame of its own -- Mojo::Base's `weak` constructor).  Inverse: on
    # the 4e64edf6 base the first call dies (`Can't locate object method
    # "method" via package "next"`).
    my $prog = <<'PL';
use mro;
use Sub::Util qw(set_subname);
sub clean { my $e = shift; $e =~ s/ at \S*?([^\/\s]+) line \d+\.\n\z/ at $1/; $e }   # the FILE perl names (its own mro.pm) is compared, not its path or line
package A; sub new { my $c = shift; bless {a => [@_]}, ref $c || $c } sub hello { "A::hello(" . join(",", @_[1..$#_]) . ")" } sub only_a { "A::only_a" }
sub m3 { "A" }
package B; our @ISA = ('A');
sub hello { my $s = shift; "B>" . $s->next::method(1, 2) }
sub probe_can { my $s = shift; my $c = $s->next::can; defined $c ? "can" : "undef" }
sub only_a { my $s = shift; my $c = $s->next::can; "only_a:" . ($c ? $c->($s) : 'none') }
sub missing { my $s = shift; my @r = $s->maybe::next::method; "maybe:" . scalar(@r) }
sub missing_s { my $s = shift; my $r = $s->maybe::next::method; "maybes:" . (defined $r ? "def" : "undef") }
sub dies { my $s = shift; eval { $s->next::method; 1 } ? "lived" : "died[" . main::clean($@) . "]" }
sub anon { my $s = shift; my $f = sub { $s->next::method }; $f->() }
sub only_a_ev { my $s = shift; my $r = eval { $s->next::method }; "ev:" . ($r // "undef:" . main::clean($@)) }
sub m3 { my $s = shift; join "", map { $s->next::method } 1 }
package C; our @ISA = ('A'); sub hello { my $s = shift; "C>" . $s->next::method(@_) } sub m3 { "C>" . $_[0]->next::method }
package D; our @ISA = ('B', 'C'); use mro 'c3'; sub hello { my $s = shift; "D>" . $s->next::method(@_) } sub m3 { "D>" . $_[0]->next::method }
package main;
my $b = B->new;
print "1 ", join(" | ", $b->hello, $b->probe_can, $b->only_a, $b->missing, $b->missing_s, $b->dies), "\n";
print "2 anon: ", (eval { $b->anon } // "died[" . clean($@) . "]"), "\n";
print "3 ", $b->only_a_ev, "\n";
print "4 ", B->new->m3, " | ", D->new->m3, "\n";
print "5 ", D->new->hello(7), "\n";
package E; our @ISA = ('A');
package main;
{ no strict 'refs'; *{"E::_Base::new"} = set_subname("E::_Base::new", sub { my $self = shift->next::method(@_); $self->{w} = 1; $self }); unshift @E::ISA, 'E::_Base'; @E::_Base::ISA = ('A'); }
my $o = E->new(1, 2);
print "6 ", ref($o), " ", join(',', @{$o->{a}}), " w=", ($o->{w} // 'undef'), "\n";
my $f = sub { $_[0]->next::method };
print "7 ", (eval { $f->($b); 1 } ? "lived" : "died[" . clean($@) . "]"), "\n";
package F; our @ISA = ('A'); sub hello { my $s = shift; my $g = sub { $s->next::method(9) }; "F>" . $g->() }
package G; our @ISA = ('A'); sub only_a { my $c = G->next::can; "G:" . ($c ? $c->('G') : 'none') }
package H; our @ISA = ('A'); sub zz { my @x = ($_[0]->maybe::next::method); scalar(@x) }
package main;
print "8 ", F->new->hello, " ", G->only_a, " ", H->new->zz, "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6709: next::method / next::can / maybe::next::method -- C3 next after the running sub, anonymous frames skipped, a set_subname\'d anonymous constructor (Mojo::Base weak), none found dies / answers empty (perl oracle)');
}

{
    # #6709 (s552h, the reviewing session's ruling): next::method reads the
    # running method off the frames, so an anonymous sub perl would count
    # (one RENAMED by Sub::Util::set_subname) must be a frame whatever
    # spelling reaches next::method -- a miss lets the walk use the CALLER's
    # method, and when that caller is a method of the invocant's class it
    # picks the WRONG method (g1 called from B::g1n below: next 'g1n').  The
    # spellings: a dynamic name `->$m` / `->${\ ...}`, `goto &next::method`
    # (perl's own answer is the caller's method there: A::g3(WRONG)), a string
    # eval (the CLONE is the frame: p-cloned-sub), the function call
    # `next::method($x)`, `->can('next::method')->()`, `&next::method`, and a
    # code reference to next::method made OUTSIDE the body and called in it.
    # Inverse: on the 4e64edf6 base every call dies (no next::method).
    my $prog = <<'PL';
use mro; use Sub::Util ();
package A; sub new { bless {}, shift }
for my $i (1 .. 9) { no strict 'refs'; *{"A::h$i"} = sub { "A::h$i" }; *{"A::g$i"} = sub { "A::g$i(WRONG)" } }
package B; our @ISA = ('A');
my $m = "next::method";
*B::h1 = Sub::Util::set_subname("B::h1", sub { "B>" . $_[0]->$m });
*B::h2 = Sub::Util::set_subname("B::h2", sub { "B>" . $_[0]->${\ "next::method"} });
*B::h3 = Sub::Util::set_subname("B::h3", sub { goto &next::method });
*B::h4 = Sub::Util::set_subname("B::h4", sub { "B>" . eval '$_[0]->next::method' });
*B::h5 = Sub::Util::set_subname("B::h5", sub { "B>" . next::method($_[0]) });
*B::h6 = Sub::Util::set_subname("B::h6", sub { "B>" . $_[0]->can('next::method')->($_[0]) });
*B::h7 = Sub::Util::set_subname("B::h7", sub { "B>" . &next::method });
my $nm = \&next::method; my $nc = UNIVERSAL::can("next", "method");
*B::h8 = Sub::Util::set_subname("B::h8", sub { "B>" . $nm->($_[0]) });
*B::h9 = Sub::Util::set_subname("B::h9", sub { "B>" . &$nc($_[0]) });
for my $i (1 .. 9) { no strict 'refs'; my $h = "h$i"; *{"B::g$i"} = Sub::Util::set_subname("B::g$i", sub { $_[0]->$h }) }
package B; sub g1n { $_[0]->h1 }
package main;
my $o = B->new;
sub clean { my $e = shift; $e =~ s/ at \S*?([^\/\s]+) line \d+\.\n\z/ at $1/; $e }
for my $i (1 .. 9) { my $r = eval { my $g = "g$i"; $o->$g }; print "$i via renamed g: ", (defined $r ? $r : "died[" . clean($@) . "]"), "\n" }
my $r = eval { $o->g1n }; print "1 via named g1n: ", (defined $r ? $r : "died[" . clean($@) . "]"), "\n";
for my $i (1 .. 9) { my $h = "h$i"; my $r = eval { $o->$h }; print "$i direct: ", (defined $r ? $r : "died[" . clean($@) . "]"), "\n" }
PL
    is(run_cl($prog), run_perl($prog),
       '#6709: a renamed anonymous sub is a frame for every spelling that reaches next::method (->$m, ->${\...}, goto, string eval, a function call, can, &, a code reference made outside) -- never the caller\'s method (perl oracle)');
}

# ── #6974 (s553i): every class lookup ends with UNIVERSAL AND its own @ISA ──
{
    # The method call searched it, `can` / `isa` / `DOES` and AUTOLOAD did not,
    # and a call on a class nobody declared died before UNIVERSAL was asked.
    my $prog = <<'PL';
sub AAA::hi { "hi $_[0]" } @AAA::ISA = ('GP'); sub GP::gp { 'gp' }
@Has::ISA = ('Par'); sub Par::p { 1 } sub Has::up { $_[0]->SUPER::can('hi') ? 1 : 0 }
sub t { my $c = shift; my @r = (
  eval { $c->hi } // 'die', $c->can('hi') ? 1 : 0, UNIVERSAL::can($c, 'gp') ? 1 : 0, $c->isa('AAA') || 0,
  UNIVERSAL::isa($c, 'GP') || 0, $c->DOES('AAA') || 0, (bless [], $c)->isa('AAA') || 0, UNIVERSAL::isa((bless {}, $c), 'AAA') || 0,
  $c->can("Has::hi") ? 1 : 0, $c->isa('UNIVERSAL')); "@r" }
print "before: ", t($_), "\n" for qw(Par Has Zork);
push @UNIVERSAL::ISA, 'AAA';
print "undeclared: ", Zz->hi, " ", Zy->isa('GP'), "\n";
print "after: ", t($_), "\n" for qw(Par Has Zork UNIVERSAL);
print "SUPER: ", Has->up, "\n";
{ local @UNIVERSAL::ISA = (); print "local: ", t('Has'), "\n" }
eval { Zq->nope }; print $@ =~ /^(Can't locate object method "nope" via package "Zq" \(perhaps you forgot to load "Zq"\?\))/ ? "$1\n" : "other: $@";
sub AAA::AUTOLOAD { my $n = $AAA::AUTOLOAD; return if $n =~ /DESTROY/; "auto $n" }
sub Has::su { $_[0]->Has::SUPER::zip } print Has->zip, " ", Zr->zap, " ", Has->su, "\n";
pop @UNIVERSAL::ISA;
print "popped: ", t($_), "\n" for qw(Par Has Zork);
{ package Ov; sub isa { "own" } } print "DOES override: ", Ov->DOES('x'), " ", Ov->isa('x'), "\n";
PL
    is(run_cl($prog), run_perl($prog),
       '#6974: can / isa / DOES / SUPER:: / AUTOLOAD search @UNIVERSAL::ISA as a method call does, pushed, localised and popped (perl oracle)');
}

{
    # #7423 (s555k): the sub a NAME->m site may call is the CURRENT package's,
    # at the site's compile time.  A module that imports no sub `Wn7' reads
    # the CLASS although main imported one -- the reading asked any package's
    # subs, and at run time the loading file's *package*.  The four
    # combinations (sub here or not, a package of that name or not), the
    # importer itself, a glob import, NAME:: and "NAME".  INVERSE: 0365bb714.
    require File::Temp;
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    my %pm = (
        Wn7   => q{sub import { print "Wn7::import @_[1..$#_]\n" if @_ > 1 } sub m { "Wn7::m $_[1]\n" }},
        Zo7   => q{sub m { "Zo7::m $_[1]\n" }},
        Ex7   => q{require Exporter; our @ISA = 'Exporter'; our @EXPORT = qw(Wn7 Only7); sub Wn7 { 'Zo7' } sub Only7 { 'Zo7' }},
        Gl7   => q{sub import { my $to = caller; *{"${to}::Only7"} = sub { 'Zo7' } }},
        Us7   => q{require Wn7; sub go { Wn7->import('x'); print Wn7->m(1), Wn7::->m(2), "Wn7"->m(3);
                   print eval { Only7->m(4) } // ($@ =~ /(via package "Only7")/ ? "$1\n" : "other $@") }},
        Im7   => q{use Ex7; use Zo7; sub go { print Wn7->m(5), Wn7::->m(6), Only7->m(7) }},
        Ig7   => q{use Gl7; use Zo7; sub go { print Only7->m(8) }},
    );
    for my $m (sort keys %pm) {
        open my $fh, '>', "$dir/$m.pm" or die "$m: $!";
        print $fh "package $m; $pm{$m}\n1;\n";
        close $fh;
    }
    my $prog = "use lib '$dir';\n" . <<'PL';
use Ex7; use Zo7; use Us7; use Im7; use Ig7;
Us7::go(); Im7::go(); Ig7::go();
print Wn7->m(9), Only7->m(10);
{ package P7; sub go { print Wn7->m(11) } } P7::go();
PL
    is(run_cl($prog), run_perl($prog),
       '#7423: NAME->m calls the sub NAME of the CURRENT package only, never one another package imported (perl oracle)');
}
