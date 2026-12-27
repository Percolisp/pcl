#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# defclass-01.t — `p-defclass`, the guarded form of the CLOS class that carries
# a Perl package's MRO (task #1518, the other half of #1189's finding; the
# `p-defpackage` guard shipped in s473r is the precedent).
#
# `p-defclass` skips the `defclass` when the class is already there IN THAT
# EXACT SHAPE.  It was filed (#1518) expecting the `p-defpackage` half's prize
# — "12 `ensure-class` per `moo-objs` iteration" — and s473s MEASURED that
# claim false: the preamble a string `eval`'s program carries declares its
# PACKAGE and not its class, so `moo-objs` runs 12 package-readiness tests per
# iteration and exactly 20 class ones IN TOTAL, N-independent, none of them a
# hit.  The change is kept for the emission (no bare host `defclass` in the
# IR) and for correctness if a path ever does re-open one.  These rows are
# therefore about the GUARD BEING RIGHT, not about it being fast.
#
# The word EXACT is the whole safety argument, and it is why this file exists:
# a guard keyed on mere EXISTENCE would freeze a package's parents at whatever
# the first `@ISA` said, so a second `package K; our @ISA = ('PB')` would keep
# dispatching to PA — silently, which is the worst failure mode here.  Rows 2/3
# and 5 are that claim; rows 8/9 are the forward-referenced-parent case (the
# comparison is by class NAME, so it gives the same answer before and after the
# parent class arrives); row 10 is rule 12 — a form carrying SLOTS is a shape
# the readiness test cannot answer, so it dies rather than guessing.
#
# Section B runs the same claims from PERL, through string eval, and every
# expected line is real perl 5.40.3's output for that program.
#
# Inverse guard: on a tree without the change `p-defclass` is not a macro at
# all, so section A dies at load and section C sees a bare `(defclass`.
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
plan tests => 20;

# -- A. the macro and its readiness test, in raw CL (one SBCL spawn) --------
my $LISP = <<'LISP';
(in-package :pcl)
(p-defclass plc-a () ())
(p-defclass plc-b () ())
(p-defclass plc-x (plc-a) ())
(format t "1 ~A~%" (mapcar #'class-name (sb-mop:class-direct-superclasses (find-class 'plc-x))))
(format t "2 ~A~%" (%p-class-ready-p 'plc-x '(plc-a)))
(format t "3 ~A~%" (%p-class-ready-p 'plc-x '(plc-b)))
;; a re-open with the SAME parent must not rebuild: the class OBJECT stays eq
(let ((before (find-class 'plc-x)))
  (p-defclass plc-x (plc-a) ())
  (format t "4 ~A~%" (eq before (find-class 'plc-x))))
;; a re-open with a DIFFERENT parent must rebuild the parent list
(p-defclass plc-x (plc-b) ())
(format t "5 ~A~%" (mapcar #'class-name (sb-mop:class-direct-superclasses (find-class 'plc-x))))
;; a bare class reads as ready against () — CLOS records STANDARD-OBJECT as the
;; direct superclass of (defclass foo () ()), so the two spellings have to be
;; compared in one vocabulary or a bare class would never look ready
(p-defclass plc-c () ())
(format t "6 ~A ~A~%" (%p-class-ready-p 'plc-c '()) (%p-class-ready-p 'plc-c '(plc-a)))
(format t "7 ~A~%" (%p-class-ready-p 'plc-never-defined '()))
;; a forward-referenced parent compares by NAME, before and after it arrives
(p-defclass plc-fwd (plc-later) ())
(format t "8 ~A~%" (%p-class-ready-p 'plc-fwd '(plc-later)))
(p-defclass plc-later () ())
(format t "9 ~A~%" (%p-class-ready-p 'plc-fwd '(plc-later)))
;; slots are refused, loudly (rule 12)
(format t "10 ~A~%"
        (handler-case (progn (eval '(p-defclass plc-s () ((a :initform 1)))) "no-error")
          (error (e) (if (search "slots are not part" (princ-to-string e)) "refused" "other"))))
LISP

my ($lfh, $lfile) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
print $lfh $LISP;
close $lfh;
my $lout = `sbcl @sbcl_rt --load $lfile 2>&1`;
my %got = map { /^(\d+) (.*)$/ ? ($1 => $2) : () } split /\n/, $lout;
diag("raw CL output was:\n$lout") if ! defined $got{10};

is($got{1}, '(plc-a)',  'p-defclass defines the class with the parents it is given');
is($got{2}, 't',        'ready: same class, same direct superclass');
is($got{3}, 'nil',      'NOT ready when the direct superclass differs — the parents are compared, not just existence');
is($got{4}, 't',        'a re-open with the same parents does not rebuild the class (object stays EQ)');
is($got{5}, '(plc-b)',  'a re-open with DIFFERENT parents does rebuild');
is($got{6}, 't nil',    'a parentless class is ready against () and not against a parent');
is($got{7}, 'nil',      'a class that does not exist is never ready');
is($got{8}, 't',        'a forward-referenced parent compares by NAME before the parent arrives');
is($got{9}, 't',        '... and gives the same answer after it arrives');
is($got{10}, 'refused', 'a form carrying SLOTS dies: the readiness test cannot answer for it (rule 12)');

# -- B. the same claims from Perl, via string eval -------------------------
# The shape #1518 is about: a package re-opened by generated code.  Every
# expected line is real perl 5.40.3's output for this program.
sub run_pl {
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

my $prog = <<'EOF';
use strict; use warnings;
package PA; sub new { bless {}, $_[0] } sub who { "PA" }
package PB; sub new { bless {}, $_[0] } sub who { "PB" }
package main;

# a class defined, then RE-OPENED in a string eval with the SAME parent
eval 'package K1; our @ISA = ("PA"); 1' or die $@;
print "1 ", K1->new->who, "\n";
eval 'package K1; our @ISA = ("PA"); sub extra { "K1::extra" } 1' or die $@;
print "2 ", K1->new->who, " ", K1->new->extra, "\n";

# the same package REDEFINED with a DIFFERENT parent: the class is rebuilt,
# not frozen at the first parent
eval 'package K2; our @ISA = ("PA"); 1' or die $@;
print "3 ", K2->new->who, "\n";
eval 'package K2; our @ISA = ("PB"); 1' or die $@;
print "4 ", K2->new->who, "\n";

# a deeper chain built in two evals
eval 'package M1; our @ISA = ("PA"); 1' or die $@;
eval 'package M2; our @ISA = ("M1"); 1' or die $@;
print "5 ", M2->new->who, "\n";
print "6 ", (M2->isa("PA") ? "isa-PA" : "no"), " ", (M2->isa("M1") ? "isa-M1" : "no"), "\n";

# a package re-opened in the SAME file (not an eval)
package R1; our @ISA = ('PA'); sub r { "R1::r" }
package main;
print "7 ", R1->new->who, " ", R1->new->r, "\n";
package R1; sub r2 { "R1::r2" }
package main;
print "8 ", R1->new->who, " ", R1->new->r2, "\n";

# @ISA changed at run time after the class exists
@K1::ISA = ('PB');
print "9 ", K1->new->who, "\n";
EOF
is(run_pl($prog),
   "1 PA\n2 PA K1::extra\n3 PA\n4 PB\n5 PA\n6 isa-PA isa-M1\n"
   . "7 PA R1::r\n8 PA R1::r2\n9 PB\n",
   'a package re-opened by generated code keeps the parents its @ISA names');

# -- C. the emission: every defclass site is guarded -----------------------
# pl2cl writes the class form at seven sites (Pl/Parser.pm x6, Pl/Parser2.pm
# x1).  A bare `(defclass` left anywhere in an emitted program is one of them
# unconverted — the inverse guard, and the thing that would quietly put the
# cost back.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'EOF';
package Animal; sub new { bless {}, shift } sub speak { "..." }
package Dog; our @ISA = ('Animal'); sub speak { "woof" }
package main;
print Dog->new->speak, "\n";
EOF
    close $fh;
    my $cl = PCLCore::transpile(qq{$pl2cl $pl_file});
    my $guarded = () = $cl =~ /\(p-defclass /g;
    my $bare    = () = $cl =~ /\(defclass /g;
    ok($guarded >= 2 && $bare == 0,
       "every emitted class form is a p-defclass (guarded $guarded, bare $bare)");
}

# -- D. the EIGHTH site (s514c, #3120): a `package X;` switch INSIDE a sub
# body.  It runs every time the sub does -- Moo's Sub::Quote accessors are
# exactly `package X; sub {...}`, and the bare `defclass` this site wrote was
# 12 class redefinitions per moo-objs iteration, 77 % of that row's run.
# Inverse guard: on the base this emission carries one bare `(defclass`.
{
    my $src = <<'EOF';
package Base1; sub new { bless {}, shift } sub who { "Base1" }
package main;
sub f { package Foo; our @ISA = ('Base1'); return __PACKAGE__ . Foo->new->who }
print f(), "\n" for 1 .. 3;
my $g = eval 'sub { package Bar; return __PACKAGE__ }' or die $@;
print $g->(), $g->(), "\n";
EOF
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $src;
    close $fh;
    my $cl = PCLCore::transpile(qq{$pl2cl $pl_file});
    my $bare = () = $cl =~ /\(defclass /g;
    is($bare, 0, 'a package switch inside a sub body emits p-defclass, never a bare defclass');
    # perl 5.40.3's output for $src (probed s514c)
    is(run_pl($src), "FooBase1\nFooBase1\nFooBase1\nBarBar\n",
       'a sub that re-enters its package every call keeps its class and parents');
}

# #3140 (s514f): a RUN-TIME `package X;` switch inside a bare block that also
# holds a `local` takes the nested-switch path, which used to emit
# `(p-defclass X::plc-x () ())` -- re-defining the class `use base` had just
# given its parents -- and `use base`'s @ISA push was read in the enclosing
# section's package (main's @ISA).  perl's `package X;` never changes @ISA.
# Expected lines are perl 5.40.3's output (probed s514f).  Inverse: on the
# base 8f2fa11c rows 1-2 die "Can't locate object method "hi" via package".
{
    my $src = <<'EOF2';
package Implement; sub hi { "hi" }
package main;
{ package Bar; use base qw(Implement); local $\ = ""; print Bar->hi, " [@Bar::ISA] [@main::ISA]\n"; }
EOF2
    is(run_pl($src), "hi [Implement] []\n",
       '#3140: use base inside a block with a local keeps its parents; main::@ISA untouched');
    $src = <<'EOF2';
package Implement; sub hi { "hi" } sub new { bless {}, shift }
package Other; sub yo { "yo" }
package main;
{ package Baz; use parent -norequire, qw(Implement); local $, = ""; print Baz->hi, " [@Baz::ISA]\n"; }
{ package P1; use parent -norequire, 'Implement'; local $x = 1; package P2; use parent -norequire, 'Other'; local $y = 2;
  print P1->hi, P2->yo, " [@P1::ISA] [@P2::ISA] [@main::ISA]\n"; }
print UNIVERSAL::isa('Baz','Implement') ? "isa\n" : "not\n";
{ package Baz; local $z = 3; print Baz->hi, " again [@Baz::ISA]\n"; }
print __PACKAGE__, "\n";
EOF2
    is(run_pl($src), "hi [Implement]\nhiyo [Implement] [Other] []\nisa\nhi again [Implement]\nmain\n",
       '#3140: use parent, two switches in one block, and re-entering the package keep every class its parents');
    $src = <<'EOF2';
package Implement; sub hi { "hi" }
package main;
{ package Bar; use base qw(Implement); print Bar->hi, " [@Bar::ISA] [@main::ISA]\n"; }
EOF2
    is(run_pl($src), "hi [Implement] []\n",
       '#3140 control: the same block without a local (the section path) is unchanged');
}

# -- E. #1570 (s522b): a parent the READER has not seen.  `our @ISA` inside a
# BEGIN that `require`s its parent is ONE top-level form, read whole before the
# require runs; the parent was written as the qualified symbol
# `Exporter::plc-exporter` and the file died at READ time ("Package Exporter
# does not exist").  Parents are now package NAMES resolved when the form runs.
# Expected lines are perl 5.40.3's output (probed s522b).  Inverse: on the
# aff112d7 base the first program dies at read time; the second is a
# must-stay (multi-segment parents and a never-defined parent).
{
    my $src = <<'EOF2';
BEGIN { package Cfg; our @ISA = ("Exporter"); require Exporter; }
print Cfg->can("import") ? "can\n" : "no\n";
package Cfg2; BEGIN { our @ISA = ("Exporter") } package main; print "ok\n";
EOF2
    is(run_pl($src), "can\nok\n",
       '#1570: an @ISA parent whose package the reader has not seen does not kill the read');
    $src = <<'EOF2';
BEGIN { package Role::X; sub rx { "rx" } }
BEGIN { package My::K; our @ISA = ("Role::X"); }
package A; our @ISA = ("Nope");
package main;
print My::K->rx, " ", (My::K->isa("Role::X") ? 1 : 0), " ", (defined(A->can("x")) ? "def" : "undef"), "\n";
EOF2
    is(run_pl($src), "rx 1 undef\n",
       '#1570: a multi-segment parent dispatches; a never-defined parent answers can() quietly');
}

# #8630 (s556k): an @ISA the HOST's class order refuses -- a parent named before a
# class that has it as a LATER parent -- is legal under perl's depth-first
# order; only `use mro "c3"' dies, with perl's text.  A parent list rewritten
# later (K0) keeps its children.  Expected text: live perl 5.40.3.  INVERSE: the
# base dies at load with SBCL's "class precedence list" text.
is(run_pl(<<'PL'), <<'OUT', '#8630: a hierarchy with no C3 order loads and dispatches depth-first');
package X1; sub new { bless {}, shift } sub who {'X1'} package X2; sub who {'X2'}
package Y1; BEGIN { our @ISA = ('X1','X2') } package Q2; BEGIN { our @ISA = ('X2', 'Y1') } sub q {1} package Q3; BEGIN { our @ISA = ('Q2') } sub r {2} package Q4; use parent -norequire, 'X2', 'Q2'; sub s {3}
package L1; BEGIN { our @ISA = ('L2') } package L3; sub ok {1} package P0; sub pz {'pz'} package K0; BEGIN { our @ISA = ('P0', 'X2') } package K1; BEGIN { our @ISA = ('X2','K0') } sub k {'k'} package K0; BEGIN { @K0::ISA = ('X2', 'P0') }
package main; print "1: ", Q2->q, Q2->who, "\n"; print "2: ", Q3->r, Q3->q, Q3->who, ref(Q3->new), "\n"; print "3: ", Q4->s, Q4->q, Q4->who, (Q4->isa('X1') ? 1 : 0), "\n"; print "4: ", K1->k, K1->pz, "\n";
print "6: ", eval 'package E1; our @ISA = ("X2","Y1"); sub e {"e"} package main; E1->e . E1->who' // $@, "\n"; print "5: ", eval 'package E2; use mro "c3"; BEGIN { our @ISA = ("X2","Y1") } sub e {"e"} package main; E2->e' // (split /\n/, $@)[0], "\n";
PL
1: 1X2
2: 21X2Q3
3: 31X21
4: kpz
6: eX2
5: Inconsistent hierarchy during C3 merge of class 'E2':
OUT
