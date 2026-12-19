#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# global-cell-01.t — the direction-D runtime pair: p-defcell (declare an
# ORDINARY package global as a symbol-macro cell) and p-local-cell (localize
# one).  Task #289, plan docs/direction-d-plan.md; the partition that decides
# WHICH names go through them is Pl::GlobalPartition (global-partition-01.t).
#
# These are the two macros the flip emits, so their contract is pinned here
# rather than checked ad hoc: every row below is a property that, if it broke,
# would break quietly.  The one that nearly went wrong when p-defcell was
# written: DEFINE-ONCE.  Several sections forward-declare the same name, and a
# module can load twice — an unconditional (setf symbol-global-value) would
# WIPE a value an earlier section had already assigned.  Row B is that guard.
#
# Raw CL against the loaded runtime: no transpile, one SBCL spawn.
use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $runtime = "$RealBin/../../cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;
plan tests => 13;

my $LISP = <<'LISP';
(defpackage :usr (:use :cl :pcl))
(in-package :usr)
(p-defcell |$g|   (make-p-box nil))
(p-defcell |@arr| (make-array 0 :adjustable t :fill-pointer 0))
(p-scalar-= |$g| "one")
(format t "A ~a~%" (to-string |$g|))
;; A SECOND declaration (another section, or a module loaded twice) must be a
;; no-op, exactly as defvar is — never a clobber of the assigned value.
(p-defcell |$g| (make-p-box "CLOBBERED"))
(format t "B ~a~%" (to-string |$g|))
(format t "C ~a~%" (p-local-cell |$g| (p-box-for-local "inner") (to-string |$g|)))
(format t "D ~a~%" (to-string |$g|))
(handler-case (p-local-cell |$g| (p-box-for-local "dying") (error "boom"))
  (error () (format t "E ~a~%" (to-string |$g|))))
;; name-based access (the glob / symbolic-ref / eval-free-name helpers all go
;; through these) must reach the SAME cell the symbol macro reads
(format t "F ~a~%" (to-string (symbol-value '|$g|)))
(setf (symbol-value '|$g|) (make-p-box "via-name"))
(format t "G ~a~%" (to-string |$g|))
;; a container cell initializes to its own fresh container
(format t "H ~a~%" (length |@arr|))
LISP

my ($fh, $file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
print $fh $LISP;
close $fh;
my $out = `sbcl @sbcl_rt --load $file 2>&1`;
my %got = map { /^([A-H]) (.*)$/ ? ($1 => $2) : () } split /\n/, $out;

is($got{A}, 'one',      'p-defcell: cell reads and writes through the symbol macro');
is($got{B}, 'one',      'p-defcell is DEFINE-ONCE — a second declaration does not clobber');
is($got{C}, 'inner',    'p-local-cell: the body sees the installed value');
is($got{D}, 'one',      'p-local-cell restores on normal exit');
is($got{E}, 'one',      'p-local-cell restores through a die (unwind-protect)');
is($got{F}, 'one',      'symbol-value reads the same cell as the symbol macro');
is($got{G}, 'via-name', 'a name-based write is visible through the symbol macro');
is($got{H}, '0',        'a container cell initializes to its own fresh container');
diag("sbcl output:\n$out") if grep { !defined $got{$_} } qw(A B C D E F G H);

# ── #6704 (s552e): a cell takes NO thread-local slot ───────────────────────
# SBCL has a fixed number of thread-local slots (4,096 by default) and
# `(boundp 'SYM)' of a constant symbol gives SYM one when the code LOADS.  The
# cell-ensuring macros asked exactly that, so a program whose compiled code
# assigned about 3,500 distinct package variables HALTED the image.  They now
# ask %p-cell-bound-p: the GLOBAL value for a non-special (slot-free), `boundp'
# kept for a special.  I-L are the helper's own answers -- compiled AND
# evaluated (a top-level form loaded from text goes through SBCL's simple
# evaluator, where a `locally (safety 0)' spelling died) -- L being the case
# that separates the two tests: a special inside a dynamic binding whose
# global value is unbound.  M is the mechanism: 100 cells through every
# cell-ensuring macro (one small lambda per cell), compiled in memory and
# through compile-file + load, moves the image's slot count (p-tls-slots)
# by less than a small constant (on the base: hundreds each).
# tools/t/sbcl-floor.t runs this file
# under the SBCL floor too.
{
    my $n = 100;
    my (@decl, @body, @fdecl);
    for my $i (1 .. $n) {
        push @decl, "(p-defcell |\$s$i| (make-p-box nil)) (p-defcell |\$r$i| (make-p-box nil))"
                  . " (p-defcell |\@a$i| (make-array 0 :adjustable t :fill-pointer 0))"
                  . " (p-defcell |%h$i| (make-hash-table :test 'equal))";
        push @body, "(p-scalar-= |\$s$i| 1) (p-scalar-= |\$r$i| (p-backslash |\@a$i|))"
                  . " (p-array-= |\@a$i| (vector 1 2)) (p-hash-= |%h$i| (vector \"k\" 1))"
                  . " (p-setf (p-gethash |%h$i| \"z\") 2) (p-setf (p-aref |\@a$i| 3) 4)"
                  . " (p-push |\@a$i| 5) (p-splice |\@a$i| 0 1)"
                  . " (p-list-= (vector |\$s$i| |\@a$i|) (vector 7 8))"
                  . " (p-local-cell |\$s$i| (p-box-for-local 9) (p-local-cell-if t |\$r$i| (p-box-for-local 1) nil))";
        push @fdecl, "(p-defcell |\$f$i| (make-p-box nil)) (p-scalar-= |\$f$i| $i)"
                   . " (defun |f$i| () (p-local-cell |\$f$i| (p-box-for-local 0) (p-scalar-= |\$f$i| 2)))";
    }
    my ($ffh, $fsrc) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $ffh "(in-package :usr6704)\n", join("\n", @fdecl), "\n";
    close $ffh;
    (my $fout = $fsrc) =~ s/\.lisp\z/.fasl/;
    my $lisp6704 = <<"LISP";
(defpackage :usr6704 (:use :cl :pcl))
(in-package :usr6704)
(defvar *sp*)                       ; a special with NO global value
(let ((c (compile nil '(lambda () (pcl::%p-cell-bound-p |\$never|))))
      (e '(pcl::%p-cell-bound-p |\$never|)))
  (format t "I ~:[NIL~;T~] ~:[NIL~;T~]~%" (funcall c) (eval e)) (finish-output)
  (setf (sb-ext:symbol-global-value '|\$never|) 1)
  (format t "J ~:[NIL~;T~] ~:[NIL~;T~]~%" (funcall c) (eval e)) (finish-output)
  (makunbound '|\$never|)
  (format t "K ~:[NIL~;T~] ~:[NIL~;T~]~%" (funcall c) (eval e))) (finish-output)
(let ((c (compile nil '(lambda () (pcl::%p-cell-bound-p *sp*))))
      (e '(pcl::%p-cell-bound-p *sp*)))
  (format t "L ~:[NIL~;T~] ~:[NIL~;T~] ~:[NIL~;T~]~%" (let ((*sp* 1)) (funcall c)) (let ((*sp* 1)) (eval e)) (funcall c))) (finish-output)
@{[ join "\n", @decl ]}
(let ((u0 (pcl::p-tls-slots)))
  @{[ join "\n", map { "(compile nil '(lambda () $_))" } @body ]}
  (let ((u1 (pcl::p-tls-slots)))
    (load (compile-file "$fsrc" :output-file "$fout"))
    (|f1|)
    (format t "M ~d ~d ~a~%" (- u1 u0) (- (pcl::p-tls-slots) u1) (to-string |\$f$n|)))) (finish-output)
LISP
    my ($lfh, $lfile) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $lfh $lisp6704;
    close $lfh;
    my $out6704 = `sbcl @sbcl_rt --load $lfile 2>&1`;
    unlink $fout;
    my %g = map { /^([I-M]) (.*)$/ ? ($1 => $2) : () } split /\n/, $out6704;
    is($g{I}, 'NIL NIL', '#6704 %p-cell-bound-p: a never-touched symbol has no storage (compiled, evaluated)');
    is($g{J}, 'T T',     '#6704 %p-cell-bound-p: a symbol given a global value has storage');
    is($g{K}, 'NIL NIL', '#6704 %p-cell-bound-p: after makunbound it has none again');
    is($g{L}, 'T T NIL', '#6704 %p-cell-bound-p: a special inside a dynamic binding over an unbound global is bound (the boundp arm), unbound outside it');
    my ($dc, $df, $v) = ($g{M} // '') =~ /^(-?\d+) (-?\d+) (\S+)$/;
    ok(defined $dc && $dc < 8 && $df < 8 && $v eq $n,
       "#6704 mechanism: $n cells through every cell-ensuring macro take no thread-local slot (compiled: "
       . ($dc // '?') . ", compile-file + load: " . ($df // '?') . " slots)");
    diag("sbcl output:\n$out6704") if grep { !defined $g{$_} } qw(I J K L M);
}
