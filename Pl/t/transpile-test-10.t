#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Transpile tests part 10 — the direction-D global-cell flip (tasks #289/#290).
# An ORDINARY package global is now a symbol macro over its own global cell
# (p-defcell) instead of a `defvar` special, and `local` on one lowers to
# p-local-cell instead of a dynamic `let`.  The rows here are the SEMANTIC
# consequences, each probed against real perl (docs/direction-d-plan.md §3).
# NEW TESTS GO HERE — the biggest file bounds the parallel suite's wall time
# (one SBCL spawn per row), so start a new file rather than grow one.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

# Path to pl2cl and runtime
my $project_root = "$RealBin/../..";
my $pl2cl = "$project_root/pl2cl";
my $runtime = "$project_root/cl/pcl-runtime.lisp";
# Optional saved-core fast path (PCL_TEST_CORE=1); source-load otherwise.
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

# Check dependencies
plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;

# Run a Perl snippet and return output
sub run_perl {
    my ($code) = @_;
    my $full_code = 'use feature "state"; use Cwd; ' . $code;
    # Shell-escape embedded single quotes ('…' -> '\''), or any tick in the
    # snippet truncates the -e arg.
    (my $sh_code = $full_code) =~ s/'/'\\''/g;
    my $output = `perl -e '$sh_code' 2>&1`;
    return $output;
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
    $output =~ s/^\s*\n//gm;

    return $output;
}

# Test helper: compare Perl and CL output
sub test_transpile {
    my ($name, $code) = @_;
    my $perl_out = run_perl($code);
    my $cl_out = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL: $cl_out");
}

# Transpile-only helper (no SBCL spawn) for the two emission-shape rows.
sub transpile {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return PCLCore::transpile(qq{$pl2cl $pl_file});
}

# …and its sibling for the ONE row that asserts pl2cl REFUSES an input: it
# wants the diagnostic, which is the stream transpile() judges.
sub transpile_stderr {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my (undef, $err) = PCLCore::transpile_raw(qq{$pl2cl $pl_file});
    return $err;
}

# ---------------------------------------------------------------------------
# THE PARTITION, as emitted.  An ordinary user global is declared with
# p-defcell (symbol macro over its own global cell); $a/$b — bound by the sort
# lowering, so a dynamic binding IS the mechanism — stay defvar.  Pinning both
# arms in one row is the point: a partition that answers the same for both
# would still pass a one-arm test.
# ---------------------------------------------------------------------------
{
    my $cl = transpile('our $counter = 0; $counter++; print "$counter\n";');
    like($cl, qr/\(p-defcell \$counter /, 'ordinary global declared as a cell');
    like($cl, qr/\(defvar \$a \(make-p-box nil\)\)/,
         'the sort pair stays a defvar (exception set)');
}

# `local` follows the same partition: ordinary → p-local-cell (save/install/
# restore over the cell), exception → today's dynamic let.  Both in one file so
# the row fails if either arm drifts.
{
    my $cl = transpile('our $g = 1; sub w { local $g = 2; local $_ = "u"; f() } sub f {}');
    like($cl, qr/\(p-local-cell \$g /, 'local on an ordinary global uses the cell');
    like($cl, qr/\(let \(\(\$_ \(p-box-for-local/,
         'local on $_ keeps the dynamic let');
}

# ---------------------------------------------------------------------------
# §3.1 — a called sub must see the PACKAGE variable, not the caller's `my`
# shadow of the same name.  Under the old defvar model the caller's `let` was a
# dynamic binding, so the shadow leaked into the callee (this is what the
# poisoned-`my` rename machinery existed to paper over).
# ---------------------------------------------------------------------------
test_transpile('a my-shadow does not leak into a called sub', '
our $x = "global";
sub show { print "sub sees: $x\n" }
sub caller_with_my { my $x = "lexical"; show(); print "my sees: $x\n"; }
caller_with_my();
print "after: $x\n";
');

# §3.2 — a symbolic ref names the PACKAGE variable even where a `my` of the
# same name is in scope (perl: symbolic refs never see lexicals).
test_transpile('symbolic deref under a my-shadow reads the package variable', '
our $x = "global";
sub deref { my $x = "lexical"; my $n = "x"; no strict "refs"; print "symref: ${$n}\n"; }
deref();
');

# §3.3 — p-local-cell restores through a non-local exit, not just a normal one.
test_transpile('local on a cell restores after die', '
our $g = "outer";
sub boom { local $g = "inner"; die "bang\n" }
eval { boom() };
print "err=$@";
print "after die: $g\n";
');

# §3.4 — a declared-but-never-assigned global still reads as undef (p-defcell
# initializes the cell exactly once, like defvar).
test_transpile('never-assigned globals read as undef/empty', '
our $never; our @none; our %nohash;
print "never: [", (defined $never ? $never : "undef"), "]\n";
print "sizes: ", scalar(@none), " ", scalar(keys %nohash), "\n";
');

# ---------------------------------------------------------------------------
# `foreach $pkgvar (LIST)` IMPLICITLY LOCALIZES the package variable: the body
# (and anything it calls) sees the current element, and the old value is back
# after the loop.  With the loop var in a cell a plain `let` would install a
# lexical shadow the callee cannot see — so the loop macros localize the cell
# instead (%p-cell-loop-var-p).  Both loop flavors are here because they are
# separate expanders (p-foreach and p-foreach-range).
#
# NOT covered here: `for my $i (…)` where `$i` is ALSO a package global still
# lets the callee see the loop value (perl: it sees the global).  Probed at
# HEAD and after this change — identical, a pre-existing divergence; task #294.
# ---------------------------------------------------------------------------
test_transpile('foreach over a package global localizes the cell', '
our $i = "before";
sub peek { print "  callee sees: $i\n" }
for $i (1, 2) { print "body: $i\n"; peek() }
print "after list: $i\n";
for $i (7 .. 8) { print "range: $i\n"; peek() }
print "after range: $i\n";
');

# A loop that exits early must still restore — the restore is an
# unwind-protect, not a fall-through assignment.
test_transpile('foreach over a global restores after last/die', '
our $i = "before";
for $i (1, 2, 3) { last if $i == 2 }
print "after last: $i\n";
eval { for $i (1, 2, 3) { die "stop\n" if $i == 2 } };
print "after die: $i\n";
');

# ---------------------------------------------------------------------------
# One `local` statement can name several variables of BOTH partitions at once;
# the ordinary ones become nested cell opens and the exception ones stay in the
# let, and every one of them must restore.
# ---------------------------------------------------------------------------
test_transpile('mixed local: cells and dynamic bindings restore together', '
our @arr = (1,2,3); our %h = (a=>1); our $s = "S";
sub dump_all { print "in: @arr / ", join(",", map {"$_=$h{$_}"} sort keys %h), " / $s / $_\n" }
sub work { local @arr = (9); local %h = (z=>26); local $s = "T"; local $_ = "underscore"; dump_all() }
$_ = "outer_";
work();
dump_all();
');

# A multi-variable `local` with an initializer: the RHS reads the OLD values
# (it is evaluated in the let, before any cell is overwritten).
test_transpile('local (LIST) = RHS reads the old values', '
our ($p, $q) = ("P", "Q");
sub swap { local ($p, $q) = ($q, $p); print "in: $p $q\n" }
swap();
print "out: $p $q\n";
');

# ---------------------------------------------------------------------------
# #295 (the flip's one regression, fixed s383): an eval site inside a compiled
# eval body carries %p-eval-env% — the enclosing eval's capture alist, held as
# a LEXICAL the eval's subs close over (ir-spec §9.1's pad-chain continuation).
# fred1: sub defined inside an eval, called after it returns — its own eval
# must see the file's `my $zzz` (= 1), in both calls (the caller's block
# shadow is not in its pad chain).  fred2: same through TWO eval levels (the
# env threads).  fact: `my $fact` referenced by its own eval text at every
# recursion depth, plus `local` of an ordinary global inside eval mode
# (p-local-cell's lexical rebind must agree with the threaded env).
# ---------------------------------------------------------------------------
test_transpile('eval-defined subs keep the eval scope; env threads through nesting', '
$::zzz = $::zzz = 0;
my $zzz = 1;
eval q{ sub fred1 { print "f1: ", eval(q($zzz)), "\n" } };
fred1();
{ my $zzz = 2; fred1() }
eval q{ eval q{ sub fred2 { print "f2: ", eval(q($zzz)), "\n" } } };
fred2();
our $foo; $foo = 5;
my $fact = q{ local($foo) = $foo; $foo <= 1 ? 1 : $foo-- * (eval $fact) };
print "fact: ", eval($fact), "\n";
print "foo after: $foo\n";
');

# ---------------------------------------------------------------------------
# #294: `foreach MY $x` binds a LEXICAL even when a package variable of the
# same name exists.  Since the flip the two are spelled the same symbol, so
# the loop macro used to read the global cell out of its macroexpansion
# environment and localize it — a sub called from the body then saw the loop
# value, and a closure made in the body saw the post-loop restore.  The
# compiler now states the declaration (`:my t`).  The third row is the case
# the fix must NOT break: `foreach $x` over a package global, where perl DOES
# localize and a called sub MUST see the current element.
# ---------------------------------------------------------------------------
test_transpile('foreach my $x does not localize a same-named global', '
our $i = "global";
sub see { return $i }
for my $i (1..3) { print see(), "\n" }
print see(), "\n";
');

test_transpile('foreach my $x closure capture with a same-named global', '
our $n = "global";
my %f;
for my $n ("A".."C") { $f{$n} = sub { $n } }
print $f{A}->(), $f{B}->(), $f{C}->(), " $n\n";
');

test_transpile('foreach over a package global still localizes for callees', '
our $g = "before";
sub peek { return $g }
for $g (1..3) { print peek(), "\n" }
print peek(), "\n";
');

# ---------------------------------------------------------------------------
# #291 family 1 (`__shadow__`, s299 / postfixderef.t): a `my` in a nested BARE
# BLOCK whose name is also a package global at file level.  The block lexical
# used to be renamed to NAME__shadow__N so the global could keep its
# declaration; now both keep the name — the `let` shadows the symbol macro,
# and the global's value survives the block untouched.
# ---------------------------------------------------------------------------
test_transpile('block my shadows a same-named package global, all three sigils', '
@a = (1,2,3);
$s = "S-global";
%h = (k => "H-global");
{ my ($s, @a, %h); @a = (4,5); $s = "S-block"; $h{k} = "H-block";
  print "in: @a $s $h{k}\n"; }
print "out: @a $s $h{k}\n";
');

# ---------------------------------------------------------------------------
# #291 family 2 (`__cond__`, defins.t): a `my` in a CONDITION or C-for head
# whose name is also a package global.  Same story as family 1 — the head's
# `my` is a lexical shadow, the global keeps its cell and its value.  The
# `our` spelling is included because `our` is what genuinely creates a global,
# and it was the case the deleted pass treated as most certainly poisoned.
# ---------------------------------------------------------------------------
test_transpile('condition-my and C-for-my shadow same-named package globals', '
our $err = "E-global";
our $i   = "I-global";
my @l = (1,2);
while (my $l = shift @l) { print "w:$l\n" }
if (my $err = "E-inner") { print "if:$err\n" }
for (my $i = 0; $i < 2; $i++) { print "f:$i\n" }
print "out: $err $i\n";
');

# ---------------------------------------------------------------------------
# #291 family 3 (`__emb__`, #265/#272): an expression-embedded `my` inside a
# sub body whose name another sub mentions.  The let-hoist's veto — "that sub
# shares the forward-declared global as its cell" — is true at FILE level and
# false inside a sub body, so the veto is no longer asked there and the decl
# binds a plain lexical.  Rows: (a) named-sub body, (b) ANON-sub body (#272),
# (c) the FILE-level shape the veto exists for, which must still share the one
# cell (Capture-Tiny's Utils.pm, #199).
# ---------------------------------------------------------------------------
test_transpile('embedded my inside a sub body vs the file-level shared cell', '
sub setter { ($x, $y) = ("SX", "SY") }
sub foo3   { ++my $x->{foo}; return $x->{foo} }
setter();
print "named: ", foo3(), foo3(), " x=$x y=$y\n";
my $anon = sub { ++my $x->{foo}; return $x->{foo} };
print "anon: ", $anon->(), $anon->(), " x=$x\n";
my $tmp = "/tmp/pcl-291emb-$$.txt";
open my $fh, ">", $tmp or die "w: $!";
sub w { print $fh "shared\n" }
w();
close $fh;
open my $in, "<", $tmp or die "r: $!";
print "file: ", scalar(<$in>);
close $in;
unlink $tmp;
');

# ---------------------------------------------------------------------------
# #298: `my $c = bless $c, "C3"` — a SELF-REFERENTIAL init whose only depth-0
# low-prec token is a list-operator argument separator.  The syntactic
# pre-check reads that comma as a statement tail and used to refuse the whole
# file; PExpr, which owns the `my $c = h 1, 2` ambiguity, parses it as one
# assignment, so the run is lowered in the OUTER scope and its RHS goes into
# the p-box-init binding.  `our $c1` is what makes this reachable on main: it
# stops the block-shadow rename from covering the name.
# ---------------------------------------------------------------------------
test_transpile('self-referential my-init whose comma is a list-op separator', '
our $c1 = bless(\(my $s = "x"), "C");
{ my $c1 = bless $c1, "C3"; print "in:", ref($c1), "\n" }
print "out:", ref($c1), "\n";
our @l = (3, 1, 2);
{ my @l = sort { $a <=> $b } @l; print "sorted:@l\n" }
print "orig:@l\n";
');

# ---------------------------------------------------------------------------
# #297: EVERY `my` in a C-for HEAD scopes to the loop and needs its own `let`.
# The init counter always had one; a `my` in the CONDITION or the STEP, and a
# list/array init `_single_scalar_decl` declines (`my ($x) = …`, `my @a = …`),
# lowered to a bare write into the package cell — so the name stayed defined
# (and shared with the global) after the loop.  The `__cond__` rename was the
# only thing scoping them, which is why this had to be fixed before #291 can
# delete it.  Rows: condition-my, step-my, list-init, array-init, and a
# multi-counter init with a condition-my on top.
# ---------------------------------------------------------------------------
test_transpile('every my in a C-for head is scoped to the loop', '
my $j = 3;
for (my $i = 0; (my $k = $i) < $j; ++$i) { }
print defined($k) ? "k:DEFINED\n" : "k:undef\n";
for (my $n = 0; $n < 2; my $s = $n, ++$n) { }
print defined($s) ? "s:DEFINED\n" : "s:undef\n";
for (my ($x) = (0); $x < 2; $x++) { print "x=$x\n" }
print defined($x) ? "x:DEFINED\n" : "x:undef\n";
for (my @a = (1,2); @a; shift @a) { print "n=", scalar(@a), "\n" }
print defined($a[0]) ? "a:DEFINED\n" : "a:undef\n";
for (my $p = 0, my $q = 2; (my $r = $p) < $q; ++$p) { }
print defined($r) ? "r:DEFINED\n" : "r:undef\n";
');

# INVERSE: the same-named package GLOBAL must keep its cell AND its value —
# the head `my` is a lexical shadow, so a sub called from the body still reads
# the global (the #294 shape one construct over), and the global is untouched
# after the loop.  This is the row that fails if the new let were a dynamic
# rebind or if it swallowed the global's declaration.
test_transpile('C-for head my shadows a same-named global, callee still sees it', '
our $k = "global";
sub see { $k }
my $j = 2;
for (my $i = 0; (my $k = $i) < $j; ++$i) { print see(), "|", $k, "\n" }
print "after:", $k, "\n";
');

# ---------------------------------------------------------------------------
# #296: a `my`/`state` of an EXCEPTION-partition name binds a symbol that is
# PROCLAIMED SPECIAL, so its `let` was a DYNAMIC rebinding — a closure made
# inside lost the value at scope exit.  The declaration is renamed to a fresh
# non-special symbol.  Every shape in one row: sub-local (the reproducer),
# `%ENV` (the rename is name-decidable, not $a/$b-specific), `for my $a`
# (#294's `:my t` binds it lexically, which is the same trap), file-level
# captured by a named sub (the pass must run BEFORE the capture promotion),
# and a block shadow whose global must survive.
# ---------------------------------------------------------------------------
test_transpile('exception-named my binds a LEXICAL: closures, foreach, capture', '
sub mk { my $a = shift; return sub { $a } }
print "closure:", mk("F")->(), mk("G")->(), "\n";
sub mkb { my $b = shift; return sub { $b } }
print "closureb:", mkb("F")->(), mkb("G")->(), "\n";
sub mke { my %ENV = (K => $_[0]); return sub { $ENV{K} } }
print "closureE:", mke("F")->(), mke("G")->(), "\n";
my @c;
for my $a (1,2,3) { push @c, sub { $a } }
print "foreach:", join(",", map { $_->() } @c), "\n";
our $g = "GLOBAL";
sub see { $g }
{ my $g = "inner"; print "shadow:$g see:", see(), "\n" }
print "after:$g\n";
');

# INVERSE — the partition itself must not move: sort still binds the package
# $a/$b pair, in main AND (per #287) in the package the comparator was
# COMPILED in.  The middle row asserts what the comparator OBSERVED, never the
# resulting ORDER: with a `my $a` in scope perl gives the comparator the
# LEXICAL, and an inconsistent comparator's output order is the sort
# ALGORITHM's answer (mergesort vs stable-sort), not a claim PCL can make.
test_transpile('sort still binds the package $a/$b pair; a lexical $a wins inside', '
my @s = sort { $a <=> $b } (3, 1, 2);
print "plain:@s\n";
{
  my $a = "LEX";
  my %seen;
  my @t = sort { $seen{$a eq "LEX" ? "LEX" : "PKG"} = 1; 0 } (7, 9);
  print "observed:", join(",", sort keys %seen), "\n";
}
my @u = sort { $a <=> $b } (5, 4);
print "again:@u\n";
package Foo;
our @q = (30, 10, 20);
sub go { my @r = sort { $a <=> $b } @q; return "@r" }
package main;
print "pkg:", Foo::go(), "\n";
');

# ---------------------------------------------------------------------------
# #301 (not direction-D; lands here because this is the current NEW-TESTS file).
# A heredoc is RAW exactly when its terminator is SINGLE-quoted, and perl allows
# both `~` and whitespace between `<<` and a quoted terminator.  Four separate
# hand-written regexes used to answer "does this heredoc interpolate?" and every
# one was narrower than perl, so `<< 'E'` / `<<~'E'` / `<<~ 'E'` were run through
# string interpolation — variables vanished and `\n` collapsed, silently.  All
# seven spellings in ONE row: the interpolating three are the inverse, and they
# are what a fix that simply stopped interpolating heredocs would break.
# ---------------------------------------------------------------------------
test_transpile('heredoc raw-vs-interpolating, all seven marker spellings', <<'PL301');
my $x = "XX"; my @y = ("A","B");
my %r;
$r{"<<'E'"}   = <<'E1';
raw $x @y \n
E1
$r{"<< 'E'"}  = << 'E2';
raw $x @y \n
E2
$r{"<<~'E'"}  = <<~'E3';
    raw $x @y \n
    E3
$r{"<<~ 'E'"} = <<~ 'E4';
    raw $x @y \n
    E4
$r{'<<"E"'}   = <<"E5";
dq $x @y \n
E5
$r{'<< "E"'}  = << "E6";
dq $x @y \n
E6
$r{'<<~"E"'}  = <<~"E7";
    dq $x @y \n
    E7
for my $k (sort keys %r) { my $v = $r{$k}; $v =~ s/\n/N/g; printf "%-10s => [%s]\n", $k, $v }
PL301

# INVERSE: a genuine below-assignment TAIL must still be refused — its tail
# runs inside the new binding, which the p-box-init shape cannot express.
{
  my ($fh, $tmp) = tempfile(SUFFIX => '.pl');
  print $fh qq{our \$x = "O";\n{ my \$x = \$x, 1; print "\$x\\n"; }\n};
  close $fh;
  my $err = `$pl2cl \Q$tmp\E 2>&1 >/dev/null`;
  like($err, qr/self-referential my-init with a below-assignment tail/,
       'a real `my $x = $x, 1` tail is still refused');
  unlink $tmp;
}

# ---------------------------------------------------------------------------
# #296-B1: the STRING-EVAL half of the exception-name rename.  A `my $a` the
# rename moved to a fresh symbol must still be what an eval compiled in its
# scope reads — and an eval compiled with NO such lexical in scope must still
# read sort's dynamically-bound $a.  The discriminator is the capture alist,
# which is perl's own rule (fable-answers-s385.md §2a).  All five rows of the
# ruled acceptance table in one snippet; perl is the oracle.
# ---------------------------------------------------------------------------
test_transpile('string eval sees a renamed exception-name lexical; without one, sort still wins', '
our $seen;
{ my $a = "IN"; print "1: ", eval q{"[$a]"}, "\n"; }
{ my $f; { my $a = "CAP"; $f = eval q{sub { "[$a]" }}; } print "2: ", $f->(), "\n"; }
{ my $cmp = eval q{sub { $a <=> $b }}; my @s = sort $cmp (2,3,1);
  print "3: ", join(",", @s), "\n"; }
{ my $a = 5; my $cmp = eval q{sub { $seen = $a; 0 }}; my @s = sort $cmp (2,3,1);
  print "4: a=$seen\n"; }
{ my $a = "orig"; eval q{$a = "W"}; print "5: $a\n"; }
');

# The FILE-level twin: a named sub is hoisted out of the file-level scope, so
# only the promotion-to-cell path reaches it — the rename must stand aside
# there (task #296 reproducer 2), while a file-level closure over the same
# declaration keeps working.
test_transpile('a file lexical named $a reaches an eval inside a named sub', '
my $a = "FILE";
my $f = sub { $a };
sub g { my $b = "SUB"; return eval q{join(",", $a, $b)} }
print "closure:", $f->(), "\n";
print "insub:", g(), "\n";
print "eval:", eval q{$a}, "\n";
');

# ---------------------------------------------------------------------------
# #296-B2: a LATER declaration of the same exception name ends the earlier
# one's claim on the uses that follow it.  Two spellings, both live on the
# branch that introduced the rename and both correct before it:
#   - a SIBLING redeclaration in the same scope (perl-tests/split.t's three
#     `my ($a,$b) = split …` statements in one block);
#   - a CONSTRUCT-scoped one (`while (my $a = …)`, `for my $a (…)`) — the
#     head is a sibling of no Block, so the shadow reducer cannot see it.
# The redeclaration's own INITIALIZER still reads the earlier variable: perl
# does not introduce the new name until the statement finishes.
# ---------------------------------------------------------------------------
test_transpile('a later declaration of an exception name owns the uses after it', '
{ my $s = "1,2;3";
  my ($a,$b) = split(/,/, $s); print "1:[$a][$b]\n";
  my ($a,$b) = split(/;/, $s); print "2:[$a][$b]\n";
  my ($a,$b) = ($b,$a);        print "3:[$a][$b]\n"; }
{ my $a = "X"; my $a = "[$a]"; print "4:$a\n"; }
{ my $a = "p"; my $c1 = sub {$a}; my $a = "q"; my $c2 = sub {$a};
  print "5:", $c1->(), $c2->(), "\n"; }
{ my $a = "OUT"; my $n = 0;
  while (my $a = $n++ ? undef : "[$a]") { print "6:$a\n" }
  print "7:$a\n"; }
{ my $a = "L"; for my $a ($a, "z") { print "8:$a\n" } print "9:$a\n"; }
{ my $a = "O"; for (my $a = 0; $a < 2; $a++) { print "10:$a\n" } print "11:$a\n"; }
{ my $a = "o"; { my $a = "i"; print "12:$a\n"; } print "13:$a\n"; }
');


# ---------------------------------------------------------------------------
# #205: a section-let-bound name that is ALSO needed as a package global.  The
# forward-decl pass used to SKIP any name the section let-binds anywhere (a
# `defvar` would have proclaimed it special and turned that `let` into a
# dynamic rebind), so the global never existed: "$fh is unbound" at load.  The
# whole poisoned-`my` rename family existed to dodge that by renaming the
# LEXICAL; since the flip a `p-defcell` symbol macro and a `let` of the same
# name coexist, so the declaration is simply emitted (#291).
#
# The shape needs a HIDDEN use no Symbol-token scan sees: `<$fh>` readline of
# a file-level `open my $fh` (vetoed to the global by the let-hoist), inside a
# sub that ALSO block-shadows the name.  `looper` is the half that must keep
# working: a compound-header decl covering its own uses, no global needed.
# ---------------------------------------------------------------------------
test_transpile('let-bound name that is also the veto global gets its cell', '
my $tmp = "/tmp/pcl-205-probe-$$.txt";
open my $w, ">", $tmp or die "w: $!";
print $w "hello\n";
close $w;
open my $fh, "<", $tmp or die "r: $!";
sub tricky { my $line = <$fh>; { my $fh = "shadow"; } chomp $line; return "got:$line" }
sub looper { my $s = ""; for my $fh (1..2) { $s .= "i$fh" } return $s }
print tricky(), " ", looper(), "\n";
close $fh;
unlink $tmp;
');

# ---------------------------------------------------------------------------
# #291 family 1 (`__shadow__`, s299 / postfixderef.t): a `my` in a nested BARE
# BLOCK whose name is also a package global at file level.  The block lexical
# used to be renamed to NAME__shadow__N so the global could keep its
# declaration; now both keep the name — the `let` shadows the symbol macro,
# and the global's value survives the block untouched.
# ---------------------------------------------------------------------------
test_transpile('block my shadows a same-named package global, all three sigils', '
@a = (1,2,3);
$s = "S-global";
%h = (k => "H-global");
{ my ($s, @a, %h); @a = (4,5); $s = "S-block"; $h{k} = "H-block";
  print "in: @a $s $h{k}\n"; }
print "out: @a $s $h{k}\n";
');

# ---------------------------------------------------------------------------
# #291 family 2 (`__cond__`, defins.t): a `my` in a CONDITION or C-for head
# whose name is also a package global.  Same story as family 1 — the head's
# `my` is a lexical shadow, the global keeps its cell and its value.  The
# `our` spelling is included because `our` is what genuinely creates a global,
# and it was the case the deleted pass treated as most certainly poisoned.
# ---------------------------------------------------------------------------
test_transpile('condition-my and C-for-my shadow same-named package globals', '
our $err = "E-global";
our $i   = "I-global";
my @l = (1,2);
while (my $l = shift @l) { print "w:$l\n" }
if (my $err = "E-inner") { print "if:$err\n" }
for (my $i = 0; $i < 2; $i++) { print "f:$i\n" }
print "out: $err $i\n";
');

# ---------------------------------------------------------------------------
# #291 family 3 (`__emb__`, #265/#272): an expression-embedded `my` inside a
# sub body whose name another sub mentions.  The let-hoist's veto — "that sub
# shares the forward-declared global as its cell" — is true at FILE level and
# false inside a sub body, so the veto is no longer asked there and the decl
# binds a plain lexical.  Rows: (a) named-sub body, (b) ANON-sub body (#272),
# (c) the FILE-level shape the veto exists for, which must still share the one
# cell (Capture-Tiny's Utils.pm, #199).
# ---------------------------------------------------------------------------
test_transpile('embedded my inside a sub body vs the file-level shared cell', '
sub setter { ($x, $y) = ("SX", "SY") }
sub foo3   { ++my $x->{foo}; return $x->{foo} }
setter();
print "named: ", foo3(), foo3(), " x=$x y=$y\n";
my $anon = sub { ++my $x->{foo}; return $x->{foo} };
print "anon: ", $anon->(), $anon->(), " x=$x\n";
my $tmp = "/tmp/pcl-291emb-$$.txt";
open my $fh, ">", $tmp or die "w: $!";
sub w { print $fh "shared\n" }
w();
close $fh;
open my $in, "<", $tmp or die "r: $!";
print "file: ", scalar(<$in>);
close $in;
unlink $tmp;
');

# ---------------------------------------------------------------------------
# #153 FOLD chunk 2 — the intuit_curly boundary after grep/map/sort, and the
# eval/do result-deref (probed vs perl 5.40, s389).  A hash-constructor-shaped
# (or empty) `{…}` followed by `->` after grep/map/sort is an anon-hash EXPR
# term, not a block; for sort the deref'd value is simply a LIST ELEMENT
# (sort has no expr-comparator form).  An eval/do BLOCK followed by `->`
# derefs the block's RESULT.  Before chunk 2, the $deref_skip text-wrap
# consumed the chain into the lambda body: eval double-applied the deref
# (empty where perl prints 41) and sort swallowed the element ("3 1" where
# perl prints "1 1 3").
# ---------------------------------------------------------------------------
test_transpile('eval BLOCK -> deref applies to the RESULT, once', '
my $v = eval {[41]}->[0];
print "v=$v\n";
my $w = eval {[41,43]}->[1];
print "w=$w\n";
my $h = eval {{k=>7}}->{k};
print "h=$h\n";
my $c = eval {[41]}->[0] + do {[1]}->[0];
print "c=$c\n";
');

test_transpile('sort {ctor}->{k}, LIST — the deref is a list element', '
my @r = sort {a=>1}->{a}, (3,1);
print "block: @r\n";
my @p = sort({a=>1}->{a}, (3,1));
print "paren: @p\n";
');

test_transpile('grep/map ctor-deref incl. the empty-hash spelling', '
my @e = grep {}->{a}, (1,2);
print "empty: ", scalar(@e), "\n";
my @g = grep {a=>$_}->{a}, ("chobb", "", "foo");
print "grep: ", scalar(@g), " $g[0]\n";
my @m = map({x=>$_}->{x}, ("x", "y"));
print "map: @m\n";
');

test_transpile('inverse guards: real blocks and comparators unchanged', '
my @g = grep { $_ } (1, 0, 2);
print "grep: @g\n";
my @s = sort { $b <=> $a } (1, 3, 2);
print "sort: @s\n";
my $e = eval { 41 };
print "eval: $e\n";
my @m = map { $_ + 1 } (1, 2);
print "map: @m\n";
');

# ---------------------------------------------------------------------------
# #211: a leading scalar-deref cast binds WITH the ref target BEFORE a `->`
# subscript (probed vs perl 5.40): `$$rr->{k}` == `(${$rr})->{k}` — deref
# $rr FIRST, then the arrow derefs THAT value.  The arrow-as-sugar splice
# treated `$$rr->{k}` as `$$rr{k}` (== `$rr->{k}`), one level short.  Same
# rule Case 2 (`$$r->()`) already implements for calls.
# ---------------------------------------------------------------------------
test_transpile('#211: $$rr->{k} / ${$rr}->[i] keep the outer deref level', '
my $x = {k=>1};
my $rr = \$x;
print "a=", $$rr->{k}, "\n";
my @arr = (10,20);
my $ar = \@arr;
my $rra = \$ar;
print "b=", ${$rra}->[1], "\n";
print "c=", $$rra->[0], "\n";
');

test_transpile('inverse: $$r{k} / ${$r}[i] stay ONE deref level', '
my %h = (k=>5);
my $r = \%h;
print "a=", $$r{k}, "\n";
my @a = (7,8);
my $ra = \@a;
print "b=", ${$ra}[1], "\n";
print "c=", $ra->[0], "\n";
');

# A block-SHAPED `{…}` followed by `->` after grep/map/sort is a perl
# COMPILE-TIME syntax error (near "}->"); PCL must die at transpile, not
# silently deref the list-op result.  This row ASSERTS on the refusal, so it
# reads stderr itself (PCLCore::transpile_raw) instead of going through
# transpile(), whose job is to fail a row on exactly that stream (#355).
{
    my $err = transpile_stderr('my @r = grep { $_ > 1 }->{a}, (1,2,3); print "@r\n";');
    like($err, qr/syntax error near "\}->"/,
         'block-shaped {…}-> after grep dies perl-shaped at transpile');
}

# ---------------------------------------------------------------------------
# #305: a RUN of leading deref casts, not just one.  PPI lexes `$$` as the PID
# magic variable unless an identifier follows directly, so `$$$rr` arrived as
# Magic($$) Symbol($rr) — matched no case, and the "Missing case" die dropped
# the whole statement (these all printed NOTHING).  A pre-pass splits that
# Magic into two Casts; the term machinery then folds the run per perl's rule:
# the OUTERMOST cast picks the access kind, every inner one is a deref, and a
# real `->` makes all of them derefs on the base.  All rows probed vs perl.
# ---------------------------------------------------------------------------
test_transpile('#305: multi-cast deref before -> subscript/call', '
my %h = (k=>9); my $r = \%h; my $rr = \$r; my $rrr = \$rr; my $rrrr = \$rrr;
print "a=", $$rr->{k}, "\n";
print "b=", $$$rrr->{k}, "\n";
print "c=", $$$$rrrr->{k}, "\n";
my @a = (7,8,9); my $ar = \@a; my $arr = \$ar; my $arrr = \$arr;
print "d=", $$$arrr->[1], "\n";
my $c = sub { "c(@_)" }; my $cr = \$c; my $crr = \$cr;
print "e=", $$$crr->(1), "\n";
my %h2 = (k => {j=>"deep"}); my $r2 = \%h2; my $rr2 = \$r2; my $rrr2 = \$rr2;
print "f=", $$$rrr2->{k}{j}, "\n";
');

test_transpile('#305: multi-cast WITHOUT an arrow — outermost cast picks the kind', '
my %h = (a=>1,b=>2,k=>9); my $hr = \%h; my $hrr = \$hr;
my @a = (7,8,9); my $ar = \@a; my $arr = \$ar;
print "a=", $$$hrr{k}, "\n";
print "b=", $$$arr[1], "\n";
print "c=", join(",", @$$arr[0,1]), "\n";
print "d=", join(",", @$$hrr{qw(a b)}), "\n";
print "e=", join(",", %$$hrr{"a"}), "\n";
');

test_transpile('#305 inverse: bare $$ is still the PID, not a deref run', '
print "a=", ($$ > 0 ? "pid" : "bad"), "\n";
my @l = ($$, 2);      print "b=", scalar(@l), "\n";
my %h = ($$ => "v");  print "c=", (exists $h{$$} ? "key" : "bad"), "\n";
print "d=", ("pid=$$" =~ /^pid=\d+$/ ? "interp" : "bad"), "\n";
');

test_transpile('s398: arrow-less hash subscript after a LIST SLICE (PPI labels the {k} a Block) — was a silent PARSE-ERROR drop', '
sub f { return ({k=>"v", j=>{d=>"deep"}}, {k=>"w"}) }
my $x = ({a=>1})[0]{a};                 print "a=$x\n";
print "b=", ({foo => "bar"})[0]{foo}, "\n";
print "c=", (f())[1]{k}, "\n";
print "d=", (f())[0]{j}{d}, "\n";
print "e=", (f())[0]{j}->{d}, "\n";
my @l = ((f())[0]{k}, "z");             print "f=@l\n";
print "g=", ({a=>1})[0]{a} + 1, "\n";
print "h=", ([[1,2],[3,4]])[0][1]{x} // "u", "\n" if 0; print "h=", ([{x=>5}])[0][0]{x}, "\n";
print "i=", ("a", "b", {q=>7})[2]{q}, "\n";
');

# ── PPI operator-vs-term repairs (#354, #351) ────────────────────────────────
# Both shapes used to be DROPPED whole; each row runs the perl oracle too, so
# the inverse cases (real division, a real glob) are guarded by the same rows.
test_transpile('#354: `)*name` is multiplication, and a real glob still is not', '
my ($s, $k) = (0, "ab");
$s += length($k)*length($k);            print "a=$s\n";
my $x = 3;                              print "b=", $x*length($k), "\n";
my @a = (5);                            print "c=", $a[0]*length($k), "\n";
my %h = (x => 4);                       print "d=", $h{x}*length($k), "\n";
print "e=", 2*length($k), "\n";
print "f=", "3"*length($k), "\n";
sub gf { 7 } *bar = \&gf;               print "g=", bar(), "\n";
');

test_transpile('#351: /re/ after a paren-less call is a MATCH; a term keeps division', '
sub myok { print "CALL(@_)\n" }
$_ = "foofoo";
my $qr = qr/foo/;
myok /$qr/, "interp";
myok /foo/, "literal";
myok /foo/;
print /foo/, "\n";
myok /foo/x, "modifier";
myok /foo/ ? 1 : 0;
print "div1=", (time / 60 > 0 ? "ok" : "bad"), "\n";
use constant PIVAL => 6;
print "div2=", PIVAL / 2, "\n";
sub gz () { 10 }
print "div3=", gz / 2, "\n";
my $n = 12;
print "div4=", $n / 4, "\n";
');

# (The `$/`-dependent __DATA__ shape — ppi-upstream-bugs.md §13 — is guarded in
# Pl/t/data-handle-01.t, which runs perl on a real FILE: the helper here uses
# `perl -e`, where a __DATA__ section does not exist at all.)

test_transpile('s398 inverse: the list-slice shapes that already worked keep their reading', '
sub f { return (0,1,2) }
print "a=", ([qw/foo bar/])[0][1], "\n";
print "b=", ({foo=>"bar"})[0]->{foo}, "\n";
print "c=", qw(a b c)[1], "\n";
print "d=", (f())[2] + 1, "\n";
if ((f())[1]) { print "e=cond\n" }
for my $v ((f())[2]) { print "f=$v\n" }
my @s = (f())[1,2];  print "g=@s\n";
print "h=", (sub {"bar"})[0]->(), "\n";
print "i=", (map { {k=>$_} } 1..2)[1]{k}, "\n";
');

# s411 (Phase R, PCL_OPT=none found it): a defelem @_ alias — `$h{k}` passed
# to a sub — must be COPIED by value into `my ($x) = @_` / `my $x = shift`,
# never aliased: %p-flatten-list snapshotted the magic CELL, so a later write
# to $x went through the alias and vivified the caller's key.  The raw-params
# fast path hid it; a closure capture (or PCL_OPT=none) takes the general path.
test_transpile('s411: a defelem @_ alias is copied by value into a boxed my-param (no vivify on write)', '
no warnings;
my %h = (k => 1);
sub a4 { my ($x) = @_; my $f = sub { $x }; $x = 0; }   a4($h{a4}); print "a4:", (exists $h{a4} ? "BAD" : "ok"), "\n";
sub a5 { my $x = shift;  my $f = sub { $x }; $x = 0; }   a5($h{a5}); print "a5:", (exists $h{a5} ? "BAD" : "ok"), "\n";
sub a6 { my ($x, $y) = @_; my $f = sub { $x }; $y = 0 } a6($h{a6}, 1); print "a6:", (exists $h{a6} ? "BAD" : "ok"), "\n";
sub w  { $_[0] = 99 } w($h{w}); print "w:$h{w}\n";
package Cnt; sub TIESCALAR { bless {c=>0} } sub FETCH { my $s = shift; ++$s->{c} } sub STORE { print "STORE $_[1]\n" }
package main;
tie my $t, "Cnt";
my ($p, $q) = ($t, 7); print "p=$p q=$q\n"; $p = 5; print "p=$p t=$t\n";
');

# s412 (Phase B3): a `{ WORD => …` block after eval/do/sub is a BLOCK whose
# statement is a LIST — perl reads (k, 1); the hash-constructor route belongs
# to map/grep only (`map({k => $_}, LIST)`, where perl itself reads the braces
# as an anon hash).  Until s412 the check applied to every kind: `sub { a => 1 }`
# emitted a garbage lambda (run-time crash), `do { b => 2 }` and
# `eval { k => 1 }` yielded a HASH ref.
test_transpile('s412: `{ WORD => …` after eval/do/sub is a block returning a list; map/grep keep the hash-ctor route', '
my $f = sub { a => 1 };      print "sub:", join(",", $f->()), "|", scalar(() = $f->()), "\n";
my $d = do { b => 2 };       print "do:$d\n";
my @d = do { b => 2 };       print "do-list:@d\n";
my @x = eval { k => 1 };     print "eval-list:@x\n";
my $y = eval { k => 2 };     print "eval-scalar:$y\n";
my @m = map { {c => $_} } 1..2;      print "map:", ref($m[0]), $m[1]{c}, "\n";
my @n = map({ k => $_ }, 1..2);      print "map-paren:", ref($n[0]), $n[1]{k}, "\n";
my %h = map { $_ => 1 } qw(p q);     print "map-pairs:", join(",", sort keys %h), "\n";
');

# s412 (Phase C): an eval/do/sub body holding a `local` is lowered
# STRUCTURALLY (the v1 raw_wrap rides inside the lambda; until s412 the whole
# body took v1's text route for that alone) — the dynamic extent must still
# end with the block, and `eval { require X }` (a tail Include, also lifted)
# must yield require's value / undef + $@.
test_transpile('s412: local inside eval/do/sub bodies restores at block exit; eval { require X } tail value', '
our $x = 5; sub f { $x }
my $r = eval { local $x = 1; f() };           print "eval:$r $x\n";
my $d = do { local $x = 2; f() + 1 };         print "do:$d $x\n";
my $s = sub { local $x = 3; f() };            print "sub:", $s->(), " $x\n";
for my $i (7..8) { local $x = $i; print "loop:", f(), "\n" }  print "after:$x\n";
my @l = eval { local $x = 9; map { $_ + $x } 1..2 }; print "list:@l $x\n";
my $ok = eval { require Nope::Missing::Mod }; print defined $ok ? "req:$ok" : "req:undef", ($@ =~ /locate/ ? " err" : " ?"), "\n";
my $p = eval { require POSIX; 1 };            print "posix:$p\n";
our @arr = (1,2); my $c = eval { local @arr = (3); scalar @arr }; print "arr:$c ", scalar(@arr), "\n";
');

# `"\b"` in double-quoted context is BACKSPACE (0x08) — dq strings, qq{},
# heredocs, backticks and s/// replacements alike; tr/// already had it.
# PCL's dq escape decoder had no `\b` arm, so the "unknown \X → X" rule made
# it a plain `b` (silent wrong; found reviewing the two escape decoders for
# their merge, #387 family 44; task #393).  Every path that reaches the
# decoder is exercised: the non-interpolated string, an interpolated one, a
# heredoc, a plain and an interpolated s/// replacement.  Perl-probed.
test_transpile('#393: "\b" is backspace in every double-quoted context (dq, qq, heredoc, s/// replacement); tr keeps it', '
my $x = "Z";
my $s = "a\bc";                 print "dq:", join(",", map { ord } split //, $s), "\n";
my $i = "a\b$x";                print "interp:", join(",", map { ord } split //, $i), "\n";
my $q = qq{p\bq};               print "qq:", join(",", map { ord } split //, $q), "\n";
my $h = <<"E";
h\bh
E
chomp $h;                       print "heredoc:", join(",", map { ord } split //, $h), "\n";
(my $r = "aXc") =~ s/X/\b/;     print "subst:", join(",", map { ord } split //, $r), "\n";
(my $t = "aXc") =~ s/X/\b$x/;   print "isubst:", join(",", map { ord } split //, $t), "\n";
(my $u = "a\x08c") =~ tr/\b/B/; print "tr:$u\n";
print "still-unknown:", "\q\z", " and-f:", ord("\f"), "\n";
');

# The slice-argument flatten rule, applied by EVERY slice reader / KV reader /
# slice delete (runtime %p-flatten-slice-args): a range or an interpolated
# @list contributes its elements; a STRING is one index/key, never its
# characters.  Three siblings disagreed with it (task #394, found reviewing
# the six copies for their extraction, #387 family 21): p-aslice exploded a
# raw string index into characters (@a["12"] read element 0 twice), and the
# two array-slice deletes did not flatten at all (delete @a[1..2] deleted
# element 0).  Perl-probed.
test_transpile('#394: slice arguments flatten alike everywhere — string index is one index; delete @a[RANGE]/@a[@list]/%a[RANGE] flatten', '
my @a = (10,20,30,40,50,60,70,80,90,100,110,120,130);
print "lit:", join(",", @a["1"]), "\n";
my $s = "1"; print "cat:", join(",", @a[$s . "2"]), "\n";
my @b = @a["12", "0"]; print "two:@b\n";
my $i = "12"; print "var:", join(",", @a[$i]), "\n";
my @r = @a[1..3]; print "range:@r\n";
my %h = (ab => 1, cd => 2); print "hslice:", join(",", @h{"ab", "cd"}), "\n";
my @d = delete @a["12"]; print "delstr:@d ", scalar(@a), "\n";
my @x = (10,20,30,40,50,60);
my @dr = delete @x[1..2];   print "delrange:@dr | ", join(",", map { defined $_ ? $_ : "u" } @x), "\n";
my @ix = (4, 5);
my @dl = delete @x[@ix];    print "dellist:@dl | ", scalar(@x), "\n";
my @y = (1,2,3,4,5,6);
my @kv = delete %y[1..2];   print "delkv:@kv | ", scalar(@y), "\n";
');

# ---------------------------------------------------------------------------
# ONE decomposition of an element/slice access for every builtin arm
# (ExprToCL::_elem_container_key, #387 families 2+10).  The two rows below are
# the DIFFERENCES the copies had, each of which was a bug (task #397 and the
# empty-slice arity split) — probed against perl before unifying.
# ---------------------------------------------------------------------------

# tied/pos swapped the container's sigil UNCONDITIONALLY; exists/delete only
# for a bare Symbol/Magic container, because _swap_elem_sigil's regex is
# unanchored and otherwise rewrites the package-qualified INDEX inside a
# nested access's text — `$a[$i]{$k}` with `our $i` emitted `Pkg::%i`, a
# reference to a DIFFERENT variable (ac6fdc1 fixed exists/delete in s-June and
# never reached the twins).  A shape row because both consumers are inert
# today: pos() on an element always reads undef (#396) and `tie $a[0],…` is
# unimplemented (#155) — the wrong variable cannot show itself in output yet.
{
    my $cl = transpile('package Pkg; our @a = ({k=>"x"}); our $i = 1; our $k = "k";'
                       . ' my $p = pos($a[$i]{$k}); my $t = tied($a[$i]{$k});'
                       . ' my $e = exists($a[$i]{$k});');
    # The container also carries #1241's `p-viv-container` marker now: the
    # container of a subscript is DEREFERENCED, and perl vivifies an undef
    # deref target for pos/tied exactly as for a plain read.  The index inside
    # it is what these rows are about, and it is still `Pkg::$i`.
    like($cl, qr/\(p-pos\s+\(p-gethash-box\s+\(p-viv-container\s+\(p-aref\s+\@a\s+Pkg::\$i\)/,
         '#397: pos() keeps a nested package-qualified index as $i (was Pkg::%i)');
    like($cl, qr/\(p-tied\s+\(p-gethash-box\s+\(p-viv-container\s+\(p-aref\s+\@a\s+Pkg::\$i\)/,
         '#397: tied() keeps it too — the same guard exists/delete always had');
    unlike($cl, qr/Pkg::%i/,
           '#397: no arm mis-sigils the index of a nested access');
}

# The empty slice, [perl #29127].  p-delete-hash-slice returned undef for it,
# but its three siblings disagreed: the two array-slice arms demanded a
# subscript child, so `delete @a[()]` fell through to the SCALAR delete and
# crashed on arity ("invalid number of arguments: 1"), and the KV runtimes had
# no empty-slice rule at all (0, not undef).  Perl-probed, all four spellings,
# both contexts — plus the read-only corner: perl allows `delete @ro[()]` and
# dies only on a real index, so the emptiness check comes FIRST.
test_transpile('#387 family 2: empty slice delete — all four spellings, scalar and list, per [perl #29127]', '
my %h = (a=>1); my @a = (1,2,3); my %g = (b=>2); my @c = (4,5,6);
my ($x1,$y1) = (1, scalar delete @h{()});  print "hslice:", (defined $y1 ? "def:$y1" : "undef"), "\n";
my ($x2,$y2) = (1, scalar delete @a[()]);  print "aslice:", (defined $y2 ? "def:$y2" : "undef"), "\n";
my ($x3,$y3) = (1, scalar delete %g{()});  print "kvh:",    (defined $y3 ? "def:$y3" : "undef"), "\n";
my ($x4,$y4) = (1, scalar delete %c[()]);  print "kva:",    (defined $y4 ? "def:$y4" : "undef"), "\n";
print "left:", scalar(keys %h), scalar(@a), scalar(keys %g), scalar(@c), "\n";
my @r1 = delete @h{()}; my @r2 = delete @a[()]; my @r3 = delete %g{()}; my @r4 = delete %c[()];
print "list:", scalar(@r1), scalar(@r2), scalar(@r3), scalar(@r4), "\n";
my @ro = (1,2,3); Internals::SvREADONLY(@ro,1);
print "ro-empty:", (eval { my @x = delete @ro[()]; 1 } ? "ok" : "died"), "\n";
print "ro-real:",  (eval { my @x = delete @ro[0];  1 } ? "ok" : "died"), "\n";
my @b = (10,20,30,40); my @d = delete @b[1..2];
print "still:@d | ", join(",", map { defined $_ ? $_ : "u" } @b), "\n";
');

# `defined FILEHANDLE` resolved its own way — a raw (gethash sym
# *p-filehandles*) — instead of through p-get-stream, THE filehandle
# resolver, and so missed the standard handles: they are registered under the
# :pcl symbols while generated code in a user package passes that package's
# own same-named symbol, the exact `eq` miss p-get-stream's by-name fallback
# exists for.  `defined STDIN` therefore read FALSE (found s414 probing the
# &-mention family, #387).  NB perl's own rule for a bareword is looser still
# (task #398): without strict, `defined NOPE` is `defined "NOPE"` = true, and
# under strict any such bareword is a compile error — PCL answers "is this
# handle open", which agrees with perl for an OPEN handle and not for a
# closed or never-opened one.  This row pins the agreement.
test_transpile('defined FILEHANDLE reaches the standard handles (STDIN/STDOUT/STDERR), an open user handle and a dirhandle', '
print "std:", (defined STDIN ? 1 : 0), (defined STDOUT ? 1 : 0), (defined STDERR ? 1 : 0), "\n";
open(FH, "<", "/etc/hostname") or die "open: $!";
print "user:", (defined FH ? 1 : 0), "\n";
close(FH);
opendir(D, "/tmp") or die "opendir: $!";
print "dir:", (defined D ? 1 : 0), "\n";
closedir(D);
sub named { 1 }
print "sub:", (defined &named ? 1 : 0), " miss:", (defined &nope ? 1 : 0), "\n";
');

# ---------------------------------------------------------------------------
# THE #281 MACROS ARE A RENAME, NOT A CHANGE.  The shape rows above (and in
# clform-01, codegen-01, constants-01, fileio-01, misc-fixes-02, parser2-01/02,
# passes-01, regexp-subst-01, sort-01) pin the new SPELLING; this row pins its
# MEANING, by macroexpansion at the runtime: each context macro must expand to
# exactly the `(let ((*wantarray* …)) …)` it replaced, and p-sort-cmp to the
# lambda/catch/block a sort comparator was always emitted as — with leading
# (declare …) forms kept at the lambda head, where CL requires them and where a
# region's package-qualified $a/$b must be declared special.
{
    my ($lfh, $lisp) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $lfh <<'LISP';
(in-package :pcl)
(princ (if (equal (macroexpand-1 '(p-list-ctx x))
                  '(let ((*wantarray* t)) x)) "T" "F"))
(princ (if (equal (macroexpand-1 '(p-scalar-ctx x))
                  '(let ((*wantarray* nil)) x)) "T" "F"))
(princ (if (equal (macroexpand-1 '(p-void-ctx x))
                  '(let ((*wantarray* :void)) x)) "T" "F"))
(princ (if (equal (macroexpand-1 '(p-caller-ctx x))
                  '(let ((*wantarray* *pcl-caller-wantarray*)) x)) "T" "F"))
(princ (if (equal (macroexpand-1 '(p-list-ctx a b c))
                  '(let ((*wantarray* t)) a b c)) "T" "F"))
(princ (if (equal (macroexpand-1 '(p-sort-cmp ($a $b) (p-<=> $a $b)))
                  '(lambda ($a $b) (catch :p-return (block nil (p-<=> $a $b)))))
           "T" "F"))
(princ (if (equal (macroexpand-1
                    '(p-sort-cmp ($a $b) (declare (special |Foo::$a|)) (body)))
                  '(lambda ($a $b) (declare (special |Foo::$a|))
                     (catch :p-return (block nil (body)))))
           "T" "F"))
(terpri)
LISP
    close $lfh;
    my $out = `sbcl @sbcl_rt --load $lisp 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    is($out, "TTTTTTT\n",
       '#281: every context macro and p-sort-cmp expand to exactly the form they renamed');
}

# ── #872: `1 while /…/` — the #351 repair's THREE swallow shapes ──────────────
# PPI reads the `/` after the `while`/`until` statement modifier as DIVISION
# (ppi-upstream-bugs.md §11a), and _repair_word_match declined all three
# spellings in which the CLOSING delimiter is not a bare `Operator(/)`: it is
# swallowed into a `Regexp::Match` after a `(…)` group (which then eats the
# rest of the FILE), or merged with the modifier into `//`; and a `;` inside a
# `(?{ … ; … })` code block stopped the scan before it got there.  The
# division NEGATIVES are in the same row: a constant, a `()`-prototyped sub
# and a method name after `->` must all keep dividing.
test_transpile('#872: /re/ after the while/until modifier is a MATCH; division survives', '
my $n = 0;
$_ = "aXbXcX";
$n++ while /(X)/g;                      print "a=$n\n";
$_ = "aXbXcX";
my $k = 0;
$k++ until !/(X)/g;                     print "b=$k\n";
$_ = "a/b/c";
my @p;
push @p, $1 while /([a-c])\//g;         print "c=@p\n";
$_ = "zzz";
my $c = 0;
$c++ while /(z)/g;                      print "d=$c\n";
use constant HALF => 8;                 print "e=", HALF / 2, "\n";
sub zero () { 12 }                      print "f=", zero / 3, "\n";
package O; sub new { bless {w=>10,h=>5}, shift } sub w { $_[0]{w} } sub h { $_[0]{h} }
package main;
my $o = O->new;                         print "g=", $o->w / $o->h, "\n";
');

# ── s543i #5231: `/re/` after a bareword FILEHANDLE in the print slot.  After
# `print STDOUT` perl expects a term (the indirect object right after a list
# operator), so `/x/` is a match; PPI calls STDOUT a user's word and lexes
# division, and the repair declined it because _word_is_term's ALL-CAPS guess
# read STDOUT as a constant -- the statement was DROPPED.  The repair now asks
# the lowering's handle question (Pl::Environment::print_slot_handle).
# INVERSE GUARDS: a DECLARED constant in the slot still divides, and so does a
# number after the handle.
test_transpile('#5231: /re/ after print STDOUT / printf STDOUT / an opened handle is a MATCH', '
use constant FOO => 8;
$_ = "xx";
print STDOUT /x/, "\n";
printf STDOUT /(x)(x)/ ? "a=%s\n" : "n\n", "y";
open(OUT, ">&STDOUT") or die; print OUT /x/g ? "b\n" : "n\n"; close OUT;
print FOO / 2, "\n";
print STDOUT 4 / 2, "\n";
');

# The statement no longer DROPS — but a `(?{ … })` code block in the pattern is
# still stripped (docs/not-supported.md "Regex code blocks"), so the match runs
# WITHOUT the block: perl sets $foo, PCL leaves it undef.  This row pins that
# residue so it cannot be mistaken for the repair failing.
#
# #874 LANDED (s459an): the strip now ANNOUNCES, at COMPILE time.  The second
# assertion below is the one that matters and it has NOT been weakened — it
# still says the RUN is silent, because a RUN-TIME announcement was implemented
# in s458, MEASURED, and cost perl-tests/split.t four `fresh_perl_is(…, '')`
# rows, which assert an EMPTY child output.  The third asserts the line is
# said where no row's output captures it: on the TRANSPILE's stderr.
{
    my $prog = <<'PERL';
my ($foo, $bar);
$_ = "abcabc";
1 while /b(?{$foo = $_; $bar = pos})c/g;
print "foo=", (defined $foo ? $foo : "U"), "\n";
PERL
    my $out = run_cl($prog);
    like($out, qr/^foo=U$/m,
         '#872: the statement RUNS (no drop, no die); the code block is stripped');
    unlike($out, qr/^PCL: /m,
           '#874: and the strip says nothing AT RUN TIME — a stderr line here '
         . 'breaks every row that asserts an empty child output');
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $terr = `$pl2cl $pl_file 2>&1 >/dev/null`;
    like($terr, qr/^PCL: regex code block \(\?\{\.\.\.\}\) is STRIPPED at .* line 3 --/m,
         '#874: it says so AT COMPILE TIME instead, naming the line');
}

# ── #874: the CONTROL VERBS are the other half, and get the opposite answer ──
# A verb must NOT be stripped — removing `(*FAIL)` INVERTS the match — so it
# is either translated (the bare `(*FAIL)`/`(*F)` IS `(?!)`, s499k #2386, and
# is therefore no longer announced) or it reaches cl-ppcre, which rejects the
# pattern in its own words, naming a position in a pattern the program never wrote (the code block beside it has
# already been stripped).  The compile-time line is what says whose gap that is.
{
    my $prog = <<'PERL';
my @res; my $count = 0;
$_ = "aaabaaab";
1 while /(a+b?)(*SKIP)(?{$count++; push @res,$1})(*FAIL)/g;
print "count=$count\n";
PERL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $terr = `$pl2cl $pl_file 2>&1 >/dev/null`;
    like($terr, qr/^PCL: regex control verb \(\*SKIP\) is NOT supported at .* line 3 --/m,
         '#874: a control verb is announced at compile time; the translated (*FAIL) is not named (#2386)');
    like($terr, qr/^PCL: regex code block/m,
         '#874: …and the stripped block on the same pattern is announced too');
}

# s543u: the ALPHABETIC ASSERTIONS `(*pla:` .. `(*atomic:` and their long
# spellings are translated by the runtime (+p-alpha-assertions+) to the group
# each is, so the compile-time verb notice must not name them; a real verb
# still announces.  Before s543u every one of them was announced as a verb (the
# 5d511ff8 extraction prints `control verb (*atomic/*nlb/...)`).  And the
# announcer's list is THE SAME as the runtime's (rule 11 across the seam).
{
    my $prog = <<'PERL';
my $s = "aab";
print $s =~ /a(*pla:a)/ ? 1 : 0, $s =~ /(*positive_lookbehind:a)b/ ? 1 : 0, $s =~ /(*atomic:a+)b/ ? 1 : 0, $s =~ /(*nlb:x)b/ ? 1 : 0, "\n";
my $t = eval { "ab" =~ /a(*SKIP)b/ };
PERL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $terr = `$pl2cl $pl_file 2>&1 >/dev/null`;
    unlike($terr, qr/control verb \(\*(?:[^)]*\b)?(?:pla|positive_lookbehind|atomic|nlb)\b/,
           's543u: an alphabetic assertion is not announced as a control verb');
    like($terr, qr/^PCL: regex control verb \(\*SKIP\) is NOT supported at .* line 3 --/m,
         's543u: a real control verb still is');
    open my $rt, '<', "$project_root/cl/pcl-runtime.lisp" or die $!;
    my $src = do { local $/; <$rt> };
    my ($tab) = $src =~ /\(defparameter \+p-alpha-assertions\+\s*'\((.*?)\)\s*"/s;
    my @found = ($tab // '') =~ /"\(\*(\w+):"/g;
    my @lisp = sort { $a cmp $b } @found;
    my $pm = do { local $/; open my $h, '<', "$project_root/Pl/Parser.pm" or die $!; <$h> };
    my ($list) = $pm =~ /our %REGEX_ALPHA_ASSERTION = map \{ \$_ => 1 \} qw\(([^)]*)\)/;
    my @names = split ' ', ($list // '');
    my @perl = sort { $a cmp $b } @names;
    is("@perl", "@lisp", 's543u: the announcer and the runtime name the same alphabetic assertions');
    ok(@lisp == 9, 's543u: nine alphabetic assertion spellings in the runtime table');
}

# ── #851: a capture variable above the pre-declared specials ─────────────────
# $1..$20 are runtime defvars emitted as bare symbols; $21 and up had no
# defvar, so `open $99, "foo"` (t/io/open.t:362) left the whole FILE dead at
# load with "The variable $99 is unbound".  p-high-capture reads @{^CAPTURE},
# the same state the specials hold — so a 25-group pattern really does answer
# $25, and a later 2-group match really does clear it.
test_transpile('#851: $21+ is a capture variable, not an unbound symbol', '
my $s = join("", map { chr(97 + $_ % 26) } 0 .. 24);
my $re = join("", map { "(.)" } 1 .. 25);
"$s" =~ /$re/ or die "no match\n";
print "a=$20 b=$21 c=$25\n";
print "d=", (defined $26 ? $26 : "U"), "\n";
"zy" =~ /(z)(y)/;
print "e=", (defined $21 ? $21 : "U"), " f=$1\n";
print "g=", (defined $99 ? $99 : "U"), "\n";
');

# ── #931: the #351 `WORD /` repair runs TO FIXPOINT, and BEFORE its readers ──
# Two bugs in one family, and the row has to assert the ANSWERS, not the
# absence of a drop — a drop-only assertion passes on the second bug.
#   (a) FIXPOINT.  PPI scans past the closing `/` and is back in term position,
#       so the NEXT `/` opens a Regexp::Match that swallows every statement
#       between them: the second `myok` is not a Word token until the first
#       pass's reparse.  One pass repaired line 1 and dropped the rest.
#   (b) ORDER.  With (a) fixed the statement stopped dropping and came out as
#       `m/a* b?c*/` — `_repair_glob_multiply` (#354) had run FIRST, met the
#       `*b` of the SECOND pattern as a glob (a Regexp ends a term) and
#       rewrote PATTERN TEXT it had no business reading.  The `a*b?c*` row is
#       what pins that: with the space the match fails and `$_[0]` is "".
# The negatives ride along: a real `)*name` multiplication (#354) and a real
# `()`-prototyped division must both survive the reorder.  Shape is
# t/re/pat.t:106, whose ONE drop swallowed three statements.
test_transpile('#931: the WORD-/ repair runs to fixpoint, and before the repairs that read its damage', '
sub myok { print "ok:$_[0]:$_[1]\n" }
$_ = "aaabccc";
 myok /a+b?c+/, "one";
 myok /a*b?c*/, "two";
$_ = "aaaccc";
 myok /a*b?c*/, "three";
 myok /a+b?c+/, "four";
my $k = "ab";
print "mul=", length($k)*length($k), "\n";
sub gz () { 10 }
print "div=", gz / 2, "\n";
print "done\n";
');

# ── #458 (closed by s543f): the four quantifier spellings the repair once
# DECLINED -- `ok /a*/`, `/a+/`, `/a?/` (the swallowed close) and pat.t:106's
# `/a*b?c*/` with a `qq [...]` description -- each a separate statement before
# a following one that must still run.  They equal perl since #872 / #940's
# close scan; the row keeps them so.
test_transpile('#458: the WORD-/ repair takes the quantified patterns /a*/ /a+/ /a?/ /a*b?c*/', '
sub ok { print "ok:", ($_[0] ? 1 : 0), ":$_[1]\n" }
$_ = "aaaccc";
ok /a/,  "d1";
ok /a*/, "d2";
ok /a+/, "d3";
ok /a?/, "d4";
$_ = "aaabccc";
ok /a*b?c*/, qq [x];
print "AFTER\n";
');

# ── #940: the same derail, when the pattern STARTS WITH A QUOTE-LIKE LETTER ──
# `myok /q*/, "four";` — once PPI has read the `/` as division it is in TERM
# position and reads `q*…*` as a Quote::Literal running to the next `*` or to
# EOF, so the closing `/` and the rest of the FILE end up INSIDE one token.
# _match_close_after scanned tokens for a `/`-initial one, found none, and the
# repair declined; the mis-parse then put RAW PERL TEXT into the emitted CL
# (`q*/, "four";` inside a `(p-/ …)`), which only died loudly by the accident
# of a comma.  Every quote-like letter derails: q qq m s y tr (m/s/y/tr make a
# Regexp token instead of a Quote one, which is why the scan covers both).
# THE NEGATIVES ARE THE POINT: `x` is not a quote-like letter and must stay a
# division; a REAL `q*…*` string after a real division must survive; and a
# `()`-prototyped sub's division (the row above) is what _word_is_term keeps
# out of the repair in the first place.
# THE THREE FAILING-MATCH SPELLINGS (`q+`, `qq*`, `tr*`) were #940's measured
# residue and are #962's: the parse is right for all three, but a FAILED
# capture-less m// used to return a false ELEMENT in list context where perl
# returns the empty list, so `myok /q+/, "six"` handed the sub ("", "six") and
# the description slid into $_[1].  They are here rather than in a file of
# their own because the derail and the empty list are the same call site read
# twice: the parse decides WHICH match runs, the list value decides what the
# argument list then holds.
# THE LAST TWO ROWS ARE t/re/pat.t:113-114 VERBATIM IN SHAPE, and they are the
# case the first version of this fix BROKE: the description is a `qq [...]`
# holding a `/`, so a scan of the WHOLE statement (rather than the token
# immediately after the mis-lexed `/`) also repaired the CLOSING delimiter —
# `xyz` is a Word before it — and the pattern came out `m/bcd|xyzmmmm/`, one
# `m` per fixpoint round.  Caught by the 1029-file emission A/B, not by probes.
test_transpile('#940: the WORD-/ derail through a manufactured quote token', '
sub myok { print "ok:$_[0]:$_[1]\n" }
$_ = "zzz";
 myok /q*/, "one";
 myok /m*/, "two";
 myok /s*/, "three";
 myok /y*/, "four";
 myok /z*/, "five";
 myok /q+/, "six";
 myok /qq*/, "seven";
 myok /tr*/, "eight";
my $n = 8;
print "div=", $n / 2, " lit=", q*a/b*, "\n";
my $s = q*plain*;
print "s=$s\n";
$_ = "abcdef";
 myok /bcd|xyz/, qq [$_ = "x"; /bcd|xyz/];
 myok /xyz|bcd/, qq [$_ = "x"; /xyz|bcd/];
print "done\n";
');

# #940 half (ii), and the more important half: whatever the parse does, RAW
# PERL TEXT must never reach the emitted CL.  convert_perl_string_form's
# unknown-shape arm used to `return $str` — the token verbatim — so the
# emitted file held Perl source, and whether that was LOUD depended entirely
# on the bytes (a comma killed SBCL's reader; other content would have READ
# and run as garbage, which is the #138 family one level worse).  It now emits
# `(p-unparsable-quote "…")`: a form that READS and dies where the value would
# have been used, naming the token — p-unrepresentable-char's shape (#419).
# The inputs below are INVALID Perl (an unterminated q*…), so there is no
# oracle to compare against; the claim is exactly "no raw source in the CL".
for my $case (['my $s = q*abc',                  'q*abc'],
              ["sub w () { 8 }\nprint w / 2, q*x", 'q*x']) {
    my ($bad, $raw) = @$case;
    my $cl = transpile($bad);
    like($cl, qr/\(p-unparsable-quote /,
         '#940: an unreadable quote token becomes a named run-time death');
    # The token text may appear INSIDE the death's message string and nowhere
    # else — the anchor is the character before it: a space or `(` means it is
    # sitting in the CL as a bare token, which is the bug.
    unlike($cl, qr/[\s(]\Q$raw\E/,
           '#940: …and its raw Perl text is NOT emitted into the CL');
}

# Task #2051 (s495f): a qr// object is BLESSED into Regexp -- blessed() says
# so, ->isa / ->can / ->DOES and a user method in Regexp:: dispatch on it, and
# `bless qr/x/, "Foo"` STAYS a regexp (matches, is_regexp, reftype REGEXP,
# stringifies as its pattern).  re::is_regexp and re::regexp_pattern are core
# (universal.c); Data::Dumper reads the latter to print qr/ab+c/i.
# INVERSE GUARDS: ref(qr//) and the stringification do not move, a qr still
# interpolates into another pattern, a method call on an UNBLESSED array ref
# and on undef still dies, a plain string is not a regexp.
test_transpile("qr// objects are blessed into Regexp; re::is_regexp / regexp_pattern (#2051)", q{
use Scalar::Util qw(blessed reftype); require overload; use Data::Dumper;
$Data::Dumper::Indent = 1; $Data::Dumper::Sortkeys = 1;
my $r = qr/x/i;
print "1 ", ref($r), " ", (blessed($r) // "undef"), " ", reftype($r), " $r\n";
print "2 ", ($r->isa("Regexp") ? 1 : 0), ($r->can("isa") ? 1 : 0), ($r->DOES("Regexp") ? 1 : 0), (UNIVERSAL::isa($r, "Regexp") ? 1 : 0), "\n";
sub Regexp::shout { "shout:" . $_[0] }
print "3 ", $r->shout, " ", (re::is_regexp($r) ? 1 : 0), (re::is_regexp("x") ? 1 : 0), "\n";
my $f = bless qr/b+/, "Foo";
print "4 ", ref($f), " ", blessed($f), " ", reftype($f), " ", ("abbc" =~ $f ? "yes" : "no"), " ", (re::is_regexp($f) ? 1 : 0), " $f\n";
print "5 ", ("xab" =~ /a${r}?/ ? "m" : "n"), ("AX" =~ /A$r/ ? "m" : "n"), " ", (overload::StrVal($r) =~ /^Regexp=REGEXP\(0x[0-9a-f]+\)$/ ? "strval" : "bad"), "\n";
my @l = re::regexp_pattern(qr/a:b/xi); print "6 [$l[0]] [$l[1]] [", scalar(re::regexp_pattern($r)), "] ", scalar(my @n = re::regexp_pattern("x")), "\n";
print "7 ", (eval { [1]->isa("X"); 1 } ? "lived" : "died"), " ", (eval { my $u; $u->foo; 1 } ? "lived" : "died"), " ", (blessed([]) // "undef"), "\n";
print Dumper(qr/ab+c/i, bless(qr/y/, "Foo"));
});

# s500a (#2084(3)): Scalar::Util::isweak reads the WEAK mark weaken set on the
# VARIABLE -- a copy is strong, an array/hash ELEMENT can be weakened, a store
# into the variable (even of the same referent) drops the mark, unweaken
# clears it.  (No refcount: the referent's lifetime does not change.)
# INVERSE: the strong original and a pre-weaken copy stay strong.
test_transpile("isweak: the weak mark on the variable, copies strong, a store clears it (s500a)", q{
use Scalar::Util qw(weaken isweak unweaken);
my $r = { a => 1 }; my $w = $r; my $s = $r; weaken($w);
print "1 ", (isweak($w) ? 1 : 0), (isweak($s) ? 1 : 0), (isweak($r) ? 1 : 0), "\n";
my $c = $w; print "2 ", (isweak($c) ? 1 : 0), " ", $w->{a}, "\n";
my @a = ($r); weaken($a[0]); my %h = (k => $r); weaken($h{k});
print "3 ", (isweak($a[0]) ? 1 : 0), (isweak($h{k}) ? 1 : 0), "\n";
$w = $r; print "4 ", (isweak($w) ? 1 : 0), "\n";
weaken($s); unweaken($s); print "5 ", (isweak($s) ? 1 : 0), "\n";
});

# s500a (#1571): Scalar::Util::openhandle is its argument when that is an
# OPEN handle (glob, glob ref, lexical, in-memory, *FH{IO}) and undef
# otherwise -- a never-opened glob, a CLOSED handle, a dirhandle, undef, a
# plain string (perl never resolves a NAME here) or a non-glob ref.
test_transpile("openhandle: open handles only, never a name (s500a, #1571)", q{
use Scalar::Util qw(openhandle); no warnings 'once';
sub oh { openhandle($_[0]) ? 1 : 0 }
my $f = "/tmp/pcl-tt10-oh-$$"; open(my $wr, ">", $f) or die; print $wr "x\n"; close $wr;
print "a ", oh(\*STDOUT), oh(\*NOPE), oh(*STDERR), oh("STDIN"), oh(\*STDIN), oh(*STDOUT{IO}), "\n";
open(my $fh, "<", $f) or die; print "b ", oh($fh); close $fh; print oh($fh), oh(undef), oh("x"), oh(\"x"), oh([]), "\n";
open(FH, "<", $f) or die; print "c ", oh(\*FH), oh(*FH), oh("FH"); close FH; print oh(\*FH), oh(*FH), "\n";
opendir(my $dh, ".") or die; print "d ", oh($dh), "\n";
open(my $mem, "<", \"abc") or die; print "e ", oh($mem); close $mem; print oh($mem), "\n";
print "f ", ref(openhandle(\*STDOUT)), " ", (defined(openhandle(\*NOPE)) ? "def" : "undef"), "\n";
unlink $f;
});

# s502e (#2537): a LIST-valued `use constant` is perl's `sub () { @list }`
# (constant.pm): the whole list in list context, its COUNT in scalar context.
# INVERSE: a one-value constant, a parenthesised single expression `(1 + 2)`,
# a one-word qw and the empty `()` keep the scalar shape; `L + 1` is a term.
test_transpile("use constant: a list value is the list, scalar is its count (s502e, #2537)", q{
use constant LIST => (1, 2); use constant NAMES => qw(a b c);
use constant Q => qw(a b); use constant X => (1 + 2); use constant E => ();
use constant ONE => 7; use constant Q1 => qw(z); my @a = (5, 6);
use constant MIX => (0, "x");
my @f = LIST; print "f @f | ", scalar(@f), "\n";
my @n = NAMES; print "n @n | ", scalar(@n), "\n";
print "direct ", join(",", LIST), " ", join(",", NAMES), "\n";
my @m = (LIST, 3); print "m @m\n";
for my $x (NAMES) { print "it $x\n" }
print "cnt ", scalar(() = NAMES), "\n";
print "idx ", (NAMES)[1], "\n";
print "sq ", scalar(Q), " sl ", scalar(LIST), "\n";
my $s = Q; print "s $s\n";
print "x ", X, " ", scalar(X), " ", X + 1, "\n";
my @e = E; print "e ", scalar(@e), " [", (defined(scalar(E)) ? "def" : "undef"), "]\n";
print "one ", ONE, " ", ONE + 1, " q1 ", Q1, " ", scalar(Q1), "\n";
my @mx = MIX; print "mix @mx ", scalar(MIX), "\n";
print "term ", NAMES + 1, "\n";
print "proto [", prototype(\&LIST), "]\n";
my @h = (LIST) x 2; print "rep @h\n";
my %hh = (LIST); print "hash ", join(",", %hh), "\n";
print "ref ", scalar(@{[ NAMES ]}), "\n";
});

# s502e (#2537): the same through a package-qualified name, a nested paren list,
# a list with a call in it, BEGIN, map, a negative slice and an aref.
test_transpile("use constant: list constants across packages, BEGIN and nested lists (s502e, #2537)", q{
package Foo;
sub two { (8, 9) }
use constant L2 => (1, (2, 3));
use constant LF => (1, two());
use constant SEP => ("$0" ne "" ? "a" : "b", "c");
package main;
BEGIN { my @b = Foo::L2; print "begin @b\n" }
my @x = Foo::L2; print "l2 @x ", scalar(Foo::L2), "\n";
my @y = Foo::LF; print "lf @y ", scalar(Foo::LF), "\n";
my @z = Foo::SEP; print "sep @z\n";
my @l = map { $_ * 2 } Foo::L2; print "map @l\n";
print "last ", (Foo::L2)[-1], "\n";
my $r = [Foo::L2]; print "aref @$r\n";
print "str " . Foo::L2 . "\n";
if (Foo::L2) { print "true\n" }
});


# s502e (#2538): Scalar::Util::set_prototype(\&code, $proto) -- CODE REF first,
# the reverse of Sub::Util -- registers the prototype prototype() reads, returns
# the code ref, and an undef $proto clears it.  It was an empty stub.
test_transpile("Scalar::Util::set_prototype sets, clears and returns the code ref (s502e, #2538)", q{
use Scalar::Util qw(set_prototype);
sub sp { scalar(@_) }
my $r = set_prototype(\&sp, '$$');
print "set ", defined(prototype(\&sp)) ? "'" . prototype(\&sp) . "'" : "undef", " ", ($r == \&sp ? "same" : "diff"), "\n";
my $r2 = set_prototype(\&sp, undef);
print "clr ", defined(prototype(\&sp)) ? "'" . prototype(\&sp) . "'" : "undef", " ", ($r2 == \&sp ? "same" : "diff"), "\n";
my $r3 = set_prototype(\&sp, '');
print "empty [", prototype(\&sp), "]\n";
print "chain ", prototype(set_prototype(sub { 2 }, ';$')), "\n";
print "chain2 ", prototype(&set_prototype(sub { 2 }, '\@')), "\n";
});

# s502e review (Fable s507, e2-proto row 09): both set_prototypes DIE for a
# non-reference and for a reference that is not CODE, as the XS does; the
# message text up to " at" is perl's.  A code ref still passes.
test_transpile("set_prototype dies for a non-reference / non-CODE ref (s502e, #2538)", q{
use Scalar::Util (); use Sub::Util ();
for my $bad ('notref', [1], \my $x, undef, sub { 1 }) {
  my $ok = eval { &Scalar::Util::set_prototype($bad, '$'); 1 };
  (my $e = $@) =~ s/ at .*//s; chomp $e; print "SU ", ($ok ? "ok" : "died: $e"), "\n";
  $ok = eval { Sub::Util::set_prototype('$', $bad); 1 };
  ($e = $@) =~ s/ at .*//s; chomp $e; print "SubU ", ($ok ? "ok" : "died: $e"), "\n";
}
});


# s502e (#2056): bless on a LEXICAL filehandle marks the handle itself (perl:
# the glob $fh refers to), so every COPY -- `my $c = $fh`, `return $fh`, a
# list return -- is the same object; reftype stays GLOB.  INVERSE: an
# unblessed copy stays GLOB / unblessed and dispatches to the handle class.
test_transpile("bless on a lexical handle survives copies and returns (s502e, #2056)", q{
open(my $fh, "<", "/etc/hostname") or die;
bless $fh, "Clex";
my $c = $fh; print "copy ", ref($c), "\n";
sub mk { open(my $g, "<", "/etc/hostname") or die; bless $g, "Cret"; return $g }
my $r = mk(); print "ret ", ref($r), "\n";
sub mk2 { open(my $g, "<", "/etc/hostname") or die; bless $g, "Cret2"; $g }
my $r2 = mk2(); print "ret2 ", ref($r2), "\n";
my @l = ($fh); print "list ", ref($l[0]), "\n";
my %h = (k => $fh); print "hash ", ref($h{k}), "\n";
sub mk3 { open(my $g, "<", "/etc/hostname") or die; bless $g, "Cret3"; return ($g, 1) }
my ($r3) = mk3(); print "ret3 ", ref($r3), "\n";
print "isa ", ($fh->isa("Clex") ? 1 : 0), "\n";
});

# s502e (#2056): the glob-as-object idiom (`${*$fh}{KEY}`, `@{*$fh}`,
# `${*$fh}`) on a lexical handle -- the per-handle state core File::Temp,
# IO::Socket and Archive::Tar keep -- plus bless/reftype/blessed through copies.
test_transpile("glob-as-object slots on a lexical handle (s502e, #2056)", q{
use Scalar::Util qw(blessed reftype);
my $f = "/tmp/pcl-s502e-glob1-$$";
open(my $fh, ">", $f) or die;
print "1 ", ref(\*$fh), "\n";
${*$fh}{k} = 1; ${*$fh}{k2} = 2;
print "2 ", ${*$fh}{k}, " ", join(",", sort keys %{*$fh}), "\n";
push @{*$fh}, 7; print "3 ", scalar(@{*$fh}), "\n";
${*$fh} = "sv"; print "4 ", ${*$fh}, "\n";
print "5 ", (fileno(*$fh) == fileno($fh) ? "fd" : "nofd"), "\n";
print {*$fh} "x";
bless $fh, "Clex"; print "6 ", ref($fh), " ", ${*$fh}{k} + ${*$fh}{k2}, "\n";
my $c = $fh; print "7 ", ref($c), " ", blessed($c), " ", reftype($c), "\n";
print $c "y"; close $c; print "8 ", -s $f, "\n";
bless $c, "Other"; print "9 ", ref($fh), "\n";
open(my $u, "<", $f) or die; my $u2 = $u;
print "10 [", ref($u2), "] [", (defined blessed($u2) ? "b" : "undef"), "]\n";
my $line = $u2->getline; print "11 $line\n";
{ package Clex; sub hello { "hello " . ref($_[0]) } }
open(my $h, "<", $f) or die; bless $h, "Clex"; my @l = ($h); my $h2 = $l[0];
print "12 ", $h2->hello, " ", ($h2->isa("Clex") ? 1 : 0), "\n";
my $s = { fh => $h }; print "13 ", ref($s->{fh}), "\n";
unlink $f;
});

# s507b (#2688): a REFERENCE to a glob dereferences with `$` to the GLOB
# itself (`$$gr` is *main::foo, fileno($$sr) works, `*{$$gr} = ...` assigns
# the glob); only a glob VALUE (`${*foo}`, `${*$gr}`, `my $g = *foo; $$g`)
# reads the glob's SCALAR slot.  INVERSE: main 08de9e4f answers rows 01 / 04
# / 05 / 06 / 10 with the scalar slot.
test_transpile("\$\$globref is the glob, \${*glob} its scalar slot (s507b, #2688)", q{
our $foo = "sv"; our @foo = (1, 2);
my $gr = \*foo;
print "01 [$$gr] ", length($$gr), "\n";
print "02 [${*foo}] [${*{$gr}}] [${*$gr}]\n";
my $g = *foo; print "03 [$g] [", ref(\$g), "] [", ref($gr), "] [$$g]\n";
print "04 [${$gr}] [@{*$gr}] [@{*foo}]\n";
my $copy = $$gr; print "05 [$copy] ", (ref(\$copy)), "\n";
*{$$gr} = \"new"; print "06 [$foo]\n";
my $tf = "/tmp/pcl-s507b-globref-$$"; open(my $fh, '>', $tf) or die; ${*$fh} = "p"; ${*$fh}{k} = "v"; print "07 [${*$fh}] [${*$fh}{k}]\n";
my $sr = \*STDOUT; print {$$sr} "08 via \$\$sr\n"; print {*$sr} "09 via *\$sr\n";
print "10 ", (defined(fileno($$sr)) ? "fileno" : "nofileno"), " ", ($$sr eq "*main::STDOUT" ? "name" : "other:" . $$sr), "\n";
close $fh; unlink $tf;
});

# s502e (#2056): File::Temp->new is an object of class File::Temp whose
# filename, stringification and print/flush/close work.
test_transpile("File::Temp->new: the OO constructor (s502e, #2056)", q{
use strict; use warnings; use File::Temp qw(tempdir);
my $dir = tempdir(CLEANUP => 1);
my $tmp = File::Temp->new(DIR => $dir, SUFFIX => ".dat");
print "1 ", ref($tmp), " ", ($tmp->isa("IO::Handle") ? "ioh" : "noioh"), "\n";
print $tmp "data"; $tmp->flush;
print "2 ", -s "$tmp", " ", -s $tmp->filename, " ", ($tmp->filename =~ /\.dat$/ ? "suffix" : "nosuffix"), "\n";
my $copy = $tmp; print "3 ", ref($copy), " ", ("$copy" eq $tmp->filename ? "str" : "nostr"), "\n";
close $tmp; print "4 ", (-e $tmp->filename ? "exists" : "gone"), "\n";
});


# s502e (#2559): 4-arg select hands the kernel real fd_sets -- a ready pipe or
# socketpair is reported, every defined mask is written back (cleared bits
# too), list context gives (NFOUND, TIMELEFT).  INVERSE: an empty pipe at
# timeout 0 and a drained one at a short timeout report 0.
test_transpile("4-arg select reports ready descriptors and writes the masks back (s502e, #2559)", q{
alarm 30;  # a regression here BLOCKS (the base hung): fail instead of hanging the gate
use strict; use warnings; use Socket;
$| = 1;
pipe(my $r, my $w) or die;
my $rin = ''; vec($rin, fileno($r), 1) = 1;
my $n = select(my $rout = $rin, undef, undef, 0); print "p-empty t0: $n ", vec($rout, fileno($r), 1), " ", length($rout), "\n";
syswrite($w, "x\n");
$n = select($rout = $rin, undef, undef, 1); print "p-ready t1: $n ", vec($rout, fileno($r), 1), " ", length($rout), "\n";
$n = select($rout = $rin, undef, undef, undef); print "p-ready undef: $n\n";
$n = select($rout = $rin, undef, undef, 0); print "p-ready t0: $n\n";
my $win = ''; vec($win, fileno($w), 1) = 1;
$n = select(undef, my $wout = $win, undef, 0); print "p-write: $n ", ($wout eq $win ? "same" : "diff"), "\n";
my $both = $rin | $win;
$n = select(my $ro = $rin, my $wo = $win, undef, 0); print "p-both: $n ", (vec($ro, fileno($r), 1)), (vec($wo, fileno($w), 1)), "\n";
my ($nf, $left) = select(undef, undef, undef, 0.1); print "sleep: $nf ", (defined $left ? "def" : "undef"), "\n";
sysread($r, my $buf, 10); print "drained [$buf]\n";
$n = select($rout = $rin, undef, undef, 0.2); print "p-timeout: $n ", (vec($rout, fileno($r), 1) ? "bit" : "nobit"), "\n";
socketpair(my $a, my $b, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die "sp: $!";
my $ain = ''; vec($ain, fileno($a), 1) = 1;
$n = select(my $ao = $ain, undef, undef, 0); print "s-empty: $n\n";
syswrite($b, "ping\n");
$n = select($ao = $ain, undef, undef, 1); print "s-ready: $n ", vec($ao, fileno($a), 1), "\n";
sysread($a, $buf, 100); print "s-read [$buf]\n";
close $w; $n = select($rout = $rin, undef, undef, 1); print "p-eof: $n\n";
my ($c1, $tl) = select(undef, undef, undef, 0.25); printf "tl: %d %s\n", $c1, ($tl >= 0 && $tl < 0.3 ? "range" : "out:$tl");
my ($c2, $tl2) = select(my $rr = $rin, undef, undef, undef); print "tl-undef: $c2 ", (defined $tl2 ? "def:$tl2" : "undef"), "\n";
my $bad = ''; vec($bad, 200, 1) = 1; $n = select($bad, undef, undef, 0); print "badfd: $n ", ($n < 0 ? ($!+0 ? "errno" : "noerr") : ""), "\n";
});

# s502e (#2559): sysread is ONE read(2) -- what is available (a partial count
# on a pipe or socket), 0 at EOF, undef + $! on a closed handle, OFFSET
# placement and NUL padding; a regular file fills LEN.
test_transpile("sysread returns what is available, not LEN (s502e, #2559)", q{
alarm 30;  # a regression here BLOCKS (the base hung): fail instead of hanging the gate
use strict; use warnings; use Socket;
pipe(my $r, my $w) or die;
syswrite($w, "ping\n");
my $n = sysread($r, my $buf, 100); print "partial: $n [$buf]\n";
syswrite($w, "abcdef");
$n = sysread($r, $buf, 3); print "short: $n [$buf]\n";
$n = sysread($r, $buf, 10, 2); print "offset: $n [$buf]\n";
syswrite($w, "zz");
$buf = "0123456789"; $n = sysread($r, $buf, 10, -3); print "negoff: $n [$buf]\n";
syswrite($w, "q");
$buf = "ab"; $n = sysread($r, $buf, 5, 5); print "pad: $n [", join(",", map { ord } split //, $buf), "]\n";
close $w; $n = sysread($r, $buf, 10); print "eof: $n [$buf]\n";
$n = sysread($r, $buf, 10); print "eof2: $n\n";
close $r;
{ no warnings; $n = sysread($r, $buf, 10); print "closed: ", (defined $n ? $n : "undef"), " ", ($! + 0 ? "errno" : "noerr"), "\n"; }
socketpair(my $a, my $b, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die "sp: $!";
syswrite($b, "hello");
$n = sysread($a, $buf, 1024); print "sock: $n [$buf]\n";
syswrite($b, "x" x 10);
$n = sysread($a, $buf, 4); print "sock-short: $n [$buf]\n";
$n = sysread($a, $buf, 100); print "sock-rest: $n [$buf]\n";
my $f = "/tmp/pcl-s502e-sr-$$"; open(my $o, ">", $f) or die; print $o "x" x 5000; close $o;
open(my $in, "<", $f) or die; $n = sysread($in, $buf, 4096); print "file: $n ", length($buf), "\n";
$n = sysread($in, $buf, 4096); print "file2: $n\n"; $n = sysread($in, $buf, 4096); print "file3: $n\n";
close $in; unlink $f;
});


# s502e (#2084 item 1): core Memoize installs `Scalar::Util::set_prototype(sub
# {...}, prototype $orig)` -- the wrapper is set_prototype's RETURN value, so
# the #2538 stub (returning nothing) installed nothing and memoize() had no
# effect.  INVERSE: a code ref taken BEFORE memoize still calls the original.
test_transpile("Memoize: memoize installs the caching wrapper (s502e, #2084(1) via #2538)", q{
use strict; use warnings; use Memoize;
my $calls = 0; sub slow { $calls++; $_[0] * 2 }
my $before = \&slow;
memoize("slow");
print "same-ref ", (\&slow == $before ? 1 : 0), "\n";
slow(2) for 1..5; slow(3);
print "calls $calls\n";
$before->(2); print "orig-ref $calls\n";
});

# s502e (#2084 item 1): the breaking cases -- a qualified name, another
# package, list context, the prototype carried over, unmemoize, flush_cache,
# an anonymous sub and a NORMALIZER.
test_transpile("Memoize: qualified names, packages, unmemoize, flush, normalizer (s502e, #2084(1))", q{
use strict; use warnings; use Memoize qw(memoize unmemoize flush_cache);
my $n = 0;
{ package Pkg; sub f { $n++; $_[0] + 1 } sub g { $n++; ($_[0], $_[0]) } }
memoize('Pkg::f'); Pkg::f(1) for 1..3; print "qual $n\n";
package Other; sub h { $n++; $_[0] * 3 } main::memoize('h'); h(2) for 1..3; print "other $n\n";
package main;
my @l = Pkg::g(5); memoize('Pkg::g'); @l = Pkg::g(5) for 1..3; my $s = Pkg::g(5); print "list $n @l s=$s\n";
my $c = 0; sub p ($) { $c++; $_[0] } memoize('p'); print "proto ", (defined prototype(\&p) ? prototype(\&p) : "undef"), "\n";
unmemoize('Pkg::f'); Pkg::f(1) for 1..2; print "unmemo $n\n";
my $k = 0; sub fl { $k++; 1 } memoize('fl'); fl(); fl(); flush_cache('fl'); fl(); print "flush $k\n";
my $cr = memoize(sub { $k += 10; $_[0] }); $cr->(1); $cr->(1); print "anon $k\n";
my $nm = 0; sub norm { $nm++; join "", @_ } memoize('norm', NORMALIZER => sub { lc $_[0] }); norm("A"); norm("a"); print "normalizer $nm\n";
});


# s502e (#2559): 4-arg select FETCHes a tied timeout exactly once (perl
# RT#120102) and dies on a wide character in a mask.
test_transpile("4-arg select: a tied timeout is fetched once; a wide mask dies (s502e, #2559)", q{
{ package TT; my $count = 0; sub TIESCALAR { bless [] } sub FETCH { $count++; 0.05 } sub n { $count } }
tie my $sleep, "TT"; select(undef, undef, undef, $sleep); print "fetch ", TT::n(), "\n";
my $w = chr(300); eval { select($w, undef, undef, 0) }; print "wide ", ($@ =~ /^Wide character/ ? "died" : "lived:$@"), "\n";
});

# s507b (#2680): an EMPTY-valued body -- `sub f { }`, a last statement `()`,
# `do { }`, `eval { }`, an empty taken if/unless branch, `use constant E =>
# ()` -- is the EMPTY LIST in list context (zero elements) and undef in scalar
# context, like a bare `return;`.  INVERSE: main 08de9e4f made each one ONE
# undef element.  The rows that must NOT move: a false bare-if / a loop as the
# last statement (perl returns the condition's value), `{ }` (an anon hash).
test_transpile("an empty-valued sub / block contributes no element to a list (s507b, #2680)", q{
sub e3 { } sub e0 { () } sub e00 { (()) } sub cnt { scalar(@_) } sub one { 1 }
my @b = (e3()); my @c = (e3(), 1); my @d; push @d, e3(), e0();
print "1 ", scalar(@b), scalar(@c), scalar(@d), cnt(e3()), cnt(e3(), 1), cnt(e00()), "\n";
my $n = 0; $n++ for e3(); print "2 $n [", join(",", e3(), 1), "] ", scalar(my @e = (one(), e3(), one())), "\n";
my $o = bless {}, 'K'; sub K::hook { } sub K::lst { () } my @m = ($o->hook, $o->lst, 1); push @d, $o->hook; print "3 ", scalar(@m), scalar(@d), "\n";
my $cr = \&e3; my @r = ($cr->(), 1); my @r2 = (&e3, 1); my @r3 = (sub { }->(), 1); print "4 ", scalar(@r), scalar(@r2), scalar(@r3), "\n";
my @r8 = (do { }, 1); my @r9 = (do { () }, 1); my @ev = (eval { }, 1); my $ds = do { }; print "5 ", scalar(@r8), scalar(@r9), scalar(@ev), (defined $ds ? "d" : "u"), "\n";
my $s = e3(); my $s0 = e0(); print "6 ", (defined $s ? "d" : "u"), (defined $s0 ? "d" : "u"), (e3() ? "t" : "f"), scalar(() = e3()), "\n";
sub e5 { my $x = shift; (); } sub e6 { if ($_[0]) { () } else { (1, 2) } } sub ie { if ($_[0]) { } } sub ul { unless ($_[0]) { } }
print "7 ", scalar(my @a5 = (e5(1), 9)), scalar(my @a6 = (e6(1), 9)), scalar(my @a7 = (e6(0), 9)), scalar(my @a8 = (ie(1), 9)), scalar(my @a9 = (ie(0), 9)), scalar(my @aa = (ul(0), 9)), "\n";
sub e10 { my $x = 1; if ($x > 5) { return 7 } } sub e11 { for my $i (1 .. 2) { } } sub nest { { } } sub b0 { { (); } } sub md { 1 if $_[0] }
print "8 ", scalar(my @b1 = (e10(), 1)), scalar(my @b2 = (e11(), 1)), scalar(my @b3 = (nest(), 1)), scalar(my @b4 = (b0(), 1)), scalar(my @b5 = (md(0), 9)), "\n";
my @mp = map { e3() } 1 .. 3; my @mp2 = map { e3(), $_ } 1 .. 3; my @gp = grep { e3() } 1 .. 3; my @so = sort { $a <=> $b } (3, e3(), 1);
print "9 ", scalar(@mp), scalar(@mp2), scalar(@gp), scalar(@so), "\n";
{ package D; sub new { bless {}, shift } sub DESTROY { } sub import { } sub BUILD { } }
{ my $dd = D->new; } D->import; my @bd = (D->new->BUILD, 1); print "10 ", scalar(@bd), "\n";
use constant E => (); my @ce = (E, 1); print "11 ", scalar(@ce), " [", join(",", E, 2), "]\n";
});

# s545c (#5884): `()` as an ARM of a valued tail -- `sub f { C ? X : () }`,
# a nested `?:`, `do`/`eval` blocks, a comma kid, `&&`/`or`/`//` -- is the
# empty list in list context too (the same answer as #2680's bare `()`), so a
# call inside a list literal, `push` or an argument list adds no element.
# Scalar / boolean / void readers still see undef.  INVERSE: main bd11b41e
# gave one undef element in each list row.
test_transpile("a `?:` arm `()` in a sub's tail is the empty list in a list (s545c, #5884)", q{
my @A = (7, 8); sub c { scalar(@_) }
sub t1 { $_[0] ? "y" : () } sub t2 { $_[0] ? (1, 2) : () } sub t3 { $_[0] ? @A : () }
sub t4 { $_[0] ? () : $_[1] ? "n" : () } sub t5 { do { $_[0] ? "y" : () } } sub t9 { (1, $_[0] ? "y" : ()) }
sub t10 { $_[0] ? "y" : (), "w" } sub t12 { wantarray ? () : "s" } sub t6 { $_[0] or () } sub t7 { $_[0] // () }
my $an = sub { $_[0] ? "y" : () }; sub M::m { $_[1] ? "y" : () } sub w1 { &t1 } sub w2 { goto &t1 }
my @r; my $c = 0;
print "1 ", scalar(@r = (t1(0), "z")), scalar(@r = (t2(0), "z")), scalar(@r = (t3(1), "z")), scalar(@r = (t4(1), t4(0, 0), t4(0, 1), "z")), "\n";
print "2 ", scalar(@r = (t5(0), "z")), scalar(@r = ($an->(0), "z")), scalar(@r = (M->m(0), "z")), scalar(@r = (w1(0), "z")), scalar(@r = (w2(0), "z")), "\n";
my @p; push @p, t1(0), t9(0), t9(1); print "3 ", scalar(@p), " @p | ", c(t1(0)), c(t1(0), t1(1)), c(t2(0), 5), "\n";
print "4 ", scalar(@r = (t10(0))), scalar(@r = (t12(), "z")), scalar(@r = (t6(0), "z")), scalar(@r = (t7(undef), "z")), " @{[ t1(0) ]}|@{[ t2(1) ]}\n";
print "5 ", scalar(@r = (do { $c ? "y" : () }, "z")), scalar(@r = (eval { $c ? "y" : () }, "z")), scalar(@r = (eval '$c ? "y" : ()', "z")), "\n";
my $x = t1(0); my $y = t2(1); my $s10 = t10(0);
print "6 ", (defined $x ? "def" : "undef"), " $y $s10 ", scalar(t12()), (t1(0) ? " t" : " f"), " ", join(",", grep { $_ > 1 ? 1 : () } 0 .. 3), "\n";
t1(0); my $n = () = (t1(0), t1(0)); my @m = map { $_ ? $_ : () } 0, 1, 0, 2; print "7 $n ", scalar(@m), "\n";
});

# s507b (#752): a SIGNATURE sub with an empty body returns the empty list --
# its parameter binding is not the body's value (named, with a default, a
# slurpy, and anonymous).  INVERSE: main 08de9e4f returned one element.
test_transpile("an empty-bodied signature sub returns the empty list (s507b, #752)", q{
use feature 'signatures'; no warnings;
sub sg ($x) { } sub sgd ($x, $y = 2) { } sub sgs ($x, @r) { } sub sgb ($x) { $x }
my $sa = sub ($x) { }; my $sb = sub ($x, $y = 3) { };
my @a = (sg(7), 9); my @b = (sgd(7), 9); my @c = (sgs(1, 2, 3), 9); my @d = (sgb(7), 9);
my @e = ($sa->(1), 9); my @f = ($sb->(1), 9); my $s = sg(7);
print scalar(@a), scalar(@b), scalar(@c), scalar(@d), scalar(@e), scalar(@f), " ", (defined $s ? "d" : "u"), "\n";
});

# s507b (#2661): split's STRING pattern is a regex (perl compiles any EXPR but
# ' ' as a pattern): '\.', '|', '^' (/^/m), '\s+', '\t', quantifiers, classes,
# captures, LIMIT, a variable holding each, a bad pattern dies trappably.
# Unchanged: a plain ',' / ' ' (awk mode) / '' / qr in a variable.  INVERSE:
# main 08de9e4f split on the literal text.
test_transpile("split with a string pattern compiles it as a regex (s507b, #2661)", q{
no warnings;
sub show { my $t = shift; print "$t ", scalar(@_), " [", join("|", map { defined $_ ? $_ : "u" } @_), "]\n" }
show("comma", split(',', "a,b,,c,,")); show("comma-lim", split(',', "a,b,,c,,", -1));
show("space", split(' ', "  a b\t c  ")); show("qspace", split(q{ }, "  a b\t c  "));
show("dot", split('.', "a.b.c")); show("bsdot", split('\.', "a.b.c")); show("pipe", split('|', "abc"));
show("caret", split('^', "a\nb\nc")); show("bss", split('\s+', " a  b c")); show("bst", split('\t', "a\tb\tc"));
show("empty", split('', "abc")); show("quant", split('x+', "axxbxc")); show("class", split('[,;]', "a,b;c"));
show("brace", split('x{2}', "axxbxc")); show("dollar", split('$', "a\$b")); show("lim", split('[.]', "a.b.c.d", 2));
show("caps", split('(,)', "a,b,c")); show("caps-lim", split('(,)', "a,b,c", 2)); show("trail", split('\.', "a.b..."));
for my $p (',', '.', '|', '^', '\s+', '\t', ' ', '', 'x+', '[,;]', '(,)') { show("var[$p]", split($p, "a,b. c;d|e\tfxxg\nh")); }
my $qr = qr/[,.]/; show("qr", split($qr, "a,b.c")); my $num = 1.5; show("num", split($num, "a1.5b1x5c"));
my $bp = '('; my @b2 = eval { split($bp, "a(b") }; print "badvar [", ($@ ? "died" : "lived"), "]\n";
$_ = "p.q.r"; my @d = split '\.'; show("default", @d);
});

# s507b (#2687): `require "./M.pm"` -- an EXPLICIT path (./ ../ /) is used as
# given whatever its suffix, never searched in @INC; %INC keys the string as
# given; a second require is a no-op; BEGIN-time and eval-trapped spellings.
# INVERSE: main 08de9e4f died "Can't locate ./M2.pm in @INC".
test_transpile("require \"./M.pm\" loads the file as given (s507b, #2687)", q{
my $d = "/tmp/pcl-s507b-req-$$"; mkdir $d; mkdir "$d/sub"; chdir $d or die;
for (["M2.pm", "package M2; our \$n++; sub v { 7 } 1;"], ["sub/M5.pm", "package M5; sub y { 5 } 1;"], ["M4.pm", "package M4; sub x { 4 } 1;"]) {
  open my $f, ">", $_->[0] or die; print $f $_->[1], "\n"; close $f }
require './M2.pm'; require "./M2.pm"; print "1 ", M2::v(), " n=$M2::n ", (exists $INC{"./M2.pm"} ? "key" : "nokey"), (exists $INC{"M2.pm"} ? " bare" : " nobare"), "\n";
require "./sub/M5.pm"; require "../" . (split m{/}, $d)[-1] . "/sub/M5.pm"; print "2 ", M5::y(), "\n";
print "3 ", (eval { require "./M4.pm"; 1 } ? "ok" : "fail"), " ", (eval { require "./Nope.pm"; 1 } ? "ok" : "fail"), " ", (eval { require "M2.pm"; 1 } ? "ok" : "fail"), "\n";
unlink "M2.pm", "M4.pm", "sub/M5.pm"; rmdir "sub"; chdir "/"; rmdir $d;
});

# s507b (#2684): an explicit `close ARGV` resets `$.` (perlfunc's `close ARGV
# if eof` idiom numbers each file from 1); the implicit move to the next file
# does not; a refilled @ARGV counts from 1 again; close mid-file skips to the
# next file.  INVERSE: main 08de9e4f numbered on (f2:3:c) and close answered "".
test_transpile("close ARGV resets \$. and moves <> to the next file (s507b, #2684)", q{
my $d = "/tmp/pcl-s507b-argv-$$"; mkdir $d;
my %c = (f1 => "a\nb\n", f2 => "c\n", f3 => "d\ne\n");
for (sort keys %c) { open my $f, ">", "$d/$_" or die; print $f $c{$_}; close $f }
@ARGV = map { "$d/$_" } qw(f1 f2 f3);
while (<>) { (my $n = $ARGV) =~ s{.*/}{}; print "$n:$.:$_"; close ARGV if eof }
print "after loop [$.]\n";
@ARGV = map { "$d/$_" } qw(f1 f2);
while (<>) { (my $n = $ARGV) =~ s{.*/}{}; print "B $n:$.:$_" }
print "B after [$.]\n";
@ARGV = map { "$d/$_" } qw(f1 f2 f3);
my $l = <>; print "C1 $.:$l"; my $c = close(ARGV); print "C close=[$c] dot=[$.]\n";
$l = <>; print "C2 $.:$l";
unlink map { "$d/$_" } keys %c; rmdir $d;
});

# s508a (#2681): `use constant NAME => EXPR` evaluates EXPR ONCE, at the `use`,
# in LIST context: a shared ref (the same array every use, writes kept), a
# counter bumped once, a range / map / slice / list-returning call is the list,
# a later constant and a BEGIN block read the value, the hash form is one scalar
# taken in list context.  INVERSE: main fee16466 answered 234 n=4 / diffref / 2
# / a / an empty range / 0 / 1 / 5 / B2=10 / HB=16 S diff.
test_transpile("use constant: the value is evaluated once, in list context (s508a, #2681)", q{
my $n; BEGIN { $n = 0 }
use constant C => ++$n;
use constant T => [1, 2];
use constant H => { a => 1 };
use constant R => 1 .. 5;
use constant M => map { $_ * 2 } 1 .. 3;
use constant LT => (localtime(0))[5, 4];
sub lst { (4, 5) } sub one { wantarray ? "L" : "S" }
use constant FC => lst();
use constant B2 => C * 2;
use constant { HA => [3], HB => C + 10, HC => one() };
my $seen; BEGIN { $seen = B2 . ":" . scalar(@{+T}) }
print "01 ", C, C, C, " n=$n\n";
print "02 ", (T == T ? "sameref" : "diffref"), "\n";
push @{+T}, 3; print "03 ", scalar(@{+T}), "\n";
H->{b} = 2; print "04 ", join(",", sort keys %{+H}), "\n";
my @r = R; print "05 @r / ", scalar(R), "\n";
my @m = M; print "06 @m\n";
my @lt = LT; print "07 ", scalar(@lt), "\n";
my @fc = FC; print "08 @fc / ", scalar(FC), "\n";
print "09 ", B2, " $seen\n";
print "10 ", HA->[0], " ", HB, " ", HC, " ", (HA == HA ? "same" : "diff"), "\n";
for my $v (R) { $v = 0 } my @r2 = R; print "11 @r2\n";
my @w = (C, R); print "12 @w\n";
});

# s508a (#2681): the same once-evaluated value seen through a string eval,
# another package, a method call and ->can; a value that captures a lexical a
# BEGIN block set; a constant declared inside a named sub.  INVERSE: main
# fee16466 answered evdiff 2 / qdiff mdiff cdiff / 42 diff / Z 4.
test_transpile("use constant: one value across eval, packages, ->can and subs (s508a, #2681)", q{
use constant T => [1, 2];
my $x; BEGIN { $x = 5 }
use constant X5 => $x;
print "01 ", eval "T == T ? 'evsame' : 'evdiff'", " ", eval "scalar(\@{+T})", "\n";
print "02 ", (main::T() == T ? "qsame" : "qdiff"), " ", (main->T == T ? "msame" : "mdiff"),
      " ", (__PACKAGE__->can('T')->() == T ? "csame" : "cdiff"), "\n";
{ package Foo; use constant K => [42]; }
print "03 ", Foo::K->[0], " ", (Foo::K == Foo::K ? "same" : "diff"), " ", Foo->K->[0], "\n";
print "04 ", X5, " [", prototype("T"), "]\n";
my $c = 0; sub f { use constant Z => ++$c; Z + Z } print "05 ", f(), f(), "\n";
});

# s508a (#2682, #2683): a filehandle's NUMBER is the address its string prints
# (two handles differ, refaddr agrees, a closed handle keeps it), `\*NAME` taken
# twice is ONE glob, refaddr never calls a `0+` overload (File::Temp's NUMIFY is
# refaddr itself), and 1-arg select hands back the glob's FULL name.  INVERSE:
# main fee16466 answered numeq / zero / ra!=hex / ne / 0 / STDERR, and
# `File::Temp->new == File::Temp->new` exhausted the binding stack.
test_transpile("a filehandle's numeric identity, \\*NAME, refaddr, select's name (s508a, #2682 #2683)", q{
use Scalar::Util qw(refaddr);
use File::Temp;
my ($fa, $fb); open $fa, '<', '/dev/null' or die; open $fb, '<', '/dev/null' or die;
my ($hex) = "$fa" =~ /0x([0-9a-f]+)/;
print "01 ", ($fa == $fb ? "numeq" : "numne"), " ", ($fa == $fa ? "self" : "noself"), " ",
      ($fa + 0 > 0 ? "pos" : "zero"), "\n";
print "02 ", ($fa + 0 == hex($hex) ? "num=hex" : "num!=hex"), " ", (refaddr($fa) == $fa + 0 ? "ra=num" : "ra!=num"),
      " ", (refaddr($fa) != refaddr($fb) ? "rane" : "raeq"), "\n";
my @hs = ($fa, $fb); my ($i) = grep { $hs[$_] == $fb } 0 .. 1; print "03 $i\n";
print "04 ", (\*STDIN == \*STDIN ? "eq" : "ne"), " ", (\*STDIN == \*STDOUT ? "eq" : "ne"), " ",
      ("" . \*STDOUT eq "" . \*STDOUT ? "seq" : "sne"), "\n";
my $t1 = File::Temp->new; my $t2 = File::Temp->new;
print "05 ", ($t1 == $t1 ? "self" : "noself"), " ", ($t1 == $t2 ? "eq" : "ne"), " ",
      (refaddr($t1) == 0 + $t1 ? "ra=num" : "ra!=num"), "\n";
{ package O; use overload '0+' => sub { 42 }, fallback => 1; }
my $o = bless [], 'O'; print "06 ", $o + 0, " ", (refaddr($o) != 42 ? "raw" : "ovl"), "\n";
close $fa; print "07 ", ($fa + 0 == hex($hex) ? "kept" : "lost"), "\n";
my $old = select(STDERR); my $cur = select($old); print "08 $old $cur\n";
});

# s508a (#2631): the RIGHT side of a LIST declaration reads the variables that
# exist BEFORE it -- the OUTER pair -- wherever the outer pair is bound (block
# level, file level under strict + signatures, a loop, a named sub), exactly as
# the single-scalar `my $x = $x + 1` always did.  INVERSE: main fee16466
# answered " " for e and the strict/signatures row.
test_transpile("a list declaration's right side reads the OUTER variables (s508a, #2631)", q{
use strict; use feature q(signatures); no warnings;
my ($ox, $oy) = (1, 2);
sub row ($t, $c) { print "$t: ", $c->(), "\n" }
row "a single, anon sub" => sub { my $ox = $ox + 10; $ox };
row "b list, anon sub" => sub { my ($ox, $oy) = ($oy, $ox); "$ox $oy" };
sub n3 { my ($ox, $oy) = ($oy, $ox); "$ox $oy" } print "c named sub: ", n3(), "\n";
{ my ($p, $q) = (3, 4); my $f5 = sub { my ($p, $q) = ($q, $p); "$p $q" }; print "e block-level outer: ", $f5->(), "\n"; }
{ my ($p, $q) = (5, 6); my $f = sub { my ($p, @r) = ($q, $p, 7); "$p @r" }; print "f with an array: ", $f->(), "\n"; }
for my $i (1) { my $f = sub { my ($ox, $oy) = ($oy, $ox); "$ox $oy" }; print "g loop: ", $f->(), "\n"; }
my $f7 = sub { my ($ox, $z) = ($ox + 1, 5); "$ox $z" }; print "h self-reference: ", $f7->(), "\n";
});

# s508a (#2632): `&name;` calls with the caller's @_ -- the SAME array: the
# callee's shift / push @_ / `@_ = ()` reach the caller, through a coderef
# (`&$cr;`), a symbolic `&{"name"}`, a callee whose leading `my $x = shift;`
# run the compiler coalesced into parameters, and a `goto &name` inside the
# callee; element aliasing, `&name()` (an EMPTY @_) and a caller's array
# argument stay as before.  INVERSE: main fee16466 answered 3 / 1 2 3 / 2|3 / 2
# / 1 2 3 4 / 1 2 3 / 3 / 3 / 3 for rows 01 02 05 06 07 08 10 12 13 14.
test_transpile("&name; shares the caller's \@_ (s508a, #2632)", q{
sub u1 { shift } sub u2 { &u1; scalar(@_) }                print "01 ", u2(1, 2, 3), "\n";
sub v1 { push @_, 9 } sub v2 { &v1; "@_" }                  print "02 ", v2(1, 2, 3), "\n";
sub w1 { my ($a, $b) = @_; "$a$b" } sub w2 { my $r = &w1; "$r|@_" }   print "03 ", w2(4, 5), "\n";
sub x1 { $_[0] = "Z" } sub x2 { &x1; "@_" } my $v = "a";    print "04 ", x2($v), " v=$v\n";
my $cr = sub { shift; scalar(@_) }; sub y2 { my $n = &$cr; "$n|" . scalar(@_) } print "05 ", y2(1, 2, 3), "\n";
sub z1 { @_ = (); 0 } sub z2 { &z1; scalar(@_) }            print "06 ", z2(1, 2), "\n";
sub n1 { shift } sub n2 { &n1; &n1; "@_" }                   print "07 ", n2(1, 2, 3, 4), "\n";
sub m1 { &n1; scalar(@_) } sub m2 { &m1; "@_" }              print "08 ", m2(1, 2, 3), "\n";
sub o1 { scalar(@_) } sub o2 { my $c = &o1(); my $d = &o1; "$c $d" } print "09 ", o2(7, 8), "\n";
sub p1 { goto &u1 } sub p2 { &p1; scalar(@_) }               print "10 ", p2(1, 2, 3), "\n";
sub r1 { my $s = shift; r3(@_); $s } sub r3 { shift } sub r2 { &r1; scalar(@_) } print "12 ", r2(1, 2, 3), "\n";
sub s1 { &{"u1"}; scalar(@_) }                               print "13 ", s1(1, 2, 3), "\n";
sub t1 { my $x = shift; "$x" } sub t2 { for (1 .. 2) { &t1 } scalar(@_) } print "14 ", t2(1, 2, 3), "\n";
sub e1 { &u1; scalar(@_) } my @arr = (1, 2, 3); e1(@arr); print "15 @arr\n";
});


# s507c (#2700): a body that is ONLY `my (LIST) = @_` returns the list
# assignment's value -- the params in list context, the @_ COUNT in scalar
# context -- where the binding fast path left nothing; a signature sub stays
# the empty list (#752).  (#2701): `{;` is perl's explicit BLOCK, so `sub f {
# {;} }` is the empty list; `{ }` stays an anon hash, `map {; ...}` a block.
# INVERSE: main fee16466 gave (0, undef) and a HASH ref.
test_transpile("a body of only my (LIST) = @_ is its value; {;} is a block (s507c, #2700 #2701)", q{
no warnings; use feature 'signatures';
sub show { my ($n, $c) = @_; my @l = $c->(5, 6); my $s = $c->(5, 6); print "$n ", scalar(@l), "[", join(",", map { defined $_ ? (ref $_ ? ref $_ : $_) : "u" } @l), "] ", (defined $s ? (ref $s ? ref $s : $s) : "u"), "\n" }
sub la1 { my ($x) = @_ } sub la2 { my ($x, $y) = @_ } sub la3 { my ($x) = @_; } sub la4 { my ($x, @r) = @_ } sub sa1 { my $x = shift }
show("la1", \&la1); show("la2", \&la2); show("la3", \&la3); show("la4", \&la4); show("sa1", \&sa1);
sub sg ($x, $y) { } show("sg", \&sg); sub z { my ($p) = @_; } my @z = z(); print "z ", scalar(@z), " ", scalar(z()), "\n";
sub bb2 { {; } } sub bb3 { {; 4 } } sub bb4 { { } } sub bb6 { {; ; } } sub bb7 { 1; {;} }
show("bb2", \&bb2); show("bb3", \&bb3); show("bb4", \&bb4); show("bb6", \&bb6); show("bb7", \&bb7);
my @l = map {; "$_" => 1 } 1, 2; my @e = map {;} 1, 2; my $i = 0; while ($i++ < 3) {;} if (1) {;}
print "map ", scalar(@l), " ", scalar(@e), " $i\n";
});

# s507c (review F2 on #2701): `{;` with content after it, STARTING a
# statement, is a BLOCK too -- `sub f { {; a => 1 } }` returns (a, 1); `{ a =>
# 1 }` and `+{ a => 1 }` stay hash references.  INVERSE: main fee16466 and the
# first #2701 build returned a HASH ref for b3 / b4.
test_transpile("{; LIST } starting a statement is a block, { k => v } a hash (s507c, review F2)", q{
sub show { my ($n, $c) = @_; my @l = $c->(); my $s = $c->(); print "$n ", scalar(@l), " [", join(",", map { ref $_ ? ref $_ : defined $_ ? $_ : "u" } @l), "] ", (ref $s ? ref $s : defined $s ? $s : "u"), "\n" }
sub b3 { {; a => 1 } } sub h1 { { a => 1 } } sub h2 { +{ a => 1 } } sub e1 { {; } } sub b4 { {; ; a => 1 } }
sub b5 { 1; {; a => 2, 3 } } sub b6 { if (1) {; a => 1 } } sub b7 { do {; a => 1 } }
show(b3 => \&b3); show(h1 => \&h1); show(h2 => \&h2); show(e1 => \&e1); show(b4 => \&b4); show(b5 => \&b5); show(b6 => \&b6); show(b7 => \&b7);
my @x = map {; "$_" => 1 } 1, 2; print scalar(@x), "\n"; our $z = 7; print ${; "z"}, "\n"; {; print "bare\n" }
});


done_testing();
