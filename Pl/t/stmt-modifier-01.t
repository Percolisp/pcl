#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# stmt-modifier-01.t — task #464: a trailing STATEMENT MODIFIER on a statement
# class whose lowering slices the statement's tokens by position.
#
#     require $m if 1;                        # perl: loads it   PCL: DROPPED
#     require $m unless $INC{$m};             # perl: loads it   PCL: DROPPED
#     local($\, $,) = (undef, "") if 1;       # perl: localizes  PCL: DROPPED
#
# while `require $m;`, `require Foo if 1;` (the BAREWORD spelling),
# `if (1) { require $m }` and `local $x = V if 1;` (the single-variable branch)
# all worked.  ONE cause: the modifier split lived inside
# _process_expression_statement, so every per-class handler that takes "the
# tokens after `require`" / "the tokens after the `=`" handed the modifier
# straight to the expression parser, which then had a bare `if` Word with no
# operator around it — "Bug. Fell through. Missing case: [", statement gone,
# and SILENTLY gone in module mode (Sub::Uplevel, Test2::API::Context,
# Test2::API::InterceptResult(::Event), Test2::Formatter::TAP).
#
# Two shared halves now, one copy each (Pl/Parser.pm):
#   _split_trailing_modifier  — take the modifier off a token run, with the set
#                               of words THIS caller can lower
#   _wrap_statement_modifier  — wrap an already-lowered form in it
#
# Every expectation below is the live `perl` answer (probed s441b, 5.40.3).
#
# WHY `require` accepts all six modifiers and `local` only if/unless: `require`
# is an ordinary runtime op, so p-if/p-unless/p-while/p-until/p-foreach say
# exactly what perl says.  `local` compiles to a let/p-local-cell that stays
# OPEN over the rest of the block, and perl's `local $x = 5 for (1,2)`
# localizes and RESTORES once per iteration — the value does not survive the
# statement (probed).  An open let cannot express that, so a loop modifier on
# `local` keeps DROPPING, loudly; row 9 is that promise.
#
# The three residues this file used to record as unfixed are FIXED — s446i,
# tasks #508 / #509 / #510, rows 13-19 below:
#   * a BARE `local $x if 0;` (no initializer) used to localize anyway, where
#     perl does not run the statement at all.  The split now happens ONCE at
#     the head of _process_local_declaration, over the whole token run, so the
#     branches with no RHS see it too; and with no assignment all six modifiers
#     lower (a loop one runs its loop with an EMPTY body and localizes nothing,
#     which is exactly perl, because the slot is restored per iteration).
#   * an ELEMENT or SLICE target inside a `local` LIST (`local($p,$h{a}) =
#     (5,6)`) was localized and restored but never ASSIGNED — the scan
#     flattened `$h{a}` to the bare Symbol `$h`.  A target is a structured item
#     now: the CONTAINER for the save/restore macro, the setf PLACE for the
#     assignment.
#   * `$!` inside a `local` LIST assignment was likewise never assigned,
#     because storage and place differ for it alone (*p-stored-errno* vs
#     (p-errno-string)) and the list took the storage name.
#
# The last divergence of the family is FIXED — s450v, task #541, rows 22-28
# below: a WRITE inside the scope of a false-conditioned `local` now survives
# the block, because the SAVE AND RESTORE are conditional, never the value.
# "Do not localize" used to be spelled "localize to a COPY OF THE CURRENT
# VALUE", which is observationally identical only while nothing WRITES the
# slot: a save and restore of an unchanged slot is invisible, a save and
# restore AROUND A WRITE is not, and perl (which never ran the statement)
# keeps the write.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 48;

# Fixture modules built by the HARNESS (real perl), with their directory
# interpolated into the generated program: the require rows then depend on
# nothing about which core modules this machine has, or how noisy they are.
my $dir = tempdir(CLEANUP => 1);
for my $n (qw(m1 m2 m3 m4 m5)) {
    open my $fh, '>', "$dir/$n.pm" or die "fixture $n: $!";
    print $fh "\$main::LOADED{'$n'}++;\n1;\n";
    close $fh;
}
my $FIX = qq{my \$D = "$dir";\n};
sub loaded { return qq{sub L { my \$n = shift; (\$main::LOADED{\$n} // 0) }\n} }

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (a DROPPED statement fails the row, via PCLCore) and run.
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

sub emitted { return PCLCore::transpile("$pl2cl " . write_pl($_[0])) }

# ── 1. `local(LIST) = RHS if/unless COND` — the value AND the dynamic scope ──
# `s1()` is called from inside the block, so a row cannot pass by shadowing
# lexically: what it prints is what a CALLED SUB sees.
is(run_cl(<<'PL'), "t1:in:7,8\nt1:out:1,2\nt0:in:1,2\nt0:out:1,2\nu1:in:1,2\nu0:in:7,8\n",
our ($p,$q);
sub s1 { my $t = shift; print "$t:in:$p,$q\n" }
$p=1; $q=2; { local($p,$q)=(7,8) if 1;      s1("t1"); } print "t1:out:$p,$q\n";
$p=1; $q=2; { local($p,$q)=(7,8) if 0;      s1("t0"); } print "t0:out:$p,$q\n";
$p=1; $q=2; { local($p,$q)=(7,8) unless 1;  s1("u1"); }
$p=1; $q=2; { local($p,$q)=(7,8) unless 0;  s1("u0"); }
PL
   'local LIST = RHS if/unless COND: localizes only when the condition holds');

# A false condition means perl never reaches the statement, so the RHS never
# runs; and the CONDITION is evaluated first, and exactly once.
is(run_cl(<<'PL'), "f:in:1,2\nt:RHS\nt:in:7,8\nC\nR\ndone\n",
our ($p,$q);
sub r { my $t = shift; print "$t:RHS\n"; (7,8) }
$p=1; $q=2; { local($p,$q)=r("f") if 0; print "f:in:$p,$q\n"; }
$p=1; $q=2; { local($p,$q)=r("t") if 1; print "t:in:$p,$q\n"; }
my $n = 0;
sub c { print "C\n"; $n++; 1 }
sub r2 { print "R\n"; (7,8) }
{ local($p,$q)=r2() if c(); }
print "done\n" if $n == 1;
PL
   'the RHS runs only when the condition holds; the condition runs once, first');

# The RHS still reads the OLD values (it is evaluated before the localization).
is(run_cl(<<'PL'), "swap:2,1\nout:1,2\n",
our ($p,$q); $p=1; $q=2;
{ local($p,$q)=($q,$p) if 1; print "swap:$p,$q\n"; }
print "out:$p,$q\n";
PL
   'the RHS of a conditional local LIST sees the pre-localization values');

# Containers, `undef` skip slots and a short RHS behave as they do without a
# modifier: the gated assignment writes every element, undef included.
is(run_cl(<<'PL'), "a1:9,10 11\na0:1,4 5\nh0:1,k=4\ns1:1,8\ns0:1,2\nshort:7,U\n",
our ($p,@z,%h,$a,$b);
$p=1; @z=(4,5); { local($p,@z)=(9,10,11) if 1; print "a1:$p,@z\n"; }
$p=1; @z=(4,5); { local($p,@z)=(9,10,11) if 0; print "a0:$p,@z\n"; }
$p=1; %h=(k=>4); { local($p,%h)=(9,'j',10) if 0;
                   print "h0:$p,", join(",", map {"$_=$h{$_}"} sort keys %h), "\n"; }
$a=1; $b=2; { local(undef,$b)=(7,8) if 1; print "s1:$a,$b\n"; }
$a=1; $b=2; { local(undef,$b)=(7,8) if 0; print "s0:$a,$b\n"; }
$a=1; $b=2; { local($a,$b)=(7) if 1;
              print "short:", defined($a)?$a:'U', ",", defined($b)?$b:'U', "\n"; }
PL
   'arrays, hashes, skip slots and a short RHS under a conditional local LIST');

# The wild line, both branches (Test2::Formatter::TAP:111 and :155).
is(run_cl(<<'PL'), "abzE",
$\ = "E"; $, = "C";
{ local($\, $,) = (undef, "") if $\ || $,; print "a","b"; }
print "z";
PL
   'the Test2::Formatter::TAP line: `local($\, $,) = (undef, "") if $\ || $,`');

# ── 2. `require EXPR` with a modifier — all six ─────────────────────────────
# Each fixture bumps $main::LOADED{NAME} when it is loaded, so the observable
# is "did the require happen", counted, not merely "does %INC mention it".
is(run_cl($FIX . loaded() . <<'PL'), "if1:1\nif0:0\nunless:1\nparen:1\nconcat:1\nkey:1\n",
{ my $m = "$D/m1.pm"; require $m if 1;             print "if1:",    L('m1'), "\n"; }
{ my $m = "$D/m2.pm"; require $m if 0;             print "if0:",    L('m2'), "\n"; }
{ my $m = "$D/m2.pm"; require $m unless $INC{$m};  print "unless:", L('m2'), "\n"; }
{ my $m = "$D/m3.pm"; require($m) unless $INC{$m}; print "paren:",  L('m3'), "\n"; }
{ my $m = "$D/m4";    require $m . ".pm" if 1;     print "concat:", L('m4'), "\n"; }
{ my %h = (if => "$D/m5.pm"); require $h{if} if 1; print "key:",    L('m5'), "\n"; }
PL
   'require SCALAR with if/unless (and a hash key spelled `if` inside it)');

# A loop modifier really loops; %INC still makes the second require a no-op,
# so the fixture's counter stays 1 while the loop variable advances.
is(run_cl($FIX . loaded() . <<'PL'), "for:1\nwhile:1,c=2\n",
{ my $m = "$D/m1.pm"; require $m for (1,2); print "for:", L('m1'), "\n"; }
{ my $c = 0; my $m = "$D/m2.pm"; require $m while $c++ < 1;
  print "while:", L('m2'), ",c=$c\n"; }
PL
   'require SCALAR with the loop modifiers for/while');

# A LITERAL path with a modifier is a RUNTIME conditional, not the
# compile-time (p-eval-always …) reading the unmodified spelling gets.
is(run_cl(qq{require "$dir/m1.pm" if 0;  print "lit0:", (\$main::LOADED{m1} // 0), "\\n";
require "$dir/m1.pm" if 1;  print "lit1:", (\$main::LOADED{m1} // 0), "\\n";
require 5.008 if 1;
require 99.9  if 0;
print "ver:ok\\n";
}), "lit0:0\nlit1:1\nver:ok\n",
   'require "literal" / require VERSION under a modifier are runtime-gated');

# ── 3. what must NOT change ─────────────────────────────────────────────────
# A loop modifier on `local`: perl restores the localization at the end of
# each implicit iteration, so the value does not survive the statement.  An
# open let could not say that, so this row used to assert the LOUD DROP.
# Since s494p (task #2098, Pl::Parser::_desugar_loop_modifiers) the statement
# IS its block loop, `for (1,2) { local $p = 5; }`, whose own scope is exactly
# perl's per-iteration restore — so it now lowers and answers perl's
# `<u>` (probed 5.40.3: $p is left undefined, as it was before the loop).
{
    my ($cl, $err, $rc) =
      PCLCore::transpile_raw("$pl2cl " . write_pl(q{our $p; local $p = 5 for (1,2);}));
    unlike($err, qr/^PCL: statement dropped/m,
           'a LOOP modifier on `local` lowers (as its block loop), not dropped');
    is(run_cl(q{our $p; local $p = 5 for (1,2); print "<", (defined $p ? $p : "u"), ">\n";}),
       "<u>\n", '... and restores per iteration, as perl does');
}

# `local *glob = RHS if COND` uses the same splitter now; it worked before and
# must still work, in both directions.
is(run_cl(<<'PL'), "if1:2\nif0:1\nun1:1\nplain:2\nout:1\n",
sub tgt { 1 }
{ local *tgt = sub { 2 } if 1;     print "if1:",   tgt(), "\n"; }
{ local *tgt = sub { 2 } if 0;     print "if0:",   tgt(), "\n"; }
{ local *tgt = sub { 2 } unless 1; print "un1:",   tgt(), "\n"; }
{ local *tgt = sub { 2 };          print "plain:", tgt(), "\n"; }
print "out:", tgt(), "\n";
PL
   'local *glob = RHS if/unless COND still lowers through the shared splitter');

# ── 4. the emission shapes, so a silent re-reading is visible ───────────────
like(emitted(q{my $m = "x.pm"; require $m unless $INC{$m};}),
     qr/\(p-unless .*\(p-require-file/s,
     'require SCALAR + unless emits (p-unless COND (p-require-file …))');

like(emitted(q{our ($p,$q); local($p,$q) = (7,8) if 1;}),
     qr/\(when pcl-local-cond-\d+ \(p-list-=/,
     'a conditional local LIST gates the assignment on one condition temporary');

# ── 5. task #508 — a BARE `local` (no initializer) takes its modifier ────────
# `s1()` is called from inside the block, so no row can pass by shadowing
# lexically: what it prints is what a CALLED SUB sees.  Every expectation is
# the live `perl` answer (probed s446i, 5.40.3); on the pre-fix parser every
# `if 0` / `unless 1` row below read U instead of the value.
is(run_cl(<<'PL'), "t1:U\nt1:out:1\nt0:1\nt0:out:1\nu1:1\nu1:out:1\nu0:U\nu0:out:1\na0:2\na1:0\nh0:1\nh1:0\n",
our ($p,@z,%h);
sub s1 { my $t = shift; print "$t:", defined($p) ? $p : 'U', "\n" }
$p=1; { local $p if 1;      s1("t1"); } print "t1:out:$p\n";
$p=1; { local $p if 0;      s1("t0"); } print "t0:out:$p\n";
$p=1; { local $p unless 1;  s1("u1"); } print "u1:out:$p\n";
$p=1; { local $p unless 0;  s1("u0"); } print "u0:out:$p\n";
@z=(4,5); { local @z if 0; print "a0:", scalar(@z), "\n"; }
@z=(4,5); { local @z if 1; print "a1:", scalar(@z), "\n"; }
%h=(k=>4); { local %h if 0; print "h0:", scalar(keys %h), "\n"; }
%h=(k=>4); { local %h if 1; print "h1:", scalar(keys %h), "\n"; }
PL
   'bare `local $x/@a/%h if|unless COND` localizes only when the condition holds');

is(run_cl(<<'PL'), "l0:1,2\nl1:U,U\nout:1,2\nsub:1\n",
our ($p,$q); $p=1; $q=2;
{ local ($p,$q) if 0; print "l0:$p,$q\n"; }
{ local ($p,$q) if 1;
  print "l1:", defined($p)?$p:'U', ",", defined($q)?$q:'U', "\n"; }
print "out:$p,$q\n";
sub f { local $p if 0; return defined($p) ? $p : 'U' }
print "sub:", f(), "\n";
PL
   'bare `local (LIST) if COND`, and the same inside a sub');

# A LOOP modifier on a bare `local` is lowerable exactly: perl restores the
# localization at the end of each implicit iteration, so nothing survives the
# statement and the only observable effect is the loop's own evaluation.  The
# `seen` row proves the list IS evaluated (it is not simply skipped).
is(run_cl(<<'PL'), "for:1\nwhile:1,c=3\nseen:7 8\nout:1\n",
our $p; $p = 1;
my @seen;
{ local $p for (1,2,3); print "for:", defined($p)?$p:'U', "\n"; }
my $c = 0;
{ local $p while $c++ < 2; print "while:", defined($p)?$p:'U', ",c=$c\n"; }
{ local $p foreach (grep { push @seen, $_; 1 } 7,8);
  print "seen:@seen\n"; }
print "out:$p\n";
PL
   'a LOOP modifier on a bare `local` runs the loop and localizes nothing');

# The two other no-RHS branches: a hash ELEMENT and a GLOB.
is(run_cl(<<'PL'), "e0:1\ne1:U\neout:1\ng0:1\ngout:1\n",
our %h; our $w; $h{a} = 1; $w = 0;
{ local $h{a} if 0; print "e0:", defined($h{a})?$h{a}:'U', "\n"; }
{ local $h{a} if 1; print "e1:", defined($h{a})?$h{a}:'U', "\n"; }
print "eout:$h{a}\n";
sub tgt { 1 }
{ local *tgt if 0; print "g0:", tgt(), "\n"; }
print "gout:", tgt(), "\n";
PL
   'a bare `local $h{k}` / `local *glob` under a modifier is conditional too');

# ── 6. task #509 / #510 — ELEMENT, SLICE and $! targets in a `local` LIST ────
# s2() is called from inside the block: a `local` a called sub cannot see is
# not a `local`.  Pre-fix every element read its OLD value inside the block
# (the assignment went to a phantom scalar $h) — perl-tests/readline.t:285's
# `local($SIG{__WARN__},$^W) = (sub {…}, 1)` never installed its handler.
is(run_cl(<<'PL'), "in:5,6,7,8\nout:0,1,2,1\nsl:9,10,11\nslout:0,1,2\n",
our %h; our @a; our $p;
$h{a}=1; $h{b}=2; @a=(1,2); $p=0;
sub s2 { print "in:$p,$h{a},$h{b},$a[0]\n" }
{ local ($p, $h{a}, $h{b}, $a[0]) = (5,6,7,8); s2(); }
print "out:$p,$h{a},$h{b},$a[0]\n";
{ local ($p, @h{'a','b'}) = (9,10,11); print "sl:$p,$h{a},$h{b}\n"; }
print "slout:$p,$h{a},$h{b}\n";
PL
   'element, array-element and hash-SLICE targets in a local LIST are assigned and restored');

is(run_cl(<<'PL'), "m0:0,1\nm1:5,6\nout:0,1\n",
our %h; our $p; $h{a}=1; $p=0;
{ local ($p, $h{a}) = (5,6) if 0; print "m0:$p,$h{a}\n"; }
{ local ($p, $h{a}) = (5,6) if 1; print "m1:$p,$h{a}\n"; }
print "out:$p,$h{a}\n";
PL
   'an element target in a local LIST under a modifier: assigned only when the condition holds');

is(run_cl(<<'PL'), "in:3,4\nout:2\nswap:6,5\nout2:2\n",
our $p; $p = 0; $! = 2;
sub s3 { print "in:", ($!+0), ",$p\n" }
{ local ($!, $p) = (3,4); s3(); }
print "out:", ($!+0), "\n";
{ local ($p, $!) = (5,6); print "swap:", ($!+0), ",$p\n"; }
print "out2:", ($!+0), "\n";
PL
   '$! in a local LIST is assigned in either slot, and restored (task #510)');

# Rule 12: a target shape with no lowering is a DROP — loud at compile time
# and a perl-shaped die when reached — never the old silent flattening to
# whatever Symbol it happened to contain.  (A `local` statement handler cannot
# just die: nothing above it catches, so the whole FILE would be lost.)  The
# chained-subscript target these two rows used to drop is LOWERED since s543g
# (#540: the row after them runs it); a symbolic ARRAY deref in a list is the
# shape that still has no lowering.
{
    my ($cl, $err, $rc) = PCLCore::transpile_raw("$pl2cl " . write_pl(
        q{no strict "refs"; our @a = (1); our $p; local ($p, @{"main::a"}) = (5,6);}));
    like($err, qr/^PCL: statement dropped.*unsupported `local` target/m,
         'a symbolic array-deref target in a local LIST drops loudly (rule 12)');
    like($cl, qr/PARSE ERROR: .*unsupported `local` target/,
         '…and the file still compiles: only that statement is replaced');
}
is(run_cl(<<'PL'), "5,6\nundef,1\n",
our %h; our $p; $h{a}={b=>1}; { local ($p, $h{a}{b}) = (5,6); print "$p,$h{a}{b}\n" }
print defined $p ? "def" : "undef", ",$h{a}{b}\n";
PL
   'a chained-subscript target in a local LIST localizes the inner element (#540; was the drop above)');

# ── 7. task #541 — the SAVE AND RESTORE are conditional, never the value ────
# Every expectation below is the live `perl` answer (probed s450v, 5.40.3).
# The rows all WRITE the localized slot inside the block, which is the only
# thing that can tell "did not localize" from "localized to the current
# value": under the old spelling every `if 0` row below restored the write.

is(run_cl(<<'PL'), "s0:9\ns0out:9\ns1:9\ns1out:1\nu1out:9\nu0out:1\na0out:9\na1out:1 2\nh0out:z\nh1out:k\n",
our $p; our @a; our %h;
sub w { $p = 9 }
$p=1; { local $p if 0; w(); print "s0:$p\n"; } print "s0out:$p\n";
$p=1; { local $p if 1; w(); print "s1:$p\n"; } print "s1out:$p\n";
$p=1; { local $p unless 1; w(); } print "u1out:$p\n";
$p=1; { local $p unless 0; w(); } print "u0out:$p\n";
@a=(1,2); { local @a if 0; @a=(9); } print "a0out:@a\n";
@a=(1,2); { local @a if 1; @a=(9); } print "a1out:@a\n";
%h=(k=>1); { local %h if 0; %h=(z=>9); } print "h0out:", join(",",sort keys %h), "\n";
%h=(k=>1); { local %h if 1; %h=(z=>9); } print "h1out:", join(",",sort keys %h), "\n";
PL
   'a write from a CALLED SUB survives a false-conditioned scalar/array/hash local');

is(run_cl(<<'PL'), "e0:9,8\ne1:1,1\nenv0:nine\n",
our $p; our %h; our @a;
sub w2 { $h{k} = 9; $a[0] = 8 }
$h{k}=1; @a=(1,2);
{ local $h{k} if 0; local $a[0] if 0; w2(); } print "e0:$h{k},$a[0]\n";
$h{k}=1; @a=(1,2);
{ local $h{k} if 1; local $a[0] if 1; w2(); } print "e1:$h{k},$a[0]\n";
$ENV{PCLT541} = "one";
{ local $ENV{PCLT541} if 0; $ENV{PCLT541} = "nine"; } print "env0:$ENV{PCLT541}\n";
PL
   'ELEMENT targets (hash, array, %ENV) under a modifier save only when it holds');

is(run_cl(<<'PL'), "l0:9,8\nRHS\nl1:1,2\ns0:9\n",
our ($p,$q);
sub r { print "RHS\n"; (5,6) }
($p,$q)=(1,2);
{ local ($p,$q) = r() if 0; ($p,$q) = (9,8); } print "l0:$p,$q\n";
($p,$q)=(1,2);
{ local ($p,$q) = r() if 1; ($p,$q) = (9,8); } print "l1:$p,$q\n";
$p=1;
{ local $p = r() if 0; $p = 9; } print "s0:$p\n";
PL
   'the `local(LIST) = RHS if 0` twin: no localization, and the RHS never runs');

is(run_cl(<<'PL'), "sep:X\npipe:1\nderef:9\nderefin:u\nderefout:9\n",
our $p; $p = 1;
{ local $/ if 0; $/ = "X"; } print "sep:", (defined $/ ? $/ : "u"), "\n";
$| = 0;
{ local $| if 0; $| = 1; } print "pipe:$|\n";
our $zz; $zz = 1; my $n = "zz";
{ local ${$n} if 0; $zz = 9; } print "deref:$zz\n";
{ local ${$n} if 1; print "derefin:", (defined $zz ? $zz : "u"), "\n"; } print "derefout:$zz\n";
PL
   'the three OTHER lowerings under a modifier: a magic defvar, $|, a symbolic deref');

# `local @a[1..2]` is the range spelling: one key GROUP whose value is a
# vector.  p-local-array-slice used to demand an ADJUSTABLE vector and p-..
# builds a simple one, so the whole slice collapsed onto index 0 — which is
# why the modifier form used to drop rather than emit it.
is(run_cl(<<'PL'), "r0:1 8 9 4\nr1in:1   4\nr1:1 2 3 4\nr2in:1   4\nr2:1 2 3 4\nhs0:8,9\nhs1in:5,6\nhs1:1,2\n",
our @a; our %h;
@a=(1,2,3,4); { local @a[1..2] if 0; @a[1..2] = (8,9); } print "r0:@a\n";
@a=(1,2,3,4); { local @a[1..2] if 1; print "r1in:@a\n"; } print "r1:@a\n";
@a=(1,2,3,4); { local @a[1..2]; print "r2in:@a\n"; } print "r2:@a\n";
%h=(a=>1,b=>2); { local @h{'a','b'} if 0; @h{'a','b'} = (8,9); } print "hs0:$h{a},$h{b}\n";
%h=(a=>1,b=>2); { local @h{'a','b'} = (5,6) if 1; print "hs1in:$h{a},$h{b}\n"; } print "hs1:$h{a},$h{b}\n";
PL
   'SLICE targets: a range and a key list, conditional and not');

# #690 (closed s543c; fixed by an unknown earlier change, verified on 7ea827a6):
# the range slice WITH an initializer -- `local @a[1..2] = (7,8)` took the
# single-element arm and wrote 8 to index 0.  The four spellings (range / list
# x initializer or not) and their `if COND` twins; expected text probed
# against perl 5.40.3.
is(run_cl(<<'PL'), "in=1 7 8 4 out=1 2 3 4\nin2=1 7 8 4 out2=1 2 3 4\nin3=1,u,u,4 out3=1 2 3 4\nin4=1,u,u,4 out4=1 2 3 4\nin5=1 7 8 4 out5=1 2 3 4\nin6=1 7 8 4 out6=1 2 3 4\nin7=1,u,u,4 out7=1 2 3 4\nin8=1 2 3 4 out8=1 2 3 4\n",
our @a; @a = (1,2,3,4); sub j { join(",", map { $_ // 'u' } @a) }
{ local @a[1..2] = (7,8); print "in=@a"; } print " out=@a\n";
{ local @a[1,2] = (7,8); print "in2=@a"; } print " out2=@a\n";
{ local @a[1..2]; print "in3=", j(); } print " out3=@a\n";
{ local @a[1,2]; print "in4=", j(); } print " out4=@a\n";
{ local @a[1..2] = (7,8) if 1; print "in5=@a"; } print " out5=@a\n";
{ local @a[1,2] = (7,8) if 1; print "in6=@a"; } print " out6=@a\n";
{ local @a[1..2] if 1; print "in7=", j(); } print " out7=@a\n";
{ local @a[1..2] = (7,8) if 0; print "in8=@a"; } print " out8=@a\n";
PL
   '#690: a RANGE slice with an initializer is a slice, with and without a modifier');

# The emission promise this fix was measured against: the UNCONDITIONAL
# spellings are byte-identical to what they always emitted (corpus-diff over
# the 111-file corpus showed only the two files that contain a conditional
# `local`), and only the conditional ones take the new forms.
{
    my $cond = emitted(q{our $p; our %h; { local $p if 0; local $h{k} if 0; }});
    like($cond, qr/\(p-local-cell-if pcl-local-cond-\d+ \$p /,
         'a conditional local on an ordinary global emits p-local-cell-if');
    # An element with ONE key reads the condition once, so it is inlined
    # rather than bound to a temporary (which the multi-key shapes need).
    like($cond, qr/\(p-local-maybe \(p-true-p 0\) \(p-local-hash-elem /,
         '…and a conditional local on an element emits p-local-maybe');
}
{
    my $plain = emitted(q{our $p; our %h; { local $p; local $h{k}; }});
    like($plain, qr/\(p-local-cell \$p /,
         'the UNCONDITIONAL spelling still emits plain p-local-cell');
    unlike($plain, qr/p-local-cell-if|p-local-maybe/,
           '…with no conditional wrapper anywhere');
}

# ── 5. `my @a = (1,2) if COND` — the CONTAINER declaration (task #620) ───────
# The same family, one branch further: `Pl::Parser2::_lower_block`'s container
# arm handed the WHOLE token run both to `_multi_decl` (which then saw `if`
# where it wanted `=` and reported "not a declaration" — the WHOLE-FILE
# `Parser2 TODO: unsupported declaration` die for the no-init spelling) and to
# the expression machinery (which answered "Bug. Fell through. Missing case"
# — the statement DROPPED, a run-time die since the flip).  The single-SCALAR
# branch has always split the modifier and `our` gets it from
# `Pl::Parser::_process_our_declaration`; only the container arm never did.
#
# The DISCRIMINATOR that made it one arm and not the modifier: `my $x = 1 if
# 0`, `our @a = (1,2) if 1` and `@t = (1,2) if COND` (no `my`) all worked.
#
# Perl's semantics, probed (5.40.3): the container is DECLARED whatever the
# condition says, and only the assignment is guarded — a false condition
# leaves it declared and EMPTY and does not evaluate the RHS at all.
# (The `my $x = EXPR if COND` retain-across-calls behaviour is perl's
# documented "do not rely" territory; nothing here depends on it — row 4 asks
# only that a fresh call sees a fresh, correct value.)

is(run_cl(<<'PL'), "a1:[] 0\na2:[1 2] 2\nh1: 0\nh2:a=1 1\nu1:[]\nu2:[1 2]\n",
no warnings;
{ my @t = (1,2) if 0; print "a1:[@t] ", scalar(@t), "\n"; }
{ my @t = (1,2) if 1; print "a2:[@t] ", scalar(@t), "\n"; }
{ my %h = (a=>1) if 0; print "h1:", join(",", map {"$_=$h{$_}"} sort keys %h), " ", scalar(keys %h), "\n"; }
{ my %h = (a=>1) if 1; print "h2:", join(",", map {"$_=$h{$_}"} sort keys %h), " ", scalar(keys %h), "\n"; }
{ my @t = (1,2) unless 1; print "u1:[@t]\n"; }
{ my @t = (1,2) unless 0; print "u2:[@t]\n"; }
PL
   '#620 array and hash containers, if and unless, both truth values');

is(run_cl(<<'PL'), "calls:0 []\ncalls:1 [5 6]\nlist1:[1][2 3]\nlist0:[U][]\n",
no warnings;
our $n; my @t;
sub g2 { $n++; return (5,6) }
{ $n = 0; my @t = g2() if 0; print "calls:$n [@t]\n"; }
{ $n = 0; my @t = g2() if 1; print "calls:$n [@t]\n"; }
{ my ($p, @q) = (1,2,3) if 1; print "list1:[$p][@q]\n"; }
{ my ($p, @q) = (1,2,3) if 0; print "list0:[", defined($p)?$p:'U', "][@q]\n"; }
PL
   '#620 a false condition does not evaluate the RHS; the mixed LIST form too');

# A no-init container decl under a modifier used to die the WHOLE FILE
# (`_multi_decl` refused the shape).  Nothing is assigned, but the CONDITION
# still RUNS — perl evaluates it for its side effects.
is(run_cl(<<'PL'), "c1:1 0\nc2:1 0\nc3:1\n",
no warnings;
our $c;
sub cc { $c++; 1 }
{ $c = 0; my @a if cc(); print "c1:$c ", scalar(@a), "\n"; }
{ $c = 0; my %h if cc(); print "c2:$c ", scalar(keys %h), "\n"; }
{ $c = 0; my $x if cc(); print "c3:$c\n"; }
PL
   '#620 a NO-INIT container decl under a modifier: declared, condition runs');

# The container is a real lexical: a named sub capturing it, a package-scoped
# one, and the string-eval route all see the assigned value.
is(run_cl(<<'PL'), "cap:[1 2]\neval:[5 6]\nsub:[7 8]\n",
no warnings;
my @cv = (1,2) if 1;
sub cap { return "@cv" }
print "cap:[", cap(), "]\n";
my $s = eval 'my @e = (5,6) if 1; "@e"';
print "eval:[", (defined $s ? $s : "ERR:$@"), "]\n";
our @outer; @outer = (7,8);
sub sub1 { my @a = @outer if 1; return "@a" }
print "sub:[", sub1(), "]\n";
PL
   '#620 the captured-by-a-named-sub, string-eval and in-sub routes');

# The inverses.  `_split_modifier` scans the statement's TOP-LEVEL children, so
# a low-precedence tail is not a modifier and a hash key spelled `if` is not
# either — the container arm's own comment already drew that distinction.
is(run_cl(<<'PL'), "t4:[2 2]\nt5:[1 2 3]\n",
no warnings;
{ my @a = map { $_ * 2 } (1,1) if 1; print "t4:[@a]\n"; }
{ my @a = sort { $a <=> $b } (3,1,2) if 1; print "t5:[@a]\n"; }
PL
   '#620 a BLOCK-taking list operator in the RHS, under a modifier');

# The inverses: `_split_modifier` scans the statement's TOP-LEVEL children, so
# a low-precedence tail is not a modifier, a paren-less list operator's
# arguments are not either, and a hash key spelled `if` is not — the container
# arm's own comment already drew that distinction.  This row passes on the
# BASE tree (it contains no conditional container declaration).
is(run_cl(<<'PL'), "t1:[1 2]\nt2:[1 2]\nt3:if=1,unless=2\nt6:[1 2]\n",
no warnings;
sub ff { return @_ }
{ my @a = (1,2), 3; print "t1:[@a]\n"; }
{ my @a = (ff 1, 2); print "t2:[@a]\n"; }
{ my %h = (if => 1, unless => 2); print "t3:", join(",", map {"$_=$h{$_}"} sort keys %h), "\n"; }
{ my @a; @a = (1,2) if 1; print "t6:[@a]\n"; }
PL
   '#620 inverse: a low-precedence tail, a paren-less list op and a key named `if`');

# The EMISSION promise: only the ASSIGNMENT is conditional — the `let` that
# declares the container is not, which is why a false condition still leaves it
# declared and empty.  And the unconditional spelling is untouched.
{
    my $cond = emitted(q{my @t = (1,2) if 0; print scalar(@t);});
    like($cond, qr/\(p-let \(\(\@t :array \(make-array 0 /,
         '#620 shape: the let still binds the container unconditionally');
    like($cond, qr/\(p-if 0 \(p-array-= \@t/,
         '#620 shape: only the assignment is wrapped in the condition');
    my $plain = emitted(q{my @t = (1,2); print scalar(@t);});
    unlike($plain, qr/p-if/,
           '#620 shape: the UNCONDITIONAL spelling gains no p-if');
}

# ── 6. #920: THE VALUE OF AN UNTAKEN MODIFIER IS THE CONDITION'S ────────────
# perl: a sub that falls off the end returns the value of the LAST STATEMENT
# EVALUATED, and an untaken `EXPR if COND` evaluates to COND's own value —
# DEFINED, never undef.  `sub f { return $n+1 if $n > 0 }` therefore answers ""
# for a false condition, `5 if 0` answers 0, and `5 unless 1` answers 1 (the
# CONDITION, not its negation).  PCL answered undef for every spelling that
# carried a `return`, a `my` or an `our`, while the BLOCK spelling
# `if (C) { return X }` was already right — the block form has always used the
# ret-var transform and the modifier form used it only for a plain expression.
# ONE rule now (`_modifier_ret_form`), four callers.
#
# Row 9 is why this is not cosmetic: `my @l = f(-1)` is ONE element in perl and
# was ZERO in PCL, so every later element of a list built from such a call
# shifted — the #962 family, one level up.
is(run_cl(<<'PL'), "1:<><3>\n2:<1><0>\n3:<>UNDEF\n4:<0><5>\n5:<0>\n6:<0>\n7:<>\n8:<9><7>\n9:1\n10:<0><>UNDEF<0>\n",
sub d { my $v = shift; defined $v ? "<$v>" : "UNDEF" }
sub m1 { my $n = shift; return $n + 1 if $n > 0 }
sub m2 { my $n = shift; return $n + 1 unless $n > 0 }
sub m3 { my $n = shift; return if $n > 0 }
sub m4 { my $n = shift; my $x = 5 if $n }
sub m5 { my $n = shift; our $y = 5 if $n }
sub m6 { my $n = shift; my ($a,$b) = (1,2) if $n }
sub m7 { my $n = shift; if ($n > 0) { return $n + 1 } }
sub m8 { my $n = shift; return 7 if $n; 9 }
print "1:", d(m1(-1)), d(m1(2)), "\n";
print "2:", d(m2(2)),  d(m2(-1)), "\n";
print "3:", d(m3(-1)), d(m3(2)), "\n";
print "4:", d(m4(0)),  d(m4(1)), "\n";
print "5:", d(m5(0)),  "\n";
print "6:", d(m6(0)),  "\n";
print "7:", d(m7(-1)), "\n";
print "8:", d(m8(0)),  d(m8(1)), "\n";
my @l = m1(-1); print "9:", scalar(@l), "\n";
sub c1 { my $n = shift; return 9 if $n }
print "10:", d(c1(0)), d(c1("")), d(c1(undef)), d(c1("0")), "\n";
PL
   '#920: an untaken if/unless modifier yields the CONDITION, in every tail spelling');

# THE BOUNDARY, and it is where the transform must NOT change an answer: a
# modifier in STATEMENT position (its value discarded), a loop-body tail, a
# `do { }` block value, a map block, an eval block, and a nested anon sub.
# Rows 11 and 13 pass on the base tree; 12, 14 and 15 do not.
is(run_cl(<<'PL'), "11:2 4\n12:<0>\n13:3:,4,6\n14:<0>\n15:<0>\n",
sub d { my $v = shift; defined $v ? "<$v>" : "UNDEF" }
my @o; for my $i (1..5) { next if $i % 2; push @o, $i }
print "11:@o\n";
my $r = do { my $x = 5; $x = 9 if 0; };
print "12:", d($r), "\n";
my @m = map { $_ * 2 if $_ > 1 } (1,2,3);
print "13:", scalar(@m), ":", join(",", map { defined $_ ? $_ : "U" } @m), "\n";
my $e = eval { my $x = 1; return 5 if 0; };
print "14:", d($e), "\n";
sub o2 { my $f = sub { my $z = shift; return $z if $z }; return $f->(0) }
print "15:", d(o2()), "\n";
PL
   '#920 boundary: loop bodies, do-blocks, map blocks, eval and nested subs');

# THE EMISSION PROMISE: only a TAIL modifier gains the ret-var `let`.  A
# modifier in statement position keeps the bare `p-if` it has always had —
# which is what keeps the transform off every early `return … if …` in the
# MIDDLE of a sub, i.e. almost all of them, and is why the corpus moved in
# four files out of 1145.
{
    my $tail = emitted(q{sub f { my $n = shift; return 1 if $n }});
    like($tail, qr/--pcl-if-ret--/,
         '#920 shape: a TAIL `return … if …` gets the ret-var transform');
    my $mid = emitted(q{sub f { my $n = shift; return 1 if $n; 9 }});
    like($mid, qr/\(p-if \$n \(p-return 1\)\)/,
         '#920 shape: a MID-BODY `return … if …` keeps the bare p-if');
    unlike($mid, qr/--pcl-if-ret--/,
           '#920 shape: …and gains no ret-var');
}

# #6152 (s548d): a parenthesised left side in a statement MODIFIER's condition
# is a LIST assignment -- `last if ($k) = two();` gives $k the FIRST element
# and tests the RHS COUNT.  PPI labels that leading `(…)` a Structure::Condition,
# and PExpr's ()-replacement did not take it for a paren group, so the
# assignment was `$k = scalar(two())`.  Line 7 holds the shapes that must not
# move: a paren that is not an assignment, and a SCALAR assignment as the
# condition.  Expected = perl 5.40.3 (scratch/s548d/m2/row.pl); the base printed
# `1 c=1 k=7` / `2 r=7` / no `3 ran` / `4 n=1 a=7` / ...
is(run_cl(<<'PL'), "1 c=1 k=u\n2 r=u\n3 ran\n3 t=u\n4 n=1 a=u\n5 w=2 k=u\n6 s=u\n7 xyz k=7\n",
sub two { return (undef, 7) } sub oneu { return (undef) } sub sh { defined $_[0] ? $_[0] : "u" }
my ($k, $r, $t, $c, %h); for (1, 2) { $c++; last if ($k) = two(); }
print "1 c=$c k=", sh($k), "\n";
for (1) { last unless ($r) = two(); } print "2 r=", sh($r), "\n";
print "3 ran\n" if ($t) = oneu(); print "3 t=", sh($t), "\n";
my $n = 0; $n++ if ($h{a}) = two(); $n++ unless () = two(); print "4 n=$n a=", sh($h{a}), "\n";
my @q = ([undef, 7], [8], []); my $w = 0; $w++ while ($k) = @{ shift(@q) || [] }; print "5 w=$w k=", sh($k), "\n";
my $s = ''; $s .= sh($_) for ($k) = two(); print "6 s=$s\n";
my $a = 1; my $o = ''; $o .= "x" if ($a) == 1; $o .= "y" if ($a); $k = 0; $o .= "z" if $k = two(); print "7 $o k=$k\n";
PL
   '#6152: a one-variable paren list assignment as a statement modifier condition is a LIST assignment');
