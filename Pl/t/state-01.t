#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# state-01.t - Tests for state variable code generation and runtime behavior
#
# Fixes implemented (session 94):
#   1. %p-flatten-list treated nil as empty list (listp nil = T in CL)
#      → changed (listp item) to (consp item) in %p-flatten-list
#   2. p-post++ returned nil for undef box instead of 0 (Perl undef++ = 0)
#      → old = (if (null val) 0 val)
#   3. state ($t) //= 3 list form and //= operator not handled
#      → _process_state_declaration now handles PPI::Structure::List and //=
#   4. Nested state vars in bare blocks not found by _find_all_declarations
#      → now recurses into PPI::Structure::Block (except anon sub bodies)
#   5. Anon sub state rename map replaced parent renames instead of merging
#      → merge with existing renames before setting
#   6. State vars initialized to nil (not a box) caused p-pre++/p-post++ to fail
#      → initial binding changed from nil to (make-p-box nil)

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

plan tests => 40;

# ── Helpers ─────────────────────────────────────────────────────────────────

sub transpile {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return scalar `$pl2cl $pl_file 2>/dev/null`;
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = transpile($code);
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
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
    is($got, $expected, $name);
}

# ── Transpilation tests ──────────────────────────────────────────────────────

# Test 1: state var storage cell carries a unique renamed name.
# v1: outer (let (($state__f__x…)) (p-sub …)); v2 (default since s277c):
# per-sub cell $x__state__N + raw once-flag (docs/ir-spec.md §2b).  Since
# s382h the declarer is `p-defcell` — the renamed name is word-shaped, so the
# partition calls it ORDINARY like any other package global (task #289).
{
    my $cl = transpile('use feature ":5.10"; sub f { state $x = 1; $x }');
    like($cl, qr/\(p-defcell \$x__state__\d+ \(make-p-box nil\) :perl "\$x" :why :state-cell\)/,
         'state var generates a declared cell with unique name');
}

# Test 2: state var generates init guard
{
    my $cl = transpile('use feature ":5.10"; sub f { state $x = 1; $x }');
    like($cl, qr/unless.*__init/s, 'state var generates unless-init guard');
}

# Test 3: state ($t) //= expr — the defined-or on the persistent cell IS the
# once-guard (assigns only while undef), so no __init flag is emitted (s296).
{
    my $cl = transpile('use feature ":5.10"; sub f { state ($t) //= 3; $t }');
    like($cl, qr/\(p-\/\/= \$t__state__\d+ 3\)/,
         'state list form with //= applies defined-or to the persistent cell');
}

# ── Runtime tests ────────────────────────────────────────────────────────────

# Test 4: basic state var without initializer — undef, persists
test_cl('state $x without init starts as undef',
    'use feature ":5.10";
     sub f { state $x; return $x // "undef" }
     print f(), "\n";',
    "undef\n");

# Test 5: state $x++ returns 0 on first call (undef++ = 0 in Perl)
test_cl('undef state var post-increment returns 0',
    'use feature ":5.10";
     sub f { state $x; return $x++ }
     my $r = f();
     print "$r\n";',
    "0\n");

# Test 6: state var persists across calls
test_cl('state var persists across calls',
    'use feature ":5.10";
     sub f { state $x = 10; ++$x }
     print f(), "\n";
     print f(), "\n";
     print f(), "\n";',
    "11\n12\n13\n");

# Test 7: my var does not persist (reinitialized each call)
test_cl('my var does not persist across calls',
    'use feature ":5.10";
     sub f { state $s = 0; my $m = 0; return (++$s, ++$m) }
     my ($s1, $m1) = f();
     my ($s2, $m2) = f();
     print "$s1 $m1\n";
     print "$s2 $m2\n";',
    "1 1\n2 1\n");

# Test 8: full stateful with all state forms (the core state.t test)
test_cl('full stateful function',
    'use feature ":5.10";
     sub stateful {
         state $x;
         state $y = 1;
         my $z = 2;
         state ($t) //= 3;
         return ($x++, $y++, $z++, $t++);
     }
     my ($x, $y, $z, $t) = stateful();
     print "$x $y $z $t\n";
     ($x, $y, $z, $t) = stateful();
     print "$x $y $z $t\n";
     ($x, $y, $z, $t) = stateful();
     print "$x $y $z $t\n";',
    "0 1 2 3\n1 2 2 4\n2 3 2 5\n");

# Test 9: state var in nested bare block
test_cl('state var in nested bare block inside sub',
    'use feature ":5.10";
     sub nesting {
         state $foo = 10;
         my $t;
         { state $bar = 12; $t = ++$bar }
         ++$foo;
         return ($foo, $t);
     }
     my ($x, $y) = nesting();
     print "$x $y\n";
     ($x, $y) = nesting();
     print "$x $y\n";',
    "11 13\n12 14\n");

# Test 10: generator closure — each call to generator gets fresh state
test_cl('generator: each closure gets independent state',
    'use feature ":5.10";
     sub generator {
         my $outer;
         sub { ++$outer; ++state $inner }
     }
     my $f1 = generator();
     print $f1->(), "\n";
     print $f1->(), "\n";
     my $f2 = generator();
     print $f2->(), "\n";
     print $f1->(), "\n";
     print $f2->(), "\n";',
    "1\n2\n1\n3\n2\n");

# Test 11: state array
test_cl('state array persists',
    'use feature ":5.10";
     sub f { state @arr; push @arr, scalar(@arr); return scalar(@arr) }
     print f(), "\n";
     print f(), "\n";
     print f(), "\n";',
    "1\n2\n3\n");

# Test 12: state hash
test_cl('state hash persists',
    'use feature ":5.10";
     sub f { state %h; my $k = scalar(keys %h); $h{$k} = 1; return scalar(keys %h) }
     print f(), "\n";
     print f(), "\n";',
    "1\n2\n");

# Test 13: state var is undef by default
test_cl('state var is undef by default',
    'use feature ":5.10";
     sub f { state $x; return !defined($x) ? "undef" : "defined" }
     print f(), "\n";',
    "undef\n");

# Test 14: multiple state vars in same sub
test_cl('multiple state vars are independent',
    'use feature ":5.10";
     sub f {
         state $a = 1;
         state $b = 100;
         return ($a++, $b--);
     }
     my ($a, $b) = f();
     print "$a $b\n";
     ($a, $b) = f();
     print "$a $b\n";',
    "1 100\n2 99\n");

# Test 15: state var in multiple different subs are independent
test_cl('state vars in different subs are independent',
    'use feature ":5.10";
     sub fa { state $x = 0; ++$x }
     sub fb { state $x = 0; ++$x }
     print fa(), "\n";
     print fa(), "\n";
     print fb(), "\n";
     print fa(), "\n";',
    "1\n2\n1\n3\n");

# Test 16: package-level state is same as package-level my (runs once)
test_cl('package-level state acts like my',
    'use feature ":5.10";
     state $pkg_state = 42;
     print "$pkg_state\n";',
    "42\n");

# Test 17: ++state $x in expression context (no separate state statement)
test_cl('++state $x in expression context',
    'use feature ":5.10";
     sub counter { ++state $n }
     print counter(), "\n";
     print counter(), "\n";
     print counter(), "\n";',
    "1\n2\n3\n");

# Test 18: state var not reset when called from different places
test_cl('state var persists regardless of call site',
    'use feature ":5.10";
     sub inc { state $n = 0; ++$n }
     sub double { inc(); inc() }
     print inc(), "\n";    # 1
     print double(), "\n"; # 3 (calls inc twice)
     print inc(), "\n";    # 4',
    "1\n3\n4\n");

# Test 19: p-pre-- on state var
test_cl('state var with pre-decrement',
    'use feature ":5.10";
     sub f { state $x = 5; --$x }
     print f(), "\n";
     print f(), "\n";',
    "4\n3\n");

# Test 20: state var init fires only once even if state var is changed
test_cl('state init fires only once',
    'use feature ":5.10";
     sub f {
         state $x = 99;
         my $old = $x;
         $x = 0;
         return $old;
     }
     print f(), "\n";  # 99 (init fires)
     print f(), "\n";  # 0  (stays 0, init does not re-fire)
     print f(), "\n";  # 0',
    "99\n0\n0\n");

# Test 21: pre-increment state var at file scope (++ state $y)
test_cl('++ state $y at file scope increments each iteration',
    'use feature ":5.10";
     for my $i (1..3) {
         ++ state $y;
         print "$y\n";
     }',
    "1\n2\n3\n");

# Test 22: post-increment state var at file scope (state $z ++)
test_cl('state $z ++ at file scope increments each iteration',
    'use feature ":5.10";
     for my $i (1..3) {
         state $z ++;
         print "$z\n";
     }',
    "1\n2\n3\n");

# Test 23: state hash post-increment on uninitialized key returns 0 (not undef)
test_cl('state hash post-increment on uninitialized key returns 0',
    'use feature ":5.10";
     sub f { state %h; return $h{foo}++ }
     my $r1 = f();
     my $r2 = f();
     print "$r1\n";
     print "$r2\n";',
    "0\n1\n");

# Test 24: state hash with initializer
test_cl('state hash with list initializer is populated once',
    'use feature ":5.10";
     sub f {
         state %x = qw(a b c d);
         $x{foo}++;
         return join(",", map { ($_, $x{$_}) } sort keys %x);
     }
     print f(), "\n";
     print f(), "\n";',
    "a,b,c,d,foo,1\na,b,c,d,foo,2\n");

# Test 25: foreach loop variable shadows outer state rename
test_cl('foreach loop variable not confused with same-named state var',
    'use feature ":5.10";
     # state $x declared in grep block registers rename for $x
     my @items = qw(a b c);
     my @out = grep { state $x = 1 } @items;
     # foreach loop variable $x should be a fresh binding, not the state var
     my @vals;
     foreach my $x (10, 20, 30) {
         push @vals, $x;
     }
     print join(",", @vals), "\n";',
    "10,20,30\n");

# Test 26: `state $x = EXPR` as a map/grep block value yields $x's current value,
# not the init-guard result. state persists, so every iteration sees the value
# initialized on the first iteration. (state.t tests 74-75)
test_cl('state var as map/grep block value yields the variable, persists',
    'use feature ":5.10";
     my @apollo  = qw(Eagle Antares Odyssey Aquarius);
     my @result1 = map  { state $x = $_; }     @apollo;
     my @result2 = grep { state $x = /Eagle/ } @apollo;
     { local $" = ""; print "@result1\n"; print "@result2\n"; }',
    "EagleEagleEagleEagle\nEagleAntaresOdysseyAquarius\n");

# Test 27: `state $y = EXPR` as a sub implicit (tail) return yields $y's value.
test_cl('state var as implicit sub return yields the variable',
    'use feature ":5.10";
     sub g { my $v = shift; state $y = $v; }
     print g(8), g(9), "\n";',
    "88\n");

# ── s296 state-family regression tests ──────────────────────────────────────

# Test 28: per-instance state in anon subs — each `sub {…}` evaluation mints
# its own state cell (route A do-wrap), so the two closures count separately.
# Each result is copied into a `my` before the next call: `++$x` returns the
# live cell box, and holding two un-unboxed results of the same cell shows a
# separate, PRE-EXISTING aliasing bug (present on main; print $f->(), $f->()
# prints the final value twice) that is not what this test guards.
test_cl('anon-sub state is per closure instance',
    'use feature ":5.10";
     my @f;
     push @f, sub { state $x = 0; ++$x } for 1 .. 2;
     my $a = $f[0]->(); my $b = $f[0]->(); my $c = $f[1]->(); my $d = $f[0]->();
     print "$a$b$c$d\n";',
    "1213\n");

# Test 29: classic container state WITH list initializer (once-init guard).
test_cl('state @a / %h = LIST initialize once and persist',
    'use feature ":5.10";
     sub f { state @a = (1, 2); push @a, 9; return scalar(@a) }
     sub g { state %h = (a => 1); $h{ scalar(keys %h) } = 1; return scalar(keys %h) }
     print f(), f(), " ", g(), g(), "\n";',
    "34 23\n");

# Test 30: expression-position chained init `my $x = state $y = 42` — the
# init runs once; later calls read the persisted (incremented) cell.
test_cl('my $x = state $y = 42 (state.t pugnax)',
    'use feature ":5.10";
     sub pugnax { my $x = state $y = 42; $y++; $x; }
     print pugnax(), ",", pugnax(), "\n";',
    "42,43\n");

# Test 31: \state $x in expression position transpiles v2-native and the ref
# is a live SCALAR ref (ref identity across calls stays not-supported).
test_cl('\\state $x yields a usable scalar ref',
    'use feature ":5.10";
     sub r { \state $x }
     my $ref = r();
     $$ref = 7;
     print ref($ref), " $$ref\n";',
    "SCALAR 7\n");

# Test 32: `tie my $y` inside a pkg block shadowing a file lexical that IS
# referenced after the block (state.t countfetches shape): the flatten
# refusal reroutes to in-place lowering; tie-my normalization + capture
# promotion keep the tied $y visible to the sub, FETCH fires exactly once
# for the state init, and the outer $y is untouched.
test_cl('tie my $y capture promotion under flatten refusal',
    'use feature ":5.10";
     my ($w, $y) = (5, 6);
     {
         package countfetches;
         our $fetchcount = 0;
         sub TIESCALAR { bless {} }
         sub FETCH { ++$fetchcount; 18 }
         tie my $y, "countfetches";
         sub foo { state $x = $y; $x++ }
         print foo(), "\n";
         print foo(), "\n";
         print $fetchcount, "\n";
     }
     print "$y\n";',
    "18\n19\n1\n6\n");

# Test 33: \substr write-through when the operand is a STATE var (its cell
# access lowers to a multiline do-shape — the ExprToCL magic-lvalue detection
# needs /s to see it; without write-through this prints "hello").
test_cl('\\substr on a state var writes through',
    'use feature ":5.10";
     sub f { state $s = "hello"; my $r = \substr($s, 0, 1); $$r = "J"; return $s }
     print f(), "\n";',
    "Jello\n");

# Tests 34-36 (#401): the two rename REFUSALS that were obsolete.
# _rename_decl_within has been shadow-aware since #254 B-ii and region-limited
# since #296-B2 — it starts at the state declaration, leaves an inner
# re-declaration's own scope alone, and stops at a LATER declaration of the
# same name — so neither "multiple declarations" (the named-sub route) nor
# "my re-declaration of $y in scope" (the expression route) has to refuse any
# more.  Each row is the exact ordering perl was probed on.
test_cl('state var with an inner my of the same name in a nested block',
    'use feature "state"; no warnings;
     sub g { state $y = 1; { my $y = 7; print "inner=$y " } print "state=$y "; $y++ }
     g(); g(); print "\n";',
    "inner=7 state=1 inner=7 state=2 \n");

test_cl('a later my of the same name ends the state var\'s region',
    'use feature "state"; no warnings;
     for my $i (1..3) { print "v=", (state $c = 10), " " }
     my $c = "later";
     print "c=$c\n";',
    "v=10 v=10 v=10 c=later\n");

test_cl('a state decl shadows an earlier my from its own point on',
    'use feature "state"; no warnings;
     my $y = 1;
     print "before=$y ";
     print "s=", (state $y = 5), " ";
     print "after=$y\n";',
    "before=1 s=5 after=5\n");

# Test 37 (#314 F-F, s537b): a state ARRAY / HASH outside a named sub's own
# statement -- file level with a list initializer, a file-level loop (init
# ONCE), an anon sub (one cell per CLONE), a map block, a nested block of a
# named sub, a later `package` section (the #4541 rule), and a LIST
# declaration in a named sub.  The whole file refused ("non-scalar state
# declaration outside a named-sub statement").  Probed vs perl 5.40.3.
test_cl('state containers outside a named-sub statement',
    'use feature "state";
     state @arr = (1,2); push @arr, 3; print "@arr\n";
     for (1..2) { state %h; $h{$_}++; print join(",", sort keys %h), "\n" }
     for (1..3) { state @a = (1,2); push @a, $_; print scalar(@a), "\n" }
     my @f = map { sub { state @c; push @c, 1; scalar @c } } 1..2;
     print $f[0]->(), $f[0]->(), $f[1]->(), "\n";
     my @r = map { state @seen; push @seen, $_; scalar @seen } 1..3; print "@r\n";
     sub f { if (1) { state @n; push @n, $_[0]; return "@n" } }
     print f(1), "|", f(2), "\n";
     for (1..2) { state @z = (5); package Other; push @z, $_; print "$#z @z\n" }
     sub g { state ($k, @l); $k++; push @l, $k; return "$k:@l" }
     print g(), " ", g(), "\n";',
    "1 2 3\n1\n1,2\n3\n4\n5\n121\n1 2 3\n1|1 2\n1 5 1\n2 5 1 2\n1:1 2:1 2\n");

# Test 38 (#1579, s537b): a REFALIASING state declaration -- the aliasing
# assignment is the once-guarded initializer (t/op/lvref.t's shapes).  The
# scalar spelling was a SILENT wrong (`\state $s = \$y` stored the reference
# itself, `$s` printed SCALAR(0x...)); the containers refused the file.
test_cl('refaliasing a state variable aliases once',
    'use feature "state", "refaliasing"; no warnings;
     my $y = 5;
     sub g { \state $s = \$y; $s }
     print g(), " "; $y = 6; print g(), "\n";
     for (1,2) {
       \state $a = \3, \state($b) = \3, \state @x = [1..3], \state(@w) = \4 if $_ == 1;
       \state @c = [$_]; \state %h = {X => $_};
       print "$a $b @x @w $c[0] $h{X}\n" if $_ == 2;
     }',
    "5 6\n3 3 1 2 3 4 1 1\n");

# Test 39 (#314 F-F, s537b; #4821, s543h): a state CONTAINER of the source
# rewrite is reachable from a string eval by its original name -- the eval
# words that see the declaration carry its cell.  Until s543h the program
# REFUSED (`state %h rewrite (string eval names the lexical)`).
test_cl('a state container a later string eval names reads its cell',
    'use feature "state"; for (1..2) { state %h; $h{$_} = 1; print eval q{join ",", sort keys %h}, "\n" }
     for (1..2) { state @a = (7); push @a, $_; print eval q{"@a"}, "\n" }',
    "1\n1,2\n7 1\n7 1 2\n");

# Test 40 (#5507, s543ab): a `state` variable of a SIGNATURE sub has ONE name
# for the sub's own statements and for a NAMED sub nested in it.  v1 lowered
# every signature sub with a `state` (_signature_normal_plan refused the body),
# named the cell `$state__gen__calls__1` for gen's statements only, and the
# nested sub read the PACKAGE variable (the array) or a forward-declared init
# flag that was already true (the scalar: the `= 10` never ran).  Now such a
# sub is rewritten into the classic spelling under every PCL_OPT
# (_sig_classic_plan), and the classic state rename -- the one resolver -- names
# it for both.  INVERSE: base 25acbf98 printed `3 7` / `1 1 1 1 | 1 1 1 1 1 1`
# / (empty).
test_cl('a signature sub\'s state variable is the one its nested named sub reads',
    'use v5.36; no warnings;
     sub gen ($n) { state $calls = 10; sub peek { $calls } $calls += $n; peek() }
     print gen(3), " ", gen(4), "\n";
     sub seq ($n) { state @s = (1); sub nx { state $i = 0; $s[$i++] * 2 + 1 } push @s, nx() while @s < $n; "@s" }
     print seq(4), " | ", seq(6), "\n";
     sub h1 ($k) { state %seen; sub hcount { scalar(keys %seen) . "+" . ($seen{a} // 0) } $seen{$k}++; hcount() }
     print h1("a"), " ", h1("b"), " ", h1("a"), "\n";
     sub t1 ($n) { state $c = 0; sub g1 { $c } $c += $n; g1() }
     sub t2 ($n) { state $c = 0; sub g2 { $c } $c += 10 * $n; g2() }
     print t1(1), " ", t2(1), " ", t1(1), " ", t2(1), "\n";
     sub p1 ($v) { state $first = $v; sub pf { $first } pf() }
     print p1("x"), " ", p1("y"), "\n";',
    "13 17\n1 3 7 15 | 1 3 7 15 31 63\n1+1 2+1 2+2\n1 10 2 20\nx x\n");
