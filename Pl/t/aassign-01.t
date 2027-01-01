#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# aassign-01.t — AASSIGN_COMMON self-assignment regression tests
# Covers the p-array-= fix that snapshots the RHS before clearing the LHS.
# Without the fix, @a = @a clears @a and then reads from the (now empty) array.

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

plan tests => 58;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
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

# ── Self-assignment: @a = @a ──────────────────────────────────────────────────
# Without the AASSIGN_COMMON fix, p-array-= clears fill-pointer before reading,
# so @a = @a emptied the array.

test_cl('@a = @a preserves elements',
    'our @a = (1, 2, 3); @a = @a; print "@a\n";',
    "1 2 3\n");

test_cl('@a = @a with strings',
    'our @a = ("foo", "bar", "burbl", "blah"); @a = @a; print "@a\n";',
    "foo bar burbl blah\n");

# ── Embedding self: @a = (x, @a, y) ─────────────────────────────────────────
# The nested @a inside (vector x @a y) was not snapshotted before clearing.

test_cl('@a = (100, @a, 200) embeds self correctly',
    'our @a = ("bar", "burbl", "blah"); @a = (100, @a, 200); print "@a\n";',
    "100 bar burbl blah 200\n");

test_cl('@a = ("X", @a, "Y") with string context',
    'our @a = ("bar", "burbl", "blah"); @a = ("XXX", @a, "YYY"); print "@a\n";',
    "XXX bar burbl blah YYY\n");

# ── List assignment with self-reference: (undef, @a) = @a ───────────────────
# p-list-= uses %p-flatten-list which already snapshots; ensure it still works.

test_cl('(undef, @a) = @a shifts first element',
    'our @a = ("foo", "bar", "burbl", "blah"); (undef, @a) = @a; print "@a\n";',
    "bar burbl blah\n");

# ── Chained: @a = @a; then embed ─────────────────────────────────────────────

test_cl('sequential self-assigns stay consistent',
    'our @a = (1,2,3); @a = @a; @a = (0, @a); print "@a\n";',
    "0 1 2 3\n");

# ── nil (deleted element) preservation through p-array-= ─────────────────────
# The snapshot must not drop nil slots (which mark deleted elements).

test_cl('delete then @a = @a preserves deleted slot',
    'my @a = (1,2,3,4); delete $a[1]; @a = @a;
     print exists($a[1]) ? "exists" : "deleted", "\n";',
    "deleted\n");

test_cl('delete then @a = reverse @a preserves nil slot',
    'my @a = (1,2,3,4); @a = reverse @a;
     delete $a[1];
     @a = reverse @a;
     print exists($a[2]) ? "exists" : "deleted", "\n";',
    "deleted\n");

# ── our (...) = (1..N) — RHS is LIST context, so .. is a range not a flip-flop ──
# Was generating (p-flipflop-num ...) for the RHS, yielding all-empty values.

test_cl('our (...) = (1..3) is a range',
    'our ($x, $y, $z) = (1..3); print "$x $y $z\n";',
    "1 2 3\n");

# ── AASSIGN_COMMON via our: RHS snapshotted before the LHS is overwritten ──────

test_cl('our (...) self-assign snapshots RHS',
    'our ($x,$y,$z) = (1..3); our ($y,$z) = ($x,$y); print "$x $y $z\n";',
    "1 1 2\n");

# ── Logical && in list context returns the list, not a scalar ──────────────────
# `$cond && ($x,$y)` in list context must yield ($x,$y); previously forced scalar.

test_cl('&& propagates list context to its value operand',
    'our ($x,$y,$z) = (1..3); my $t = 1; (our $y, our $z) = $t && ($x,$y); print "$x $y $z\n";',
    "1 1 2\n");

# ── #570: an `undef` PLACEHOLDER in a sub's leading `my (LIST) = @_` ───────────
# The signature fast path (Parser2::_extract_params) is POSITIONAL — the Nth
# name binds @_[N-1] — and it used to build the list by GREPPING the Symbol
# tokens out of it.  An `undef` placeholder is a Word, so it vanished and every
# later name moved one slot LEFT: `my (undef, $x) = @_` bound $_[0].  Silent
# wrong, and only in that one position: the same list with any other RHS, or
# after any other statement, was already right (rows 4-6 below).  The fix makes
# _extract_params DECLINE a list that is not exactly names and commas, so the
# statement lowers through the ordinary `my (LIST) = @_` path.
# Every expected string is real perl 5.40.3's output for the same program;
# rows 1-3 print A / A/B / A on the base tree (measured before the fix).

test_cl('#570 leading undef placeholder binds $_[1]',
    'sub f { my (undef, $x) = @_; return $x }
     print f(qw(A B)), "\n";',
    "B\n");

test_cl('#570 interior + repeated placeholders',
    'sub f2 { my ($a, undef, $c) = @_; return "$a/$c" }
     sub f3 { my (undef, undef, $z) = @_; return $z }
     sub f4 { my (undef, $x, undef, $y) = @_; return "$x$y" }
     print f2(qw(A B C)), " ", f3(qw(A B C)), " ", f4(qw(A B C D)), "\n";',
    "A/C C BD\n");

test_cl('#570 the placeholder does not disturb @_ or a later write',
    'sub g { my (undef, $x) = @_; $x .= "!"; return "$x:" . scalar(@_) . ":$_[0]" }
     print g(qw(A B)), "\n";',
    "B!:2:A\n");

# The shapes that were ALREADY right and must stay right (the discriminator:
# these prove the general list-assign path handles placeholders, which is why
# declining is a correct fix rather than a workaround).

test_cl('#570 regression: no placeholder, trailing placeholder, other RHS',
    'sub h1 { my ($a, $b) = @_; return "$a-$b" }
     sub h2 { my ($p, undef) = @_; return $p }
     sub h3 { my @c = @_; my (undef, $x) = @c; return $x }
     sub h4 { my (undef, $x) = @_[0..1]; return $x }
     print h1(qw(A B)), " ", h2(qw(A B)), " ", h3(qw(A B)), " ", h4(qw(A B)), "\n";',
    "A-B A B B\n");

test_cl('#570 insignificant tokens keep the fast path (nested parens, comment)',
    'sub k1 { my (($a), $b) = @_; return "$a$b" }
     sub k2 { my ($a, # a comment
                   $b) = @_; return "$a$b" }
     sub k3 { my ($a => $b) = @_; return "$a$b" }
     sub k4 { my ($a, $b,) = @_; return "$a$b" }
     print k1(qw(A B)), " ", k2(qw(A B)), " ", k3(qw(A B)), " ", k4(qw(A B)), "\n";',
    "AB AB AB AB\n");

# The EMISSION shape: the ordinary two-name list still takes the fast path (the
# decline must not fire on it), and the placeholder list must not.
{
    my ($fh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh "sub ok1 { my (\$p, \$q) = \@_; return \$p }\n"
            . "sub no1 { my (undef, \$x) = \@_; return \$x }\n"
            . "print ok1(1,2), no1(1,2), \"\\n\";\n";
    close $fh;
    my $cl = `$pl2cl $pl 2>/dev/null`;
    like($cl, qr/p-raw-params \(\(\$p :\w[\w-]*\) \(\$q :\w[\w-]*\)\)/,
         '#570 shape: a plain name list still takes the params fast path');
    unlike($cl, qr/p-raw-params \(\(\$x :\w[\w-]*\)\)/,
           '#570 shape: a placeholder list does NOT reach p-raw-params');
}

# ── #610: `my (undef) = LIST` — a list that declares NO NAME ──────────────────
# #570's residue, and a LOUD one: `Pl::Parser2::_multi_decl` reports "no names"
# for an all-placeholder list and `_lower_block`'s
# `die "Parser2 TODO: unsupported declaration"` took the WHOLE FILE, anywhere in
# the program.  The MIXED list is fine (that is #570 above), so the refusal was
# exactly "this list declares nothing".
#
# `my (undef) = LIST` declares nothing and evaluates LIST — once, in LIST
# context — discarding it; it is perl's idiomatic "consume and ignore".  It is
# NOT the `my ()` no-op (task #227), which has no RHS to run.  Every expected
# string below is real perl 5.40.3's output for the same program.

test_cl('#610 the three repro shapes: all-placeholder my-lists',
    'sub f7 { my (undef) = @_; return defined($_[0]) ? "def" : "undef" }
     sub g7 { my (undef, undef) = @_; "g" }
     my (undef) = (1,2);
     print f7(qw(A B)), " ", g7(1,2), " ok\n";',
    "def g ok\n");

# The RHS is a real list assignment: it RUNS, exactly once, in LIST context.
test_cl('#610 the RHS is evaluated ONCE, in LIST context',
    'my $n = 0; my @seen;
     sub h7 { $n++; push @seen, (wantarray ? "LIST" : defined(wantarray) ? "SCALAR" : "VOID"); return (7,8,9) }
     my (undef) = h7();
     print "$n @seen\n";',
    "1 LIST\n");

test_cl('#610 the statement value in SCALAR context is the RHS count',
    'sub v7 { my (undef) = (10,20,30) }
     sub w7 { my (undef, undef) = @_; return scalar(@_) }
     print v7(), " ", w7(1,2,3), "\n";',
    "3 3\n");

# `my (undef)` reaches STRING EVAL too — the refusal used to escape as $@.
test_cl('#610 ... and inside a string eval',
    'my $r = eval "my (undef) = (1,2,3); q(ok)";
     print defined($r) ? $r : "ERR:$@", "\n";',
    "ok\n");

test_cl('#610 an ARRAY on the RHS is read, not consumed',
    'my @a = (1,2,3);
     my (undef) = @a;
     my %h = (a=>1);
     my (undef) = %h;
     print "@a ", join(",", map {"$_=$h{$_}"} sort keys %h), "\n";',
    "1 2 3 a=1\n");

# The inverses: the mixed list (#570), the `my ()` no-op (#227) and a
# placeholder list with NO initialiser must all be untouched.  (No
# all-placeholder decl WITH an init here — that is the positive shape above;
# this row must pass on the base tree.)
test_cl('#610 inverse: mixed list, my (), and a no-init placeholder list',
    'sub m7 { my (undef, $x) = @_; return $x }
     sub n7 { my ($y, undef) = @_; return $y }
     my (); my (undef);
     print m7(qw(A B)), " ", n7(qw(A B)), "\n";',
    "B A\n");

# ── #721: a list assignment used as a VALUE ──────────────────────────────────
# perl: SCALAR/void context → the number of RHS elements; LIST context → the
# LHS lvalues AFTER the assignment.  PCL froze the SCALAR answer for the
# DECLARATION spellings (`my (LIST) =`, `my %h =`, `our … =` all lowered their
# assignment in scalar context, so the count leaked out as a one-element list)
# and never collected the undef placeholders or the element lvalues in
# p-list-='s list-context result.  Every expected string below is perl
# 5.40.3's own output.

my $SHOW = 'sub show { my $t = shift; my @l = @_;
                       print "$t=", scalar(@l), ":", join("|", map { defined $_ ? $_ : "U" } @l), "\n" }
            ';

test_cl('#721 a declaration as a sub tail yields the LHS in list context',
    $SHOW . 'sub d1 { my ($a, $b) = (10,20,30) }
             sub d2 { my ($a, undef) = (10,20,30) }
             sub d3 { my %h = (a=>1) }
             sub d4 { our ($O1,$O2) = (40,50,60) }
             show("d1", d1()); show("d2", d2()); show("d3", d3()); show("d4", d4());
             print "s=", scalar(d1()), ",", scalar(d2()), ",", scalar(d3()), ",", scalar(d4()), "\n";',
    "d1=2:10|20\nd2=2:10|20\nd3=2:a|1\nd4=2:40|50\ns=3,3,2,3\n");

# The same statements one line down in a MULTI-statement body: the sub-body
# :void regime is active there, so the tail declaration has to restore the
# CALLER's context exactly as an ordinary tail expression statement does.
test_cl('#721 ... and under the sub-body void regime (multi-statement body)',
    $SHOW . 'sub v1 { my $p = 1; my ($a, $b) = (10,20,30) }
             sub v2 { my $p = 1; my %h = (a=>1,b=>2) }
             sub v3 { my $p = 1; our ($P1,$P2) = (7,8,9) }
             show("v1", v1()); show("v2", v2()); show("v3", v3());
             print "s=", scalar(v1()), ",", scalar(v2()), ",", scalar(v3()), "\n";',
    "v1=2:10|20\nv2=4:a|1|b|2\nv3=2:7|8\ns=3,4,3\n");

# The undef placeholder is an LVALUE that takes its slot's value, not a hole:
# it consumes a slot AND contributes it to the list-context result.
test_cl('#721 undef placeholders are collected, `()` still yields nothing',
    $SHOW . 'our ($a1,$b1,$c1);
             show("u1", ((undef) = (10,20,30)));
             show("u2", ((undef,undef) = (10,20,30)));
             show("mid", (($a1,undef,$c1) = (1,2,3,4)));
             show("trail", (($a1,$b1,undef) = (1,2)));
             show("empty", (() = (10,20,30)));
             my $n = () = (1,2,3,4); print "countof=$n\n";',
    "u1=1:10\nu2=2:10|20\nmid=3:1|2|3\ntrail=3:1|2|U\nempty=0:\ncountof=4\n");

# Element / repeat lvalues: the generic p-setf arm and p-list-x collected
# nothing, so every such LHS returned a SHORT list.
test_cl('#721 element and repeat lvalues are collected too',
    $SHOW . 'our (%h, @arr, $z1, $z2);
             show("elem", (($h{a},$h{b}) = (1,2)));
             show("aelem", (($arr[0],$arr[1]) = (3,4)));
             show("mix", (($z1,$h{c},$arr[2]) = (5,6,7)));
             show("repeat", ((($z1,$z2) x 2) = (1,2,3,4)));',
    "elem=2:1|2\naelem=2:3|4\nmix=3:5|6|7\nrepeat=4:3|4|3|4\n");

# Every other block whose value is the declaration.
test_cl('#721 do / eval / map / ternary blocks ending in a declaration',
    $SHOW . 'show("do", do { my ($a,$b) = (1,2,3) });
             show("eval", eval { my ($a,$b) = (4,5,6) });
             show("map", map { my ($p,$q) = ($_, $_*2) } (1,2));
             sub t1 { my $c = shift; $c ? (my ($a,$b) = (1,2)) : (my ($x,$y) = (3,4)) }
             show("tern1", t1(1)); show("tern0", t1(0));
             my $ds = do { my ($a,$b) = (1,2,3) }; print "do_scalar=$ds\n";',
    "do=2:1|2\neval=2:4|5\nmap=4:1|2|2|4\ntern1=2:1|2\ntern0=2:3|4\ndo_scalar=3\n");

# INVERSES — the shapes that must NOT move.  A declaration in a CONDITION or
# a non-tail statement stays in its own (boolean/void) context, and the
# container spellings answered correctly before this change.
test_cl('#721 inverse: condition heads and non-tail statements are unchanged',
    'my %h = (a=>1);
     if (my ($k,$v) = %h) { print "if=$k\n" } else { print "if=no\n" }
     if (my ($z) = ()) { print "if2=yes\n" } else { print "if2=no\n" }
     print "grep0=", scalar(grep { my ($g) = (0) } (1,2,3)), "\n";
     print "grepE=", scalar(grep { my ($g) = () } (1,2,3)), "\n";
     sub vv { my ($v1,$v2) = (1,2); return "ok" }
     print "void=", vv(), "\n";',
    "if=a\nif2=no\ngrep0=3\ngrepE=0\nvoid=ok\n");

test_cl('#721 inverse: plain and container LHS keep their answers',
    $SHOW . 'our (@A, %H, $X, $Y);
             sub c1 { @A = (1,2,3) }  sub c2 { %H = (a=>1,b=>2) }
             sub c3 { ($X,$Y) = (10,20,30) }  sub c4 { my @z = (5,6) }
             show("c1", c1()); show("c2", c2()); show("c3", c3()); show("c4", c4());
             print "s=", scalar(c1()), ",", scalar(c2()), ",", scalar(c3()), ",", scalar(c4()), "\n";',
    "c1=3:1|2|3\nc2=4:a|1|b|2\nc3=2:10|20\nc4=2:5|6\ns=3,4,3,2\n");

# The lvalues perl hands back are WRITABLE for the named-scalar targets, and
# that must survive the collect (op/hashassign.t's `$_++ foreach (…) = (…)`
# family already depends on it for the greedy-starved tail).
test_cl('#721 the collected scalar lvalues are still writable',
    'our ($w1,$w2);
     for (($w1,$w2) = (1,2)) { $_ *= 10 }
     print "$w1 $w2\n";',
    "10 20\n");

# ── #720: an lvalue SLICE whose container must be AUTOVIVIFIED ───────────────
# A slice is a SUBSCRIPTED dereference, and perl vivifies the base of one —
# `@{ $h{k} }[0,1] = (11,12)` makes $h{k} an ARRAY ref and writes through it,
# and it vivifies even in RVALUE position (`my @y = @{ $h{k} }[0,1]` leaves
# the key present, while the BARE `@{ $h{k} }` does not).  The four slice
# emitters generated their container in RVALUE context, so `p-gethash` handed
# back the throwaway box a missing key reads as, `p-cast-@` autovivified into
# THAT and the write went nowhere (silent wrong); the hash spelling DIED in
# (setf p-gethash) on :undef, because `p-cast-%` was ALSO missing the
# autovivification arm its `p-cast-@` twin has.  Expected strings are perl
# 5.40.3's.

test_cl('#720 an lvalue slice autovivifies its container element',
    'use v5.24;
     my %a1; @{ $a1{k} }[0,1] = (11,12);
     my %a2; @{ ($a2{k}) }[0,1] = (21,22);
     my @ar; @{ $ar[2] }[0,1] = (31,32);
     my %a3; @{ $a3{k} }{qw(x y)} = (1,2);
     print "a1=", join(",",@{$a1{k}}), ":", ref($a1{k}), "\n";
     print "a2=", join(",",@{$a2{k}}), ":", ref($a2{k}), "\n";
     print "ar=", join(",",@{$ar[2]}), ":", ref($ar[2]), "\n";
     print "a3=", join(",", map {"$_=$a3{k}{$_}"} sort keys %{$a3{k}}), ":", ref($a3{k}), "\n";',
    "a1=11,12:ARRAY\na2=21,22:ARRAY\nar=31,32:ARRAY\na3=x=1,y=2:HASH\n");

# The postfix spelling and a MULTI-element parenthesised base reach the same
# emitters, and a kv-slice through an element must stop leaving the key absent.
test_cl('#720 postfix, parenthesised and kv spellings agree',
    'use v5.24;
     my %p1; $p1{k}->@[0,1] = (41,42);
     my %p2; @{ (0,$p2{k}) }{qw(x y)} = (1,2);
     my %p3; my @kv = %{ $p3{k} }{"x"};
     print "p1=", join(",",@{$p1{k}}), ":", ref($p1{k}), "\n";
     print "p2=", join(",", map {"$_=$p2{k}{$_}"} sort keys %{$p2{k}}), ":", ref($p2{k}), "\n";
     print "p3=", scalar(@kv), ":", (defined $p3{k} ? ref($p3{k}) : "undef"), "\n";',
    "p1=41,42:ARRAY\np2=x=1,y=2:HASH\np3=2:HASH\n");

# INVERSE — the containers that were already right must stay right: a slice
# through a scalar holding a ref, through an UNDEF scalar (which vivifies),
# through a bare aggregate, and the element sibling `@{ $h{k} } = (…)` whose
# `@` cast has always set the lvalue context this fix gives the slices.
test_cl('#720 inverse: ref, undef-scalar, bare and whole-aggregate containers',
    'use v5.24;
     my $r = []; @{ $r }[0,1] = (51,52);
     my $u;      @{ $u }[0,1] = (61,62);
     my $hr = {}; @{ ($hr) }{qw(x y)} = (7,8);
     my @bare = (0,0,0); @bare[0,1] = (71,72);
     my %bh; @bh{qw(a b)} = (81,82);
     my %w; @{ $w{k} } = (5,6);
     print "r=", join(",",@$r), " u=", join(",",@$u), ":", ref($u), "\n";
     print "hr=", join(",", map {"$_=$hr->{$_}"} sort keys %$hr), "\n";
     print "bare=", join(",",@bare), " bh=", join(",", map {"$_=$bh{$_}"} sort keys %bh), "\n";
     print "w=", join(",",@{$w{k}}), ":", ref($w{k}), "\n";',
    "r=51,52 u=61,62:ARRAY\nhr=x=7,y=8\nbare=71,72,0 bh=a=81,b=82\nw=5,6:ARRAY\n");

# ── A SLICE inside a list-assignment LHS absorbs its width (s452 review fix) ──
# The #736 marker arm in %p-flatten-list accidentally REPLACED the cons-splice
# arm, so a spliced value group collapsed to ONE element and the slice consumed
# one RHS value instead of three (perl-tests/range.t row 4 caught it: got
# a:b:::c for a:b:c:d:e).  Differential against real perl by construction.
test_cl("LHS slice absorbs its width in a list assignment",
    'my ($a, @bcd, $e);
     ($a, @bcd[0..2], $e) = ("a","b","c","d","e");
     print join(":", $a, @bcd[0..2], $e), "\n";',
    "a:b:c:d:e\n");

# ── #891: a swap whose values are REFERENCES ─────────────────────────────────
# `($x,$y) = ($y,$x)` was CORRECT for plain scalars and SILENTLY WRONG for
# references: %p-assign-snapshot returned the LIVE box for a ref/blessed/dualvar
# payload, so store 1 read $x back AFTER store 0 had overwritten it and both
# names ended up holding $y's referent.  #423 had already found this for the
# typeglob arm; the rule is the same for every payload that travels as a box.
# Every expectation below is real perl's output (probed, perl 5.40.3).

test_cl('#891 reference swap: array, hash, blessed, 3-cycle',
    'my $x=[1,2]; my $y=[9]; ($x,$y)=($y,$x);
     my $h1={a=>1}; my $h2={b=>2,c=>3}; ($h1,$h2)=($h2,$h1);
     my $o1=bless({},"A"); my $o2=bless({},"B"); ($o1,$o2)=($o2,$o1);
     my $c1=[1]; my $c2=[2]; my $c3=[3]; ($c1,$c2,$c3)=($c3,$c1,$c2);
     print scalar(@$x), ",", scalar(@$y), "\n";
     print scalar(keys %$h1), ",", scalar(keys %$h2), "\n";
     print ref($o1), ref($o2), "\n";
     print $$c1[0], $$c2[0], $$c3[0], "\n";',
    "1,2\n2,1\nBA\n312\n");

test_cl('#891 reference swap: scalar refs, mixed ref/plain, sub params',
    'my $s1="one"; my $s2="two"; my $r1=\$s1; my $r2=\$s2; ($r1,$r2)=($r2,$r1);
     my $m=[7]; my $n="N"; ($m,$n)=($n,$m);
     sub sw { my ($u,$v)=@_; ($u,$v)=($v,$u); return "$$u[0]$$v[0]" }
     print "$$r1,$$r2\n";
     print $m, ",", ref($n), $n->[0], "\n";
     print sw([4],[6]), "\n";',
    "two,one\nN,ARRAY7\n64\n");

test_cl('#891 reference swap through element places and slices',
    'my @e=([10],[20]);    ($e[0],$e[1])=($e[1],$e[0]);
     my %hh=(a=>[1],b=>[2]); ($hh{a},$hh{b})=($hh{b},$hh{a});
     my @a=([1],[2,3]);    @a[0,1] = @a[1,0];
     my %h=(x=>[1],y=>[2,3]); @h{qw(x y)} = @h{qw(y x)};
     print $e[0][0], ",", $e[1][0], "\n";
     print $hh{a}[0], ",", $hh{b}[0], "\n";
     print scalar(@{$a[0]}), ",", scalar(@{$a[1]}), "\n";
     print scalar(@{$h{x}}), ",", scalar(@{$h{y}}), "\n";',
    "20,10\n2,1\n2,1\n2,1\n");

# INVERSE — what the fresh CONTAINER box must not disturb.  The copy carries
# the class, the glob is-ref discriminator and a dualvar's cached NV, and it
# shares the REFERENT, which is what identity (== / refaddr / "ARRAY(0x..)")
# is keyed on.  #423's glob swap must stay fixed, and refaliasing must still
# resolve to the referent BOX through the copy.
test_cl('#891 inverse: identity, class, dualvar, glob swap, refaliasing',
    'use Scalar::Util qw(refaddr);
     no warnings "experimental::refaliasing"; use feature "refaliasing";
     my $r=[1]; my ($r2)=($r);
     my $o=bless([1],"Cls"); my ($o2)=($o);
     $!=13; my ($e9)=($!);
     our @G1=(1); our @G2=(2,3);
     my $g1=\*G1; my $g2=\*G2; ($g1,$g2)=($g2,$g1);
     our $ra; my $src="S"; \$ra = \$src; $src="T";
     push @$r2, 2;
     print refaddr($r)==refaddr($r2) ? "same" : "diff", " ", "$r" eq "$r2" ? "str" : "STR", " ", scalar(@$r), "\n";
     print ref($o2), " ", ($o==$o2 ? "same" : "diff"), "\n";
     print $e9+0, "|$e9\n";
     print scalar(@{*$g1{ARRAY}}), ",", scalar(@{*$g2{ARRAY}}), "\n";
     print "$ra\n";',
    "same str 2\nCls same\n13|Permission denied\n2,1\nT\n");

# ── #910: the fast path that keeps a container box LIVE ──────────────────────
# `my ($self,$x,$r) = @_` used to copy every reference-valued RHS element into a
# fresh box up front (#891's rule, two struct allocations per OO method entry).
# It now hands the LIVE box through and applies perl's COMMONALITY test instead
# — an element that IS one of this assignment's own target boxes is snapshotted,
# nothing else is.  The test is a RUNTIME eq against the targets on purpose:
# the shapes below are exactly the ones a compile-time LHS/RHS name comparison
# would miss, because the caller's boxes arrive through @_ and the RHS form
# mentions neither target name.  Every expectation is real perl's (probed 5.40.3).

test_cl('#910 common assignment through @_ (names invisible to the RHS form)',
    'our ($p,$q); sub f { ($p,$q) = @_ }
     $p=[1]; $q=[2,2]; f($q,$p);
     sub g { my ($u,$v)=@_; ($u,$v)=($v,$u); return "$$u[0]$$v[0]" }
     my $h={k=>1}; my ($a,$b) = ($h,$h);
     my $x={a=>[5,6]}; my $y="y0"; ($x,$y) = ($x->{a}, $x);
     print scalar(@$p), ",", scalar(@$q), "\n";
     print g([4],[6]), "\n";
     print(($a == $b ? "same" : "diff"), $a->{k}, $b->{k}, "\n");
     print scalar(@$x), " ", ref($y), " ", scalar(@{$y->{a}}), "\n";',
    "2,1\n64\nsame11\n2 HASH 2\n");

test_cl('#910 inverse: a live container box must not leak into the target',
    'use Scalar::Util qw(refaddr dualvar);
     my $cv = "orig"; sub h { my ($only) = @_; $only = "changed"; } h($cv);
     my $hr = {n=>1}; sub h2 { my ($o) = @_; $o = {n=>2}; } h2($hr);
     my $o = bless [1], "Cls";
     sub k { my ($self) = @_; return (ref($self), refaddr($self)) }
     my ($cls,$ad) = k($o);
     my $d1 = dualvar(11,"eleven"); my $d2 = dualvar(22,"twenty-two");
     ($d1,$d2) = ($d2,$d1);
     my $c1 = sub { "one" }; my $c2 = sub { "two" }; ($c1,$c2) = ($c2,$c1);
     print "$cv ", $hr->{n}, "\n";
     print "$cls ", ($ad == refaddr($o) ? "same" : "diff"), "\n";
     print $d1+0, "|$d1 ", $d2+0, "|$d2\n";
     print $c1->(), $c2->(), "\n";',
    "orig 1\nCls same\n22|twenty-two 11|eleven\ntwoone\n");

# ── #923: the SIZED path of %p-flatten-list ─────────────────────────────────
# A source whose every element contributes exactly one slot has a known output
# LENGTH, so the flattener allocates its result exactly instead of growing an
# adjustable one — which also makes every read of it at the CALL sites inline.
# The classification happens in a SEPARATE PRE-SCAN, and this row is why:
# %p-assign-snapshot is not a pure read.  Deciding element by element and
# abandoning the half-filled result at the first aggregate makes the elements
# already snapshotted run their user code a second time — with that (rejected)
# form the FETCH count below reads 2, where perl's is 1 (probed 5.40.3).

test_cl('#923 a tied element FETCHes ONCE, expanding source or not',
    'package Cnt;
     sub TIESCALAR { my ($c,$v)=@_; bless {v=>$v,n=>0}, $c }
     sub FETCH { my $s=shift; $s->{n}++; $s->{v} }
     sub STORE { my ($s,$v)=@_; $s->{v}=$v }
     package main;
     my $t; my $ob = tie $t, "Cnt", 7; my @arr = (8,9);
     my ($a,$b,$c) = ($t, @arr);
     my $t2; my $ob2 = tie $t2, "Cnt", 5;
     my ($d,$e) = ($t2, 6);
     print "$a $b $c ", $ob->{n}, "\n";
     print "$d $e ", $ob2->{n}, "\n";',
    "7 8 9 1\n5 6 1\n");

# The sized path and the expanding walk must agree element for element: an
# array and a hash still flatten, an empty array still contributes nothing,
# and a string and a reference are each ONE slot although both are vectors
# underneath (a reference is a BOX around one — the walk tests the raw item).
test_cl('#923 sized path agrees with the expanding walk',
    'my @ar2 = (2,3); my %h = (k => 4);
     my ($p,$q,$r,$s,$u) = (1, @ar2, %h);
     my $ref = [10,11];
     my ($v,$w,$x) = ("str", $ref, 12);
     my @none = ();
     my ($g,$i) = (1, @none, 2);
     print "$p $q $r $s $u\n";
     print "$v ", scalar(@$w), " $x\n";
     print "$g $i\n";',
    "1 2 3 k 4\nstr 2 12\n1 2\n");

# ── #981: the destination's capacity is RESERVED from the source's length ────
# p-array-fill now reserves PLACE's capacity (via %p-fill-lower-bound) before
# its push loop, instead of letting `my @c = @src` re-discover the length one
# growth at a time.  Capacity is invisible to Perl — only the fill pointer is
# scalar(@a) — so these rows CANNOT fail on the pre-#981 tree; they are not
# inverse guards.  What they cover is the new predicate's ARMS: every kind of
# source p-array-fill can be handed must still produce exactly the elements it
# produced before, whatever bound was reserved for it.  Get the bound wrong for
# one arm and the row that arm feeds is where it shows.
test_cl('#981 reservation arms: vector / list / hash / string / nested / empty',
    'my @src = (1..6); my @c = @src;                 # vector arm
     my %h = (a => 1); my @fromh = %h;               # hash-table arm (2 x count)
     my @s = ("hello");                              # string arm: ONE slot
     my @nest = (1, (2, 3), 4);                      # recursion past the bound
     my @none = (); my @e = @none;                   # bound 0
     my @big = (1..30); @big = (7, 8);               # shrink keeps the buffer
     print "@c|", scalar(@c), "\n";
     print scalar(@fromh), "\n";
     print "@s|", scalar(@s), "\n";
     print "@nest|", scalar(@nest), "\n";
     print scalar(@e), "\n";
     print "@big|", scalar(@big), "\n";',
    "1 2 3 4 5 6|6\n2\nhello|1\n1 2 3 4|4\n0\n7 8|2\n");

# A deleted element must still copy as ONE slot holding undef — the reservation
# reaches %p-array-fill-item's `(null item)` arm, and a bound that skipped the
# nil marker would shorten the copy.  Length and values are perl's exactly.
# NOT asserted here: `exists $copy[1]`, which perl answers TRUE (copying an
# array flattens it to a list, and a hole in a list is an ordinary undef) while
# PCL propagates the hole marker and answers false.  That divergence is
# PRE-EXISTING and untouched by #981 — task #984.
test_cl('#981 a deleted element still copies as one undef slot',
    'my @d = (1,2,3); delete $d[1]; my @copy = @d;
     print scalar(@copy), " ", (defined $copy[1] ? "def" : "undef"), " ",
           (defined $copy[2] ? $copy[2] : "?"), "\n";',
    "3 undef 3\n");

# #4082 (s530b): a SLICE assignment's right side is a LIST and flattens like
# every list assignment's -- the slice arms stored an array as ONE element (its
# count) and left the rest undef.  Template::Grammar's lexer table is the
# `('X') x @n` row.  Every expected line is perl's.
test_cl('#4082 a slice assignment flattens an array / repetition on its right side',
    'my @k = qw(a b c); my @v = (1, 2); my $h = {}; my %g;
     @$h{ @k } = (@v, 3);
     print join(",", map { "$_=$h->{$_}" } sort keys %$h), "\n";
     @g{ @k } = (@v, 3);
     print join(",", map { "$_=$g{$_}" } sort keys %g), "\n";
     my $r = {}; my @n = (8, 9);
     @{$r}{ @k } = (("x") x @n, "y");
     print join(",", map { "$_=$r->{$_}" } sort keys %$r), "\n";
     my @a; my $ar = [];
     @a[0,1,2] = (@v, 3);
     @$ar[0,1,2] = (@v, 3);
     print "@a | @$ar\n";
     my %s; my %src = (p => 1);
     @s{qw(x y)} = %src;
     print "$s{x}$s{y}\n";',
    "a=1,b=2,c=3\na=1,b=2,c=3\na=x,b=x,c=y\n1 2 3 | 1 2 3\np1\n");

# #5469 (s543v): a SLICE assignment whose right side IS the target array --
# a permutation, the rotation `@a[1..$#a, 0] = @a`, through a reference to the
# same array, through a glob alias -- copies the right side first (perl's
# common-assignment rule), so no store is seen by a later read; an unrelated
# array and a slice on the right are controls (row 7); a TIED array on the
# right side is its FETCHed values, not its empty shell (row 8).  Every
# expected line is perl's.  FAILS on 38420fae.
test_cl('#5469 a slice assignment from the same array copies its right side first',
    'my @a = (1, 2, 3, 4); @a[0, 3, 1, 2] = @a; print "1 @a\n";
     my @c = (1, 2, 3); @c[2, 1, 0] = @c; print "2 @c\n";
     my @r = (1, 2, 3, 4, 5); @r[1 .. $#r, 0] = @r; print "3 @r\n";
     my $p = [1, 2, 3, 4]; my $q = $p; @$p[0, 3, 1, 2] = @$q; $p->@[1, 0] = $p->@*; print "4 @$p\n";
     our @ga = (1, 2, 3, 4); our @gb; *gb = \@ga; @ga[0, 3, 1, 2] = @gb; print "5 @ga\n";
     my @s = (qw(w x y z)); my $n = (@s[0, 3, 1, 2] = @s); print "6 @s $n\n";
     my @b = (1, 2, 3); @b[1, 2] = @b[0, 1]; my @u = (1, 2, 3); my @o = (7, 8, 9); @u[0 .. 2] = @o; print "7 @b | @u\n";
     package TA; sub TIEARRAY { bless { d => [@_[1 .. $#_]] }, $_[0] } sub FETCH { $_[0]{d}[$_[1]] }
     sub STORE { $_[0]{d}[$_[1]] = $_[2] } sub FETCHSIZE { scalar @{$_[0]{d}} }
     sub STORESIZE { $#{$_[0]{d}} = $_[1] - 1 } sub EXTEND {} sub CLEAR { @{$_[0]{d}} = () }
     package main; tie my @t, "TA", 1, 2, 3; my @d = (0, 0, 0); @d[2, 1, 0] = @t; print "8 @d\n";',
    "1 1 3 4 2\n2 3 2 1\n3 5 1 2 3 4\n4 3 1 4 2\n5 1 3 4 2\n6 w y z x 4\n7 1 1 2 | 7 8 9\n8 3 2 1\n");

# #5503 (s543aa): a list assignment's LEFT side is FLAT -- perl flattens every
# paren level before it assigns.  A nested group lowered to a nested
# `(vector …)` (or `(p-flatten-args …)` when it held an aggregate or an
# element) that p-list-= read as ONE slot: `(($p, $q), ($r, $s)) = (1..4)`
# printed "1  2 ".  The place vector is flattened where it is built
# (ExprToCL::_flat_place_vector).  Probed vs perl 5.40.3; INVERSE: both rows
# fail on 9b762281.  The second holds the breaking shapes (the swap, a nested
# RIGHT side, `my ($x) = @_`: right on both) beside two nested left sides it
# fails on (`my ($u, ($v, $w)) = f()`, `our (($o3), $o4)`).
test_cl('a nested paren group on the left of a list assignment is flattened',
    'my ($p, $q, $r, $s); (($p, $q), ($r, $s)) = (1, 2, 3, 4); print "1 $p $q $r $s\n";
     my ($u, ($v, $w)) = (5, 6, 7); my (($a1, $b1), ($a2, $b2)) = (8, 9, 10, 11); print "2 $u $v $w $a1 $b1 $a2 $b2\n";
     my ($a, @rest, $z); (($a, @rest), $z) = (1, 2, 3); print "3 $a [@rest] ", defined $z ? $z : "u", "\n";
     my ($b, $c); ((undef, $b), $c) = (4, 5, 6); my @arr = (0) x 4; my %h; (($arr[1], $h{k}), @arr[2, 3]) = (7, 8, 9, 10);
     print "4 $b $c @arr $h{k}\n";
     my ($m, $n, $o); my $cnt = (($m, $n), $o) = (1, 2, 3, 4); my $k = ((($m))) = 5; print "5 $cnt $k $m $n $o\n";',
    "1 1 2 3 4\n2 5 6 7 8 9 10 11\n3 1 [2 3] u\n4 5 6 0 7 9 10 8\n5 4 1 5 2 3\n");
test_cl('a flat list assignment and a nested right side do not move',
    'my ($x, $y) = (1, 2); (($x, $y)) = ($y, $x); ($x, $y) = (($y, $x)); my @l = ((1, 2), (3, (4, 5)));
     sub g { my ($f) = @_; $f } sub f3 { (1, 2, 3) } my ($u, ($v, $w)) = f3(); our (($o3), $o4) = (5, 6);
     print "$x $y ", scalar(@l), " ", g(9, 8), " $u$v$w $o3$o4\n";',
    "1 2 5 9 123 56\n");

# #1956: `+LHS = LIST` is `LHS = LIST` -- perl's own t/op/eval.t writes `is
# +()=eval '++', 0, ...` (the `+` keeps `is ()` from being a call).  The `+`
# made PExpr read the LHS as a SCALAR lvalue, so the RHS took scalar context
# and `+() = (7,8)` answered 8 (its last element) where perl's list assignment
# answers NOTHING in list context and the RHS COUNT in scalar context.  The
# expectation is perl 5.40.3's (~/pcl-agent-scratch/s548/s548b/m2/row.pl); the base printed
# 1[8] / 2[8|3] / 2[u|0] / 3[9|u|9] / 3[1|2|0].  The last two values of line 5
# are the neighbours that must not move: `(undef) = (7,8)` is 2 and `@r = (()
# = (7,8))` is empty.
test_cl('#1956: `+() = LIST` is a list assignment: nothing in list context, the RHS count in scalar context',
    'sub show { print scalar(@_), "[", join("|", map { $_ // "u" } @_), "]\n" } sub f { (1, 2, 3) }
     show(+() = (7,8)); my $x = +() = (7,8); my $y = +() = f(); show($x, $y);
     show(+() = eval q{die}, 0); my ($p, $q); my $c = (+($p, $q) = (7,8,9)); show($c, $p, $q);
     my @a; my $d = (+@a = (4,5)); my $e = ((undef) = (7,8)); my @r = (() = (7,8)); show($d, $e, scalar(@r));',
    "0[]\n2[2|3]\n1[0]\n3[3|7|8]\n3[2|2|0]\n");

# #6155 (s548d): an UNDEF scalar whose box holds host NIL -- a never-assigned
# `my` (here a multi-declaration, so a box), a never-assigned `our` -- is ONE
# element of a list assignment's right side.  The RHS snapshot handed raw NIL to
# the hash arm, which re-flattened it as the EMPTY LIST: `my ($class, %h) = @_`
# lost the value and shifted every pair after it.  The empty list (`@empty`,
# `()`, a sub returning `()`) must still contribute nothing; `$_[0] = 5` still
# writes the caller's never-assigned `my`.  Expected = perl 5.40.3
# (scratch/s548d/m1/row.pl); the base printed `tag=contents,z=1 n=2|2=u,a=b
# n=2|a=1,b=u n=2|2-` / `2=u,a=b n=2|a=1 n=1|a=1 n=1` / `2=u,a=b n=2|5`.
test_cl('#6155: a never-assigned scalar is one undef element of a list assignment into a hash',
    'sub hd { my $h = shift; join(",", map { "$_=" . ($h->{$_} // "u") } sort keys %$h) . " n=" . keys(%$h) }
     sub mk { my ($class, %h) = @_; hd(\%h) } sub mu { my %h; (undef, %h) = @_; hd(\%h) }
     sub mo { my (%h) = @_; hd(\%h) } sub ma { my ($c, @a) = @_; scalar(@a) . (exists $a[0] ? "e" : "-") }
     sub f { my ($tag, $contents); mk(\'C\', tag => $tag, contents => $contents, z => 1) }
     our $ov; my @empty; sub none { () } sub w { $_[0] = 5 }
     print f(), "|", mu(\'C\', a => $ov, b => 2), "|", mo(a => 1, b => $ov), "|", ma(\'C\', $ov, 2), "\n";
     my $nv; print mk(\'C\', a => $nv, b => 2), "|", mk(\'C\', @empty, (), none(), a => 1), "|", mk(\'C\', a => 1, $nv), "\n";
     my ($p, %q) = (1, a => $nv, b => 2); w($nv); print hd(\%q), "|$nv\n";',
    "contents=u,tag=u,z=1 n=3|a=u,b=2 n=2|a=1,b=u n=2|2e\na=u,b=2 n=2|a=1 n=1|=u,a=1 n=2\na=u,b=2 n=2|5\n");
# #7265 (s553h): the same scalar once it is STORED in an array.  The element is
# a box that holds nil; reading it answered raw nil, the empty list, so it
# vanished from the list and the rest shifted left (Data::OptList's
# `map { $_->[0] => $_->[1] }`: every Sub::Exporter export list without
# arguments).  Expected = perl 5.40.3; the base has
# the undef missing and the later items shifted left.
test_cl('#7265: a never-assigned scalar stored in an array element is one undef element of a list',
    'sub hd { my ($h) = @_; join(",", map { "$_=" . ($h->{$_} // "u") } sort keys %$h) }
     sub mk { my @r; for my $n ("a", "b") { my $v; if (@_ > 5) { $v = $_[0][1] } push @r, [ $n => $v ] } \@r }
     sub ret { return $_[0][0] }
     sub t { my $v; if (@_ > 5) { $v = $_[0][1] }
       my %h = map { $_->[0] => $_->[1] } @{ mk() }; print hd(\%h), "\n";
       my $r = [$v]; my $o = { l => [$v] }; my @e; $e[1] = $v;
       %h = (1, $r->[0], 2, 3); print hd(\%h); %h = (1, $o->{l}[0], 2, 3); print "|", hd(\%h);
       %h = (1, $e[1], 2, 3); print "|", hd(\%h); %h = (1, ret($r), 2, 3); print "|", hd(\%h), "\n";
       my ($p, $q, $s) = (1, $r->[0], 3); print defined $q ? 1 : 0, $s, "|", scalar(my @l = (ret($r), 5)), "|", exists $e[0] ? 1 : 0, exists $e[1] ? 1 : 0, "\n" }
     t();',
    "a=u,b=u\n1=u,2=3|1=u,2=3|1=u,2=3|1=u,2=3\n03|2|01\n");
# The PRODUCERS of such an element, why the READ answers for them: a store by
# list assignment, push, `$a[0] = $v`, splice, an alias; and a cell made by
# `\$a[1]` alone, which no store ever wrote.  Expected = perl 5.40.3.
test_cl('#7265: every way an element comes to hold no value reads as one undef element',
    'sub b { my $v; if (@_ > 5) { $v = $_[0][1] } my %m; my $sh = sub { print join(",", map { "$_=" . ($m{$_} // "u") } sort keys %m), "\n" };
       my @a = ($v); %m = (1, $a[0], 2, 3); $sh->(); my @p; push @p, $v; %m = (1, $p[0], 2, 3); $sh->();
       my @e; $e[0] = $v; %m = (1, $e[0], 2, 3); $sh->(); my @s = (1); splice(@s, 0, 1, $v); %m = (1, $s[0], 2, 3); $sh->();
       my @w = (8); $_ = $v for @w; %m = (1, $w[0], 2, 3); $sh->(); my @c; my $r = \$c[1]; %m = (1, $c[1], 2, 3); $sh->();
       my %h = (k => 1); my $q = \$h{k}; $$q = $v; %m = (1, $h{k}, 2, 3); $sh->() } b();',
    "1=u,2=3\n" x 7);

# #7320 (s554v): a bare ARRAY as a bound of a range that is assigned to that
# same array.  The segment fill of `@a = (LO .. HI)` (#1204) evaluated the bound
# before it emptied @a, but a bare `@a` evaluates to the array ITSELF, so its
# count was read from the emptied (or half-filled) array.  Expected = perl
# 5.40.3 (scratch/s554v/m2.pl); the base printed `0|0 1 .. 9|0 99|0 0|1 1 2 3 5`
# and a string range before `0 .. @a` counted its own elements.
test_cl('#7320: a bare array as a range bound is its count BEFORE the assignment empties it',
    'my @a = (5,6,7); @a = (0 .. @a); print "@a|"; @a = (5,6,7); @a = (@a .. 9); print "@a|";
     @a = (5,6,7); @a = (0 .. @a, 99); print "@a|"; our @g = (1,2,3); @g = (0 .. @g); print "@g|";
     @a = (5,6,7); @a = (1, @a .. 5, @a); print "@a\n"; @a = ("a","b"); @a = ("a" .. "c", 0 .. @a); print "@a|";
     my @b = (1,2); @a = (5,6,7); @a = (@b ... @a); print "@a|"; { local @g = (0 .. @g); print "@g\n"; }
     @a = (5,6,7); push @a, 0 .. @a; print "@a|"; my $x; @a = (5,6,7); ($x, @a) = (0 .. @a); print "$x,@a|";
     @a = (5,6,7); @a = (0 .. @a) x 2; print "@a|"; my %h = (a => 1, b => 1); %h = map { $_ => 1 } 0 .. keys %h; print join(",", sort keys %h), "\n";',
    "0 1 2 3|3 4 5 6 7 8 9|0 1 2 3 99|0 1 2 3|1 3 4 5 5 6 7\na b c 0 1 2|2 3|0 1 2 3 4\n"
    . "5 6 7 0 1 2 3|0,1 2 3|0 1 2 3 0 1 2 3|0,1,2\n");

# A TIED scalar whose FETCH answers a reference, in a list assignment whose
# target is boxed (s555ae): the count was stored.  Expected = perl 5.40.3;
# INVERSE (ad1f49361): `3 1`.
test_cl('a FETCHed array / hash reference stays a reference through `my ($x) = ($tied)`',
    '{ package Baz; sub FETCH { $_[0]{v} } sub STORE { $_[0]{v} = $_[1] } sub TIESCALAR { bless {}, "Baz" } }
     tie my $q, "Baz"; $q = [1, 2, 3]; my ($g) = ($q); my $r = \$g; print ref $$r, " $g->[2] "; $q = { a => 5 }; ($g) = ($q); print ref $g, " $g->{a}\n";',
    "ARRAY 3 HASH 5\n");

# #1206 (s557aa): a SLICE assignment is a list assignment, so its VALUE is the
# right side's element COUNT in scalar context (in hand, as a sub's last
# statement, `return`, an arm, `do`, `eval`, a `$` prototype slot -- WWW::PGXN's
# _merge_meta), where the source list itself came back: ARRAY(0x1), or a list
# SPREAD over the arguments.  Row 6 is the plain statement (right before too).
# Every expected line is perl 5.40.3's.  Both rows FAIL on ad8bb3013.
test_cl('#1206 a slice assignment in scalar context is the count of its right side',
    'sub d { join ",", map { defined $_ ? $_ : "u" } @_ } sub one($;$) { scalar(@_) . ":" . d(@_) } sub none { return }
     my (%h, $n); my @a = (0) x 4; my $r = {}; my @k = qw(a b c); my @s = (7, 8, 9);
     $n = (@a[1 .. 3] = (7, 8, 9)); print "1 $n "; $n = (@h{qw(a b)} = @s); print "$n "; $n = (@$r{@k} = (1, 2)); print "$n\n";
     sub m1 { my $m = { a => 1, b => 2, c => 3 }; @{ $_[0] }{ keys %$m } = values %$m } print "2 ", one(m1({}), "t"), " ", one((@a[0, 1] = @s), "t"), "\n";
     sub m2 { if ($_[0]) { @h{qw(a b)} = @s } } sub m3 { return @h{@k} = (1) } sub m4 { $_[0] ? @a[0, 1] = @s : 0 }
     print "3 ", d(scalar(m2(1)), scalar(m3()), scalar(m4(1)), scalar(do { @h{@k} = @s[0, 1] }), scalar(eval { @h{@k} = (1 .. 5) })), "\n";
     print "4 ", ((@h{@k} = none()) ? "T" : "F"), ((@h{@k} = (0)) ? "T" : "F"), " ", (@a[0, 1] = @s) + 1, " n" . (@a[0, 1] = (4) x 6), "\n";
     my $t = 1; $n = (($t ? @a[0, 1] : @h{qw(a b)}) = @s); print "5 $n "; $n = (@a[0, 1] = "xy" =~ /(.)(.)/); print "$n @a[0, 1]\n";
     @h{@k} = (1, 2, 3); @a[0, 1] = (5, 6); print "6 ", d(@h{@k}, @a), "\n";',
    "1 3 3 2\n2 2:3,t 2:3,t\n3 3,1,3,2,5\n4 FT 4 n6\n5 3 2 x y\n6 1,2,3,5,6,8,9\n");
# ... and in LIST context the assigned LVALUES: as many as the slice has,
# written through by foreach, an argument, an outer assignment and
# `chomp` (#7097); the subscripts run once.
test_cl('#1206 a slice assignment in list context is the slice, as lvalues',
    'sub d { scalar(@_) . "[" . join(",", map { defined $_ ? $_ : "u" } @_) . "]" } sub inc { $_++ for @_ }
     my %h; our @a = (0) x 3; my @k = qw(a b c); my $c = 0; sub ix { $c++; (0, 1) }
     my @r = (@h{qw(a b)} = (1, 2, 3)); print "1 ", d(@r); @r = (@h{@k} = (1)); print " ", d(@r); @r = (@a[0, 1] = ()); print " ", d(@r), "\n";
     $_++ for (@a[0, 1] = (1, 2)); print "2 ", d(@a); $_ .= "z" for (@h{@k} = (1, 2, 3)); print " ", d(@h{@k}); inc(@h{qw(a b)} = (5, 6)); print " ", d(@h{@k}), "\n";
     sub tl { @h{qw(a b)} = (7, 8, 9) } print "3 ", d(tl()), " ", d((@a[0, 1] = (7, 8, 9))[-1]), " ", d(map { $_ * 2 } (@a[0, 1] = (1, 2, 3))), "\n";
     print "4 "; (@a[0, 1] = (1, 2)) = (3, 4); print d(@a), "\n";
     @r = (@a[ix()] = (8, 9)); print "5 $c ", d(@r); my (@e, %f); @r = (@f{@e} = (1, 2)); print " ", d(@r, %f), "\n";
     my $n = chomp(@f{qw(a b)} = ("p\n", "q\n")); print "6 $n ", d(@f{qw(a b)}), "\n";',
    "1 2[1,2] 3[1,u,u] 2[u,u]\n2 3[2,3,0] 3[1z,2z,3z] 3[6,7,3z]\n3 2[7,8] 1[8] 2[2,4]\n4 3[3,4,0]\n5 1 2[8,9] 0[]\n6 2 2[p,q]\n");
