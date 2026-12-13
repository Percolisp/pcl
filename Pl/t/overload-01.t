#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# overload-01.t — use overload operator overloading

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

plan tests => 64;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    my $got = run_cl($code);
    is($got, $expected, $name);
}


# ── Stringify overload '""' ───────────────────────────────────────────────

test_cl('stringify overload ""',
    'package MyStr;
     use overload q("") => \&str;
     sub new { bless { s => $_[1] }, $_[0] }
     sub str { "<<" . $_[0]->{s} . ">>" }
     package main;
     my $o = MyStr->new("hello");
     print $o, "\n";',
    "<<hello>>\n");

# ── Single-line use overload (regression: was parsing OK) ────────────────

test_cl('single-line use overload',
    'package MyS;
     use overload q("") => sub { "X" };
     sub new { bless {}, $_[0] }
     package main;
     my $o = MyS->new;
     print $o, "\n";',
    "X\n");

# ── Multi-line use overload (was crashing with "=> is unbound") ──────────

test_cl('multi-line use overload',
    'package MyNum;
     use overload
       "+"  => \&add,
       "0+" => \&numify,
       q("") => \&stringify,
       "<=>" => \&spaceship;
     sub new { bless { val => $_[1] }, $_[0] }
     sub add { MyNum->new($_[0]->{val} + $_[1]->{val}) }
     sub numify { $_[0]->{val} }
     sub stringify { "MyNum(" . $_[0]->{val} . ")" }
     sub spaceship { $_[0]->{val} <=> $_[1]->{val} }
     package main;
     my $a = MyNum->new(3);
     my $b = MyNum->new(5);
     print $a + $b, "\n";',
    "MyNum(8)\n");

# ── Numify overload '0+' ─────────────────────────────────────────────────
# A class with `0+' and `""' and NO fallback: numification runs `0+' (printf
# %d), but `$o + 1' has no `+' and nothing to autogenerate it from, so perl
# DIES `Operation "+": no method found' (s543af, #960; this row asserted 15).

test_cl('numify overload 0+',
    'package MyN;
     use overload "0+" => \&num, q("") => \&str;
     sub new { bless { n => $_[1] }, $_[0] }
     sub num { $_[0]->{n} * 2 }
     sub str { "MyN=" . $_[0]->{n} }
     package main;
     my $o = MyN->new(7);
     printf "%d %s\n", $o, "$o";
     print eval { $o + 1 } // (split /,/, $@)[0], "\n";',
    "14 MyN=7\nOperation \"+\": no method found\n");

# ── Bool overload ─────────────────────────────────────────────────────────

test_cl('bool overload',
    'package MyBool;
     use overload "bool" => \&as_bool, q("") => \&str;
     sub new { bless { v => $_[1] }, $_[0] }
     sub as_bool { $_[0]->{v} > 0 }
     sub str { "MB(" . $_[0]->{v} . ")" }
     package main;
     my $t = MyBool->new(5);
     my $f = MyBool->new(-1);
     print $t ? "yes" : "no", "\n";
     print $f ? "yes" : "no", "\n";',
    "yes\nno\n");

# ── Arithmetic operators ──────────────────────────────────────────────────

test_cl('subtraction overload -',
    'package MyInt;
     use overload "-" => \&sub_, q("") => \&str;
     sub new { bless { v => $_[1] }, $_[0] }
     sub sub_ {
       my ($a, $b, $r) = @_;
       $r ? MyInt->new($b - $a->{v}) : MyInt->new($a->{v} - $b)
     }
     sub str { $_[0]->{v} }
     package main;
     my $a = MyInt->new(10);
     print $a - 3, "\n";',
    "7\n");

test_cl('multiplication overload *',
    'package MyMul;
     use overload "*" => sub { MyMul->new($_[0]->{v} * $_[1]) }, q("") => sub { $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     my $o = MyMul->new(6);
     print $o * 7, "\n";',
    "42\n");

test_cl('negation overload neg',
    'package MyNeg;
     use overload "neg" => sub { MyNeg->new(-$_[0]->{v}) }, q("") => sub { $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     my $o = MyNeg->new(5);
     print -$o, "\n";',
    "-5\n");

# ── Comparison overload ───────────────────────────────────────────────────

test_cl('spaceship overload <=>',
    'package MyCmp;
     use overload "<=>" => \&cmp_, q("") => sub { $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     sub cmp_ { $_[2] ? $_[1] <=> $_[0]->{v} : $_[0]->{v} <=> $_[1] }
     package main;
     my @objs = map { MyCmp->new($_) } (3, 1, 4, 1, 5, 9);
     my @sorted = sort { $a <=> $b } @objs;
     print join(" ", @sorted), "\n";',
    "1 1 3 4 5 9\n");

# `==' with only conversions and no fallback: perl DIES (s543af, #960; this
# row asserted eq / ne).
test_cl('numeric eq overload ==',
    'package MyEq;
     use overload "0+" => sub { $_[0]->{v} }, q("") => sub { $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     my $a = MyEq->new(5);
     print(("$a" eq "5" ? "eq" : "ne"), " ", sprintf("%d", $a), "\n");
     print eval { $a == 5 ? "eq" : "ne" } // (split /,/, $@)[0], "\n";',
    "eq 5\nOperation \"==\": no method found\n");

# ── String comparison overload ────────────────────────────────────────────

test_cl('cmp overload for string sort',
    'package MyWord;
     use overload "cmp" => \&mycmp, q("") => \&str;
     sub new { bless { w => $_[1] }, $_[0] }
     sub str { $_[0]->{w} }
     sub mycmp {
       my ($self, $other, $rev) = @_;
       my $sw = $self->{w};
       my $ow = ref($other) eq "MyWord" ? $other->{w} : $other;
       $rev ? $ow cmp $sw : $sw cmp $ow
     }
     package main;
     my @objs = map { MyWord->new($_) } qw(banana apple cherry);
     my @sorted = sort { $a cmp $b } @objs;
     print join(" ", @sorted), "\n";',
    "apple banana cherry\n");

# ── Concatenation overload '.' ────────────────────────────────────────────

test_cl('concatenation overload .',
    'package MyCat;
     use overload "." => \&concat, q("") => sub { $_[0]->{s} };
     sub new { bless { s => $_[1] }, $_[0] }
     sub concat {
       my ($a, $b, $r) = @_;
       $r ? MyCat->new($b . $a->{s}) : MyCat->new($a->{s} . $b)
     }
     package main;
     my $o = MyCat->new("world");
     print "hello " . $o, "\n";',
    "hello world\n");

# ── Fallback via 0+ / <=> ─────────────────────────────────────────────────

# ...and `<' / `>' the same: without `<=>' and without `fallback => 1' perl
# does NOT compare through `0+'; it dies (s543af, #960; this row asserted
# less / more).
test_cl('fallback numeric comparison via 0+',
    'package MyFB;
     use overload "0+" => sub { $_[0]->{n} }, q("") => sub { $_[0]->{n} };
     sub new { bless { n => $_[1] }, $_[0] }
     package main;
     my $a = MyFB->new(3);
     my $b = MyFB->new(7);
     print eval { $a < $b ? "less" : "not less" } // (split /,/, $@)[0], "\n";
     print eval { $b > $a ? "more" : "not more" } // (split /,/, $@)[0], "\n";',
    "Operation \"<\": no method found\nOperation \">\": no method found\n");

# ── overload::StrVal bypasses stringify ───────────────────────────────────

test_cl('overload::StrVal bypasses stringify overload',
    'package MyV;
     use overload q("") => sub { "OVERLOADED" };
     sub new { bless {}, $_[0] }
     package main;
     my $o = MyV->new;
     my $s = overload::StrVal($o);
     print(($s =~ /^MyV=HASH/ ? "ok" : "bad: $s"), "\n");',
    "ok\n");

# ── overload::Overloaded query ────────────────────────────────────────────

test_cl('overload::Overloaded returns true for overloaded object',
    'package MyOL;
     use overload q("") => sub { "X" };
     sub new { bless {}, $_[0] }
     package main;
     my $o = MyOL->new;
     print(overload::Overloaded($o) ? "yes" : "no", "\n");
     my $plain = bless {}, "PlainClass";
     print(overload::Overloaded($plain) ? "yes" : "no", "\n");',
    "yes\nno\n");

# ── Inheritance: subclass inherits parent overloads ───────────────────────

test_cl('subclass inherits stringify overload',
    'package Base;
     use overload q("") => sub { "Base:" . $_[0]->{x} };
     sub new { bless { x => $_[1] }, $_[0] }
     package Child;
     our @ISA = ("Base");
     sub new { bless { x => $_[1] }, $_[0] }
     package main;
     my $c = Child->new(42);
     print $c, "\n";',
    "Base:42\n");

# ── Anonymous sub handler (inline) ───────────────────────────────────────

test_cl('anonymous sub as overload handler',
    'package MyAnon;
     use overload q("") => sub { "anon:" . $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     my $o = MyAnon->new(99);
     print $o, "\n";',
    "anon:99\n");

# ── String eq overload ────────────────────────────────────────────────────

test_cl('string eq via cmp overload',
    'package MyStr2;
     use overload "cmp" => sub { $_[0]->{s} cmp $_[1] }, q("") => sub { $_[0]->{s} };
     sub new { bless { s => $_[1] }, $_[0] }
     package main;
     my $a = MyStr2->new("foo");
     print(($a eq "foo" ? "eq" : "ne"), "\n");
     print(($a eq "bar" ? "eq" : "ne"), "\n");',
    "eq\nne\n");

# ── Division overload / ───────────────────────────────────────────────────

test_cl('division overload /',
    'package MyDiv;
     use overload "/" => sub { $_[2] ? $_[1] / $_[0]->{v} : $_[0]->{v} / $_[1] },
                  q("") => sub { $_[0]->{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     my $o = MyDiv->new(10);
     print $o / 2, "\n";',
    "5\n");

# ── "$obj" interpolation must STRINGIFY (fire the "" overload) ─────────────
# Regression: single-variable interpolation "$x" used to return the bare
# variable, dropping the stringify coercion.  For an overloaded object, $x="$x"
# then left $x an object, so a later overloaded cmp/<=> re-dispatched forever
# (BINDING-STACK-EXHAUSTED).  This mirrors the version.pm vcmp idiom.
test_cl('"$obj" interpolation fires "" overload (version-style cmp, no recursion)',
    'package Ver;
     use overload q("") => \&str, "cmp" => \&vcmp, "<=>" => \&vcmp, fallback => 1;
     sub new { bless { s => $_[1] }, $_[0] }
     sub str { $_[0]->{s} }
     sub vcmp { my ($a,$b,$sw)=@_; $a="$a"; $b=ref($b)?"$b":$b; ($a,$b)=($b,$a) if $sw; return $a cmp $b; }
     package main;
     my $a = Ver->new("1.2.3");
     my $b = Ver->new("2.0.0");
     print(($a <=> $b), "\n");
     print(($a < $b ? "less" : "ge"), "\n");',
    "-1\nless\n");

# A reference interpolated as a single part stringifies to ARRAY(0x..), not the
# bare ref.
test_cl('"$ref" interpolation stringifies a reference',
    'my $r = [1, 2];
     my $s = "$r";
     print(($s =~ /^ARRAY\(0x[0-9a-f]+\)$/ ? "ok" : "bad:$s"), "\n");',
    "ok\n");

# ── #119: s///, tr/// match against the OVERLOADED string, not the raw ─────
# print form.  do-regex-subst / do-tr used (to-string (unbox box)), which
# skipped box-sv's "" dispatch, so an overloaded object matched against
# "HASH(0x...)" and every substitution silently failed.
test_cl('s/// and tr/// on an overloaded object use the "" overload (#119)',
    'package Str;
     use overload q("") => sub { "hello world" }, fallback => 1;
     package main;
     my $o = bless {}, "Str";
     print(($o =~ s/world/perl/r), "\n");
     my $t = bless {}, "Str";
     print(($t =~ tr/lo/LO/r), "\n");
     my $u = bless {}, "Str";
     print(($u =~ tr/l//), "\n");',
    "hello perl\nheLLO wOrLd\n3\n");

# ── #402: interpolation concat consults the "." overload ([perl #124160]) ──
# perl spells "a $o b" as chained '.', so a '.' handler participates and the
# result need not be a string; a SINGLE "$o" piece is stringification only.
test_cl('interpolation dispatches "." overload; one piece stringifies (#402)',
    'package Keep;
     use overload "." => sub { $_[0] }, fallback => 1;
     package main;
     my $k = bless [], "Keep";
     my $cat = "a $k b";
     print(ref($cat), "\n");
     package Dot;
     use overload "." => sub { my ($s, $x, $r) = @_; $r ? "$x<D" : "D>$x" },
                  q("") => sub { "DSTR" }, fallback => 1;
     package main;
     my $d = bless [], "Dot";
     print("$d", "\n");
     print("a $d b", "\n");',
    "Keep\nDSTR\na <D b\n");

# ── #972 part 2: the BITWISE family dispatches like every other operator ──
# `p-bit-and/or/xor', `p-<<'/`p->>' and the string twins used to coerce with
# to-number / p-string-bit-op and never ask, so `bless([],"Baz") | "x"' gave
# the object's ADDRESS (perl-tests/bop.t 464).  perl overloads all ten keys;
# every expectation below is perl 5.40.3's own answer.
test_cl('bitwise & | ^ << >> ~ dispatch use overload (#972)',
    'package Baz;
     use overload
       q/|/  => sub { "OR" },  q/&/ => sub { "AND" }, q/^/ => sub { "XOR" },
       q/<</ => sub { "SHL" }, q(>>) => sub { "SHR" }, q/~/ => sub { "NOT" },
       q("") => sub { "BAZ" }, q(0+) => sub { 42 };
     sub new { bless [], shift }
     package main;
     my $o = Baz->new;
     print $o | "x", "\n";
     print "x" | $o, "\n";
     print $o & "x", "\n";
     print $o ^ "x", "\n";
     print $o << 2, "\n";
     print $o >> 2, "\n";
     print ~$o, "\n";
     my $c = $o; $c |= "z"; print $c, "\n";
     my $d = "z"; $d |= $o; print $d, "\n";',
    "OR\nOR\nAND\nXOR\nSHL\nSHR\nNOT\nOR\nOR\n");

# The SWAPPED flag reaches a bitwise handler like any other binary op, and
# perl's third argument is the EMPTY STRING (defined) when NOT swapped —
# `undef' is perl's third state and means "called as a mutator", which PCL
# never produces.  PCL passed undef for both.
test_cl('overload handler third argument is "" / 1, both DEFINED (#972)',
    'package Sw;
     use overload q/|/ => sub { "sw=" . (defined $_[2] ? ($_[2] eq "" ? "E" : $_[2]) : "U") },
                  q/+/ => sub { "sw=" . (defined $_[2] ? ($_[2] eq "" ? "E" : $_[2]) : "U") };
     sub new { bless [], shift }
     package main;
     my $o = Sw->new;
     print $o | 1, "\n";
     print 1 | $o, "\n";
     print $o + 1, "\n";
     print 1 + $o, "\n";',
    "sw=E\nsw=1\nsw=E\nsw=1\n");

# `<<=' / `>>=' used to spell a SECOND copy of the shift with no clamp, so
# `$z <<= 70' answered 5902958103587056517120 where perl (and `5 << 70')
# answer 0.  They delegate to p-<< / p->> now — one reading.
test_cl('<<= and >>= clamp like << and >> (#972)',
    'my $z = 5; $z <<= 70; print $z, "\n";
     my $y = 5; $y >>= 70; print $y, "\n";
     my $w = 5; $w <<= 3;  print $w, "\n";
     my $v = 40; $v >>= 3; print $v, "\n";',
    "0\n0\n40\n5\n");

# ── #972 part 1: `nomethod' ────────────────────────────────────────────────
# perl consults it at exactly the point where no handler and no autogeneration
# apply, with a FOURTH argument naming the operator.  PCL ignored the key.
test_cl('nomethod is consulted with the operator as a fourth argument (#972)',
    'package NM;
     use overload q(0+) => sub { 7 }, q("") => sub { "NM" },
       nomethod => sub { "N[" . $_[3] . "]" };
     sub new { bless [], shift }
     package main;
     my $x = NM->new;
     print $x + 2, "\n";
     print $x - 2, "\n";
     print $x | 2, "\n";
     print $x <=> 2, "\n";
     print $x == 2, "\n";
     print $x eq "q", "\n";
     print -$x, "\n";
     print ~$x, "\n";
     print 2 - $x, "\n";',
    "N[+]\nN[-]\nN[|]\nN[<=>]\nN[==]\nN[eq]\nN[neg]\nN[~]\nN[-]\n");

# NEGATIVES for the same class: `.' and `x' are AUTOGENERATED from `""', so
# nomethod must NOT intercept them, and `bool' / `""' / `int' come from the
# conversions.  A refusal that read the key would also have to stop killing
# `$x++' — #934's death fired there and perl merely calls nomethod and leaves
# the object alone (its return value is DISCARDED for ++/--).
test_cl('nomethod is NOT reached where perl autogenerates (#972)',
    'package NM2;
     use overload q(0+) => sub { 7 }, q("") => sub { "NM" },
       nomethod => sub { "N[" . $_[3] . "]" };
     # bless {} deliberately: `$aryref x 2` is list repetition in PCL today
     # and loses the reference, blessed or not — a pre-existing bug of its own
     # (filed), and this row is about nomethod, not about that.
     sub new { bless {}, shift }
     package main;
     my $x = NM2->new;
     print $x . "z", "\n";
     print $x x 2, "\n";
     print(($x ? "T" : "F"), "\n");
     print "$x", "\n";
     print int($x), "\n";
     my $y = NM2->new; $y++;
     print ref($y), " $y\n";',
    "NMz\nNMNM\nT\nNM\n7\nNM2 NM\n");

# A class whose ONLY key is nomethod gets it for the conversions too.
test_cl('nomethod answers the conversion operators (#972)',
    'package NMO;
     use overload nomethod => sub { "N[" . $_[3] . "]" };
     sub new { bless [], shift }
     package main;
     my $x = NMO->new;
     print "$x", "\n";
     print $x + 2, "\n";',
    "N[\"\"]\nN[+]\n");

# ── #972 part 3: the CONVERSION derivations ───────────────────────────────
# perl derives each of `""' / `0+' / `bool' from the other two, in a fixed
# order (Perl_amagic_call): "" <- 0+ <- bool, 0+ <- "" <- bool,
# bool <- 0+ <- "".  PCL asked p-find-overload for the key and nothing else,
# so a `0+'-only class stringified to N0=HASH(0x1).
test_cl('"" is derived from 0+, then from bool (#972)',
    'package N0; use overload q(0+) => sub { 42 }; sub new { bless {}, shift }
     package B0; use overload q(bool) => sub { 1 }; sub new { bless {}, shift }
     package NB; use overload q(0+) => sub { 0 }, q(bool) => sub { 1 };
     sub new { bless {}, shift }
     package main;
     my $n = N0->new;
     print "$n\n";
     print $n . "z", "\n";
     print $n x 2, "\n";
     print length($n), "\n";
     print lc($n), "\n";
     printf("%s|%d\n", $n, $n);
     print "", B0->new, "\n";
     print "", NB->new, "\n";',
    "42\n42z\n4242\n2\n42\n42|42\n1\n0\n");

test_cl('0+ is derived from "", then from bool (#972)',
    'package S1; use overload q("") => sub { "17abc" }, fallback => 1;
     sub new { bless {}, shift }
     package B1; use overload q(bool) => sub { 1 }, fallback => 1;
     sub new { bless {}, shift }
     package main;
     no warnings;
     print int(S1->new), "\n";
     print S1->new + 0, "\n";
     print B1->new + 0, "\n";',
    "17\n17\n1\n");

# The scary half, and it IS perl: an object is no longer unconditionally TRUE.
# `0+' wins over `""' here (a class with 0+ => 0 and "" => "yes" is FALSE).
test_cl('bool is derived from 0+, then from "" (#972)',
    'package SF; use overload q("") => sub { "0" },   fallback => 1; sub new { bless {}, shift }
     package NF; use overload q(0+) => sub { 0 },     fallback => 1; sub new { bless {}, shift }
     package NS; use overload q(0+) => sub { 0 }, q("") => sub { "yes" };
     sub new { bless {}, shift }
     package OB; use overload q(bool) => sub { 1 }, q(0+) => sub { 0 };
     sub new { bless {}, shift }
     package main;
     print((SF->new ? "T" : "F"), "\n");
     print((NF->new ? "T" : "F"), "\n");
     print((NS->new ? "T" : "F"), "\n");
     print((OB->new ? "T" : "F"), "\n");
     print(((bless {}, "Plain") ? "T" : "F"), "\n");',
    "F\nF\nF\nT\nT\n");

# `fallback => 0' forbids the derivation outright: perl dies -- `.' (its
# concatenation is not delegated under fallback 0) and the string conversion
# itself (s543af, #960; this row asserted PCL's old address form) -- and a
# class that overloads NOTHING relevant keeps the address form.
test_cl('fallback => 0 forbids the conversion derivation (#972)',
    'package N2; use overload q(0+) => sub { 42 }, fallback => 0;
     sub new { bless {}, shift }
     package OP; use overload q(+) => sub { "P" }, fallback => 1;
     sub new { bless {}, shift }
     package main;
     print eval { ("" . N2->new) =~ /^N2=HASH/ ? "ADDR" : "DERIVED" } // (split /,/, $@)[0], "\n";
     print eval { "@{[ N2->new ]}" } // (split / at /, $@)[0], "\n";
     print(((""  . OP->new) =~ /^OP=HASH/ ? "ADDR" : "DERIVED"), "\n");',
    "Operation \".\": no method found\nOperation \"\"\"\": no method found, argument in overloaded package N2\nADDR\n");

# A comparison handler's RETURN VALUE is the operator's value — perl does not
# truthify it.  PCL wrapped every arm in p-true-p + p-bool and handed back 1.
# The DERIVED arm still computes a boolean, because there perl is the one
# comparing `<=>' / `cmp''s -1/0/1 against 0.
test_cl('a comparison handler returns its own value, not 1 (#972)',
    'package OE;
     use overload q(eq) => sub { "XYZ" }, q(==) => sub { "PQR" },
                  q(lt) => sub { "LLL" }, q(<)  => sub { "SSS" },
                  q("") => sub { "OE" },  q(0+) => sub { 3 };
     sub new { bless {}, shift }
     package VC;
     use overload q(cmp) => sub { 0 }, q(<=>) => sub { 0 },
                  q("") => sub { "VC" }, q(0+) => sub { 3 };
     sub new { bless {}, shift }
     package main;
     my $x = OE->new;
     print $x eq "q", "\n";
     print $x == 2, "\n";
     print $x lt "q", "\n";
     print $x < 2, "\n";
     my $y = VC->new;
     print $y eq "q", "\n";
     print(($y ne "q" ? "T" : "F"), "\n");
     print $y == 2, "\n";',
    "XYZ\nPQR\nLLL\nSSS\n1\nF\n1\n");

# ── #1021: sort's DEFAULT comparator IS the `cmp` operator ────────────────
# perldoc -f sort: "sorts in standard string comparison order".  p-sort's
# no-comparator arm compared the STRINGIFICATIONS instead, so a class whose
# `cmp` disagrees with its `""` sorted the wrong way round — and silently,
# because a `cmp` that AGREES comes out right by accident.  The explicit
# `{ $a cmp $b }` block was right all along, and the fix routes the default
# through the SAME function (p-str-cmp), so the two cannot give two answers.
#
# The rows that must NOT move are the point of the second half: plain strings
# and numbers keep the raw string compare (the overload question is asked
# ONCE per sort, not per comparison), a class with only `""` sorts by its
# string, and a handler given as a METHOD NAME is called like any other.
# Every expectation is the live perl 5.40.3 answer, call counts included.
test_cl('sort default comparator uses an overloaded cmp (#1021)',
    'package OV;
     use overload q(cmp) => sub { my ($s,$o,$sw)=@_;
                                  my $r = $o->{val} <=> $s->{val};
                                  $sw ? -$r : $r },
                  q("")  => sub { $_[0]{val} };
     sub new { bless { val => $_[1] }, $_[0] }
     package SO;
     use overload q("") => sub { "s" . $_[0]{v} }, fallback => 1;
     sub new { bless { v => $_[1] }, $_[0] }
     package MN;
     use overload q(cmp) => "mycmp", q("") => sub { $_[0]{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     sub mycmp { my ($s,$o,$sw)=@_; my $r = ("" . $o) cmp ("" . $s);
                 $sw ? -$r : $r }
     package CT;
     use overload q(cmp) => sub { $main::nc++; my ($s,$o,$sw)=@_;
                                  my $r = $s->{v} cmp $o->{v}; $sw ? -$r : $r },
                  q("")  => sub { $main::ns++; $_[0]{v} };
     sub new { bless { v => $_[1] }, $_[0] }
     package main;
     our ($nc, $ns) = (0, 0);
     sub p { my ($l, @v) = @_; print $l, join(",", @v), "\n" }
     my @o = map { OV->new($_) } (1, 2, 3);
     p("default:  ", sort @o);
     p("explicit: ", sort { $a cmp $b } @o);
     my @s = map { SO->new($_) } (3, 1, 2);
     p("onlystr:  ", sort @s);
     my @m = map { MN->new($_) } ("a", "b", "c");
     p("methname: ", sort @m);
     p("plain:    ", sort qw(pear Apple banana));
     p("nums:     ", sort (10, 9, 100, 1));
     my @mixed = ("b", OV->new(5), "a");
     p("mixed:    ", sort @mixed);
     my @c = (CT->new("b"), CT->new("a"));
     my @sorted = sort @c;
     print "calls:    cmp=$nc str=$ns\n";',
    "default:  3,2,1\nexplicit: 3,2,1\nonlystr:  s1,s2,s3\n"
  . "methname: c,b,a\nplain:    Apple,banana,pear\nnums:     1,10,100,9\n"
  . "mixed:    5,a,b\ncalls:    cmp=1 str=0\n");

# ── #1001 half (a) + #1005's `x` half: the four compound ops that reached NO
# overload dispatch, and the non-compound `x` that never asked either ──────
# `*=` `%=` `.=` `x=` INLINED their arithmetic instead of delegating to the
# base operator that owns the dispatch, so a class with a `*` handler answered
# 126 (42*3) where perl calls the handler; `x` had no dispatch in EITHER form.
# The `.`/`x` pair is :AUTOGENERATED from `""` in perl, which is why the S1
# rows (a class with only `""`) must NOT move — that answer was already right.
# Every expectation is the live perl 5.40.3 answer.
test_cl('#1001(a)+#1005: *= %= .= x= and x dispatch use overload',
    'package B1;
     use overload q(*) => sub { "MUL" }, q(%) => sub { "MOD" },
                  q(.) => sub { "CAT" }, q(x) => sub { "REP" },
                  q(0+) => sub { 42 },   q("") => sub { "B1" };
     sub new { bless {}, shift }
     package S1;
     use overload q("") => sub { "s" }, fallback => 1;
     sub new { bless {}, shift }
     package main;
     my $a = B1->new; $a *= 3; print "$a\n";
     my $b = B1->new; $b %= 3; print "$b\n";
     my $c = B1->new; $c .= 3; print "$c\n";
     my $d = B1->new; $d x= 3; print "$d\n";
     print B1->new * 3, "\n";
     print B1->new % 3, "\n";
     print B1->new . 3, "\n";
     print B1->new x 3, "\n";
     print 3 x B1->new, "\n";
     my $e = S1->new; $e x= 3; print "$e\n";
     my $f = S1->new; $f .= 3; print "$f\n";
     print S1->new x 2, "\n";',
    "MUL\nMOD\nCAT\nREP\nMUL\nMOD\nCAT\nREP\nREP\nsss\ns3\nss\n");

# The negative half, and the SECOND bug the same copy carried: `x=`'s inlined
# body was `(apply #'concatenate 'string (make-list N …))`, the very spelling
# task #880 removed from `p-str-x` because it passes N ARGUMENTS to
# CONCATENATE — so `$s x= 200000` exhausted SBCL's control stack while
# `$s = $s x 200000` was fine.  `x=` delegates to `p-str-x` now, which also
# gets it the zero/negative/float/array-in-scalar rules from one place.
test_cl('#1001(a): the plain compound paths are untouched, and x= stops blowing the stack',
    'my $n = 7;    $n *= 6;      print "$n\n";
     my $m = 17;   $m %= 5;      print "$m\n";
     my $s = "a";  $s .= "b";    print "$s\n";
     my $r = "ab"; $r x= 3;      print "$r\n";
     my $z = "ab"; $z x= 0;      print "[$z]\n";
     my $y = "ab"; $y x= -2;     print "[$y]\n";
     my $w = "ab"; $w x= 2.7;    print "$w\n";
     my $v = "a";  $v x= 200000; print length($v), "\n";
     my @a = (1,2,3); my $u = @a; $u x= 2; print "$u\n";',
    "42\n2\nab\nababab\n[]\n[]\nabab\n200000\n33\n");

# ── #1005: the math family and `!` dispatch `use overload` ────────────────
# `abs sqrt cos sin exp log atan2 !` were the operators perl overloads that
# PCL never asked about: `abs $x` answered the `0+` number and the rest the
# coerced float.  THREE different fall-throughs, which is why one "just add
# the lookup" pass would have been wrong:
#   * `sqrt cos sin exp log atan2` have NO autogeneration -> `nomethod`;
#   * `!` IS autogenerated (from `bool`, which PCL already answered right
#     through p-true-p's conversion chain), so `nomethod` must NOT see it and
#     only the class's OWN `!` handler was missing;
#   * `abs` autogenerates from `<` and `-` — NOT from `0+` — so a class with
#     those two and no `abs` answers an OBJECT (the AB row).
# `int` is deliberately not here: perl autogenerates it from `0+` and PCL's
# numification already IS that answer.
# Every expectation is the live perl 5.40.3 answer.
test_cl('#1005: own abs/sqrt/cos/sin/exp/log/atan2/! handlers are called',
    'package OW;
     use overload q(abs) => sub { "A" }, q(sqrt) => sub { "Q" },
                  q(cos) => sub { "C" }, q(sin)  => sub { "I" },
                  q(exp) => sub { "E" }, q(log)  => sub { "L" },
                  q(atan2) => sub { "T" }, q(!)  => sub { "B" },
                  q(0+)  => sub { 7 },   q("")   => sub { "OW" };
     sub new { bless {}, shift }
     package main;
     my $o = OW->new;
     print abs $o, "\n"; print sqrt $o, "\n"; print cos $o, "\n";
     print sin $o, "\n"; print exp $o, "\n";  print log $o, "\n";
     print atan2($o, 2), "\n"; print !$o, "\n";',
    "A\nQ\nC\nI\nE\nL\nT\nB\n");

test_cl('#1005: with no handler they reach nomethod (and ! and int do NOT)',
    'package NM;
     use overload q(0+) => sub { 7 }, q("") => sub { "NM" },
                  nomethod => sub { "NM[$_[3]]" };
     sub new { bless {}, shift }
     package main;
     my $x = NM->new;
     print abs $x, "\n"; print sqrt $x, "\n"; print cos $x, "\n";
     print sin $x, "\n"; print exp $x, "\n";  print log $x, "\n";
     print atan2($x, 2), "\n";
     print((!$x ? "T" : "F"), "\n");
     print int $x, "\n";
     print $x . "z", "\n";',
    "NM[abs]\nNM[sqrt]\nNM[cos]\nNM[sin]\nNM[exp]\nNM[log]\nNM[atan2]\nF\n7\nNMz\n");

# `abs`'s autogeneration and `!`'s, each from its own source, and the plain
# paths beside them.  AB's `<` answers FALSE for `$ab < 0`, so perl's
# `$x < 0 ? -$x : $x` hands back the OBJECT and stringifies it — the `0+`
# answer PCL used to give (0 here) is not perl's.
test_cl('#1005: abs autogenerates from < and -, ! from bool, plain paths intact',
    'package AB;
     use overload q(<) => sub { my ($s,$o,$sw)=@_; $sw ? 1 : 0 },
                  q(-) => sub { "AB-MINUS" }, q("") => sub { "AB" };
     sub new { bless {}, shift }
     package BL;
     use overload q(bool) => sub { 0 }, q("") => sub { "BL" };
     sub new { bless {}, shift }
     package main;
     print abs(AB->new), "\n";
     print((!BL->new ? "T" : "F"), "\n");
     print abs(-7), " ", abs(7), " ", abs(-7.5), "\n";
     printf "%.4f %.4f %.4f\n", sqrt(9), cos(0), sin(0);
     printf "%.4f %.4f %.4f\n", exp(1), log(1), atan2(1, 1);
     print((!0 ? "T" : "F"), (!1 ? "T" : "F"), (!"" ? "T" : "F"), "\n");
     print((not 0), "|", (not 1), "|\n");',
    "AB\nT\n7 7 7.5\n3.0000 1.0000 0.0000\n2.7183 0.0000 0.7854\nTFT\n1||\n");

# ── #1507: `use overload` is a BEGIN — the handler table is in force for the
# whole file, wherever the pragma sits ────────────────────────────────────────
#
# perl's `use` runs at COMPILE time, so a class written in a block at the END
# of the file has its handlers installed before the first run-time statement.
# PCL emitted `(p-register-overloads …)` at the statement's RUN position, and
# since the phase model (s436) every section's compile phase runs before every
# section's run phase — so such a block had its `sub new` visible to earlier
# code (perl-correct) while its `""` handler was installed after that code had
# already run.  The two halves of one `use` disagreed.  The registration is now
# a compile-phase member, interleaved with the sub definitions by source
# position, exactly where a BEGIN block written in its place would run.
# Every expected value below is real perl 5.40.3's (probed s473w).

test_cl('#1507: an overloaded class declared BELOW its first use is in force',
    'use List::Util qw(max min);
     my ($one,$two,$thr) = (Foo->new(1), Foo->new(2), Foo->new(3));
     print max($one,$two,$thr), "\n";
     print min($one,$two,$thr), "\n";
     { package Foo;
       use overload q("") => sub { ${$_[0]} }, q(0+) => sub { ${$_[0]} },
                    q(>)  => sub { ${$_[0]} > ${$_[1]} }, fallback => 1;
       sub new { my $c = shift; my $v = shift; bless \$v, $c } }',
    "3\n1\n");

test_cl('#1507: two classes below, a handler naming a sub defined later, StrVal, Overloaded',
    'print "1a:", A->new(3), " 1b:", B->new(4), "\n";
     print "2:", C->new(9), "\n";
     my $a = A->new(5);
     print "3:", (overload::StrVal($a) =~ /^A=SCALAR\(0x[0-9a-f]+\)$/ ? "raw" : "OVERLOADED"), "\n";
     print "4:", (overload::Overloaded($a) ? "yes" : "no"), "\n";
     { package A;
       use overload q("") => sub { "A<".${$_[0]}.">" }, fallback => 1;
       sub new { my ($c,$v)=@_; bless \$v, $c } }
     { package B;
       use overload q("") => sub { "B<".${$_[0]}.">" }, q(0+) => sub { ${$_[0]} }, fallback => 1;
       sub new { my ($c,$v)=@_; bless \$v, $c } }
     { package C;
       use overload q("") => \&Cstr, fallback => 1;
       sub new { my ($c,$v)=@_; bless \$v, $c } }
     sub C::Cstr { "C<".${$_[0]}.">" }',
    "1a:A<3> 1b:B<4>\n2:C<9>\n3:raw\n4:yes\n");

# THE HAZARD the ruling names (s433, "whole compile phase or nothing"): a
# handler that closes over a lexical is now COMPILED above that lexical's
# assignment.  perl has the same two answers and they differ — a FILE lexical
# assigned before the first use is seen with its value; a lexical declared
# inside the class's own block is still undef when code above the block runs,
# because `my $tag = "T"` is a RUN-time assignment.  PCL agrees with perl on
# both (the warning perl prints for the undef is absent — a separate gap).
test_cl('#1507: a handler closing over a FILE lexical sees its value',
    'my $sep = "-";
     print Foo->new(5), "\n";
     { package Foo;
       use overload q("") => sub { join $sep, "a", ${$_[0]} }, fallback => 1;
       sub new { my ($c,$v)=@_; bless \$v, $c } }
     print Foo->new(7), "\n";',
    "a-5\na-7\n");

test_cl('#1507: a handler closing over the BLOCK lexical sees undef before its assignment, as perl does',
    'print Foo->new(5), "\n";
     { package Foo;
       my $tag = "T";
       use overload q("") => sub { $tag . ${$_[0]} }, fallback => 1;
       sub new { my ($c,$v)=@_; bless \$v, $c }
       sub tag { $tag } }
     print Foo->new(7), "\n";
     print Foo->tag, "\n";',
    "5\nT7\nT\n");

# A NO-REGRESSION row, not an inverse-verified one: this shape already worked
# on `0ece3088` (measured), and it is here because the eval route buckets the
# statement differently and must keep working.
test_cl('#1507: `use overload` inside a string eval still registers',
    'eval q{ package E;
             use overload q("") => sub { "E<".${$_[0]}.">" }, fallback => 1;
             sub new { my ($c,$v)=@_; bless \$v, $c }
             1; } or die "eval failed: $@";
     print "1:", E->new(2), "\n";',
    "1:E<2>\n");

# ── #1914: the overload:: INTROSPECTION family ─────────────────────────────
# `overload::Method($obj_or_class, $op)` is the standard way to ask "can this
# object do OP" — Test::Builder's _unoverload, Type::Tiny, Data::Printer and
# JSON::PP all call it — and PCL had no such sub at all: the call died
# "Undefined subroutine &OVERLOAD::Method called".  `overload::Overloaded`
# existed but answered 0 for the CLASS-NAME spelling, including for a class
# that plainly overloads.
#
# ONE resolver, shared with the operator dispatch (the direct table entry then
# %p-find-overload-mro); the invocant is resolved by %pcl-invocant-class, the
# same one p-method-call / p-can / p-isa share.  `fallback` is deliberately NOT
# a handler here — perl answers undef for it too (probed), and `nomethod` IS an
# ordinary key.  The #1915 fallback-die is a DIFFERENT open bug and is not
# touched.
#
# THE SHARP ONE: a by-NAME handler ('+' => 'add') is perl's `shift->can($name)`
# — the method resolved through the INVOCANT'S OWN MRO at LOOKUP time, so a
# subclass that overrides `add` gets ITS OWN.  The row below builds exactly
# that three-level hierarchy.
{
    my $prog = <<'PL';
use strict; use warnings;
package P;
use overload '+' => 'add', '""' => sub { "P" }, 'nomethod' => sub { "NM" },
             'fallback' => 1;
sub new { bless {}, shift }
sub add { "added" }
package C;  our @ISA = ('P');
package D;  our @ISA = ('C');  sub add { "D-added" }
package Plain; sub new { bless {}, shift }
package main;
my $p = P->new; my $c = C->new; my $d = D->new; my $pl = Plain->new;
sub d { my $v = shift; return defined $v ? "def" : "undef" }
sub rf { my $v = shift; return defined $v ? (ref($v) || "notref[$v]") : "undef" }
print "O1 ", (overload::Overloaded($p) ? 1 : 0), (overload::Overloaded($c) ? 1 : 0),
             (overload::Overloaded($pl) ? 1 : 0), "\n";
print "O2 ", (overload::Overloaded("P") ? 1 : 0), (overload::Overloaded("C") ? 1 : 0),
             (overload::Overloaded("D") ? 1 : 0), (overload::Overloaded("Plain") ? 1 : 0),
             (overload::Overloaded("No::Such::Class1914") ? 1 : 0), "\n";
print "O3 ", d(scalar overload::Overloaded("Plain")), " ",
             d(scalar overload::Overloaded($pl)), "\n";
print "O4 ", (overload::Overloaded([]) ? 1 : 0), (overload::Overloaded("") ? 1 : 0), "\n";
print "M1 ", rf(overload::Method($p, '+')), " ", overload::Method($p, '+')->($p, 1, ''), "\n";
print "M2 ", rf(overload::Method($p, '""')), " ", overload::Method($p, '""')->($p), "\n";
print "M3 ", rf(overload::Method($c, '""')), " ", overload::Method($c, '""')->($c), "\n";
print "M4 ", rf(overload::Method($c, '+')),  " ", overload::Method($c, '+')->($c, 1, ''), "\n";
print "M5 ", rf(overload::Method($d, '+')),  " ", overload::Method($d, '+')->($d, 1, ''), "\n";
print "M6 ", d(overload::Method($p, '-')), " ", d(overload::Method($pl, '+')), "\n";
print "M7 ", rf(overload::Method("P", '+')), " ", rf(overload::Method("C", '""')), " ",
             d(overload::Method("Plain", '+')), " ", d(overload::Method("No::Such1914", '+')), "\n";
print "M8 ", rf(overload::Method($p, 'nomethod')), "\n";
print "M9 ", d(overload::Method($p, 'fallback')), "\n";
print "M10 ", d(overload::Method([], '+')), " ", d(overload::Method(undef, '+')), " ",
              d(overload::Method("", '+')), "\n";
print "S1 ", (overload::StrVal($p) =~ /^P=HASH\(0x[0-9a-f]+\)$/ ? "strval" : "bad"), "\n";
print "U1 ", (overload::Method($p, '""') ? "stringifiable" : "no"), " ",
             (overload::Method($pl, '""') ? "stringifiable" : "no"), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw'); print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want,
       '#1914: overload::Method and Overloaded — own / inherited / by-name resolved through the MRO / absent / class-name string / nomethod / fallback (perl oracle)');
}

{
    # #3395 + #3396 (s518e, Type-Tiny): a `&{}` overload makes an OBJECT
    # callable (`$obj->(...)`, `&$obj(...)`), and an overload installed by
    # writing perl's own stash entries -- `*{"P::(OP"} = sub {...}`, the
    # `((` / `()` markers and the fallback in `${"P::()"}`, which is what
    # overload.pm's import does and what Type::Tiny's _install_overloads does
    # by hand -- overloads exactly like `use overload`.
    my $prog = <<'PL';
package C; use overload q(&{}) => sub { my $s = shift; sub { "called $s->{n} @_" } },
  q("") => sub { "C(" . $_[0]{n} . ")" }, fallback => 1;
sub new { bless { n => $_[1] }, $_[0] }
package G;
sub new { bless { n => $_[1] }, $_[0] }
BEGIN {
  no strict 'refs';
  *{'G::(('} = sub { };
  *{'G::()'} = sub { };
  *{'G::()'} = do { my $x = 1; \$x };
  *{'G::(""'} = sub { "G<" . $_[0]{n} . ">" };
  *{'G::(&{}'} = sub { my $s = shift; sub { "G-called $s->{n} @_" } };
  *{'G::(=='} = sub { $_[0]{n} == (ref $_[1] ? $_[1]{n} : $_[1]) };
}
package main;
my $c = C->new(5); my $g = G->new(7);
print "$c | ", $c->(1, 2), " | ", &$c(3), "\n";
print "$g | ", $g->(4), " | ", &$g(5), " | ", ($g == 7 ? "eq" : "ne"), " | ", ($g eq "G<7>" ? "streq" : "strne"), "\n";
my $h = {}; print eval { $h->(); 1 } ? "lived\n" : "died: " . ($@ =~ /^(Not a CODE reference)/)[0] . "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw'); print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want,
       '#3395 #3396: a &{} overload makes an object callable; overloads written as stash entries (overload.pm\'s own form) work like use overload (perl oracle)');
}

{
    # #4305 (s536b, Mojo-DOM58 t/dom.t): the DEREFERENCE overloads `@{}` /
    # `%{}` are asked on every array / hash dereference of an object blessed
    # into the class -- a blessed SCALAR ref (Mojo::DOM58's shape), a hash
    # object overloading `@{}` (its handler's own `$_[0]->{list}` is native),
    # an ARRAY object overloading `@{}` (the handler wins over the referent),
    # inherited through @ISA, a handler answering its own object (native, the
    # recursion-safe spelling), a chain of overloaded objects, writes /
    # exists / delete / keys through the handler's hash, and a handler that
    # answers a non-reference dies perl's way.
    my $prog = <<'PL';
package Obj;
use overload '@{}' => sub { $_[0]->kids }, '%{}' => sub { {a=>7} }, '""' => sub { "OBJ" }, fallback => 1;
sub new { my ($c) = @_; my $s = \my $x; bless $s, $c }
sub kids { ['k0', 'k1'] }
package AObj; use overload '@{}' => sub { ['h0','h1','h2'] }, fallback => 1;
sub new { bless [9], shift }
package HObj; use overload '@{}' => sub { $_[0]->{list} }, fallback => 1;
sub new { bless { list => [1,2,3] }, shift }
package SelfA; our $n = 0; use overload '@{}' => sub { $n++; $_[0] }, fallback => 1;
sub new { bless [5,6], shift }
package Kid; our @ISA = ('HObj');
package Bad; use overload '@{}' => sub { 5 }, fallback => 1;
sub new { my $x; bless \$x, shift }
package Chain2; use overload '@{}' => sub { ['c2'] }, fallback => 1;
sub new { my $x; bless \$x, shift }
package Chain1; use overload '@{}' => sub { Chain2->new }, fallback => 1;
sub new { my $x; bless \$x, shift }
package HW; my %store = (a => 1);
use overload '%{}' => sub { \%store }, fallback => 1;
sub new { my $x; bless \$x, shift }
package main;
my $o = Obj->new;
print "A $o->[0] $$o[1] ", scalar(@$o), " $#$o $o->{a} [@$o] [@$o[0,1]] [", join(",", keys %$o), "] $o\n";
my @m = map { "<$_>" } @$o; print "B @m\n";
my $a = AObj->new; my $h = HObj->new; my $s = SelfA->new; my $k = Kid->new;
print "C $a->[0] ", scalar(@$a), " | $h->[1] ", scalar(@$h), " $h->{list}[2] | $s->[1] ", scalar(@$s), " n=$SelfA::n | $k->[0]\n";
push @$h, 4; $h->[0] = 'z'; print "D ", scalar(@{$h->{list}}), " $h->{list}[0]\n";
print "E ", eval { my $z = Bad->new->[0]; 1 } ? "lived" : ($@ =~ /^(Overloaded dereference did not return a reference)/)[0], "\n";
print "F ", Chain1->new->[0], "\n";
my $w = HW->new; $w->{b} = 3; my $ex = (exists $w->{a} ? 1 : 0) . (exists $w->{zz} ? 1 : 0);
delete $w->{a}; print "G $store{b} $ex ", join(",", sort keys %store), " ", join(",", sort keys %$w), "\n";
my $p = {q => 1}; my $pa = [7]; print "H $p->{q} $pa->[0] ", ref($w), "\n";
my @el = ($a); my %he = (o => $a, h => $w); my $re = [$a];
print "I $el[0][0] ${$el[0]}[0] $he{o}->[0] ", scalar(@{$he{o}}), " $re->[0][1] $he{h}{b}\n";
sub args { join ",", @_ } print "J ", args($re->[0][2], $he{h}{b}, $el[0]->[1]), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw'); print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want,
       '#4305: the @{} / %{} dereference overloads are asked on every array / hash dereference of an object (perl oracle)');
}

{
    # #3413 (s520a): a filename builtin takes its operand's `""` overload, as
    # the filetests do (#1031) -- unlink, chmod, chown, utime, truncate,
    # stat and a 3-arg open used the payload's raw text
    # ("P=SCALAR(0x...)"); Path::Tiny's `1 while unlink $file` deleted
    # nothing.  A BLESSED scalar ref is a PATH to open, never a memory
    # target; a plain \$s still is one.
    my $prog = <<'PL';
package P; use overload '""' => sub { ${$_[0]} }, fallback => 1;
sub new { my ($c, $s) = @_; bless \$s, $c }
package main;
my $d = "/tmp/pcl-overload01-3413-$$"; mkdir P->new($d) or die "mkdir: $!";
sub o { P->new("$d/$_[0]") }
my @r;
open my $fh, '>', o("f1") or die "open: $!"; print $fh "xyz"; close $fh;
push @r, "open:" . (-e "$d/f1" ? 1 : 0);
push @r, "chmod:" . chmod(0600, o("f1")) . sprintf("%o", (stat "$d/f1")[2] & 07777);
push @r, "utime:" . utime(1000, 2000, o("f1")) . (stat "$d/f1")[9];
push @r, "chown:" . chown($<, $(+0, o("f1"));
push @r, "stat:" . scalar(my @s = stat(o("f1")));
push @r, "truncate:" . (truncate(o("f1"), 1) ? 1 : 0) . (-s "$d/f1");
push @r, "rename:" . rename(o("f1"), o("f2")) . " link:" . link(o("f2"), o("f3"));
my $n = 0; $n++ while unlink o("f3"); push @r, "unlink:$n" . (-e "$d/f3" ? 1 : 0);
my $buf = ""; open my $m, '>', \$buf or die; print $m "mem"; close $m; push @r, "mem:$buf";
push @r, "unlink2:" . unlink(o("f2")) . " rmdir:" . (rmdir(P->new($d)) ? 1 : 0);
print join(" ", @r), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw'); print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want,
       '#3413: unlink / chmod / chown / utime / truncate / stat / rename / link / open take a path object\'s "" overload (perl oracle)');
}

{
    # #135 (s536a, Role-Tiny overload.t): `use overload` WRITES THE STASH as
    # overload.pm does -- `(OP` code entries, a method-name handler as
    # \&overload::nil + the name in ${"P::(OP"}, the `((` / `()` markers and the
    # fallback in ${"P::()"}; overload::unimport deletes its entry.  Code that
    # composes a role copies those entries (code first, then
    # `*$glob = \${ \*{"R::(OP"} }`, a GLOB reference) and the copy overloads; a
    # class's own entries are visible, so a composer skips them.  The last line:
    # `*y = $r` with $r holding \$s aliases $s, and \$g with $g a glob is a GLOB
    # reference (one reading, %p-glob-rhs-inner).
    my $prog = <<'PL';
package R;
sub as_string { "welp" }
sub as_num { 219 }
use overload '""' => \&as_string, '0+' => 'as_num', bool => sub(){0}, fallback => 1;
package C; sub new { bless {}, shift }
package C2; use overload '""' => sub { "c2" }; sub new { bless {}, shift }
package R3; use overload '""' => sub { "r3" }, '+' => sub { 1 }; BEGIN { overload->unimport('+') }
package main;
no strict 'refs';
my @ks = sort grep /^\(/, keys %{"R::"};
print "R: @ks | () = ${'R::()'} | (0+ = ${'R::(0+'} | nil: ",
  (\&{"R::(0+"} == \&overload::nil ? 1 : 0), " ", (defined &overload::nil ? 1 : 0), "\n";
print "R3: ", join(" ", sort grep /^\(/, keys %{"R3::"}), "\n";
my %have = map { $_ => 1 } keys %{"C2::"};
for my $i (@ks) {
  my $code = \&{"R::$i"};
  for my $to ('C', ($have{$i} ? () : 'C2')) {
    my $glob = \*{"${to}::$i"};
    *$glob = $code;
    next unless $code == \&overload::nil;
    my $ov = ${ \*{"R::$i"} };
    *$glob = \$ov;
  }
}
*C::as_num = \&R::as_num;
*C2::as_num = \&R::as_num;
my ($o, $o2) = (C->new, C2->new);
print "C: $o ", sprintf("%d", $o), " ", ($o ? "t" : "f"), " | C2: $o2 ", sprintf("%d", $o2), "\n";
print "C2 has: ", join(" ", sort grep /^\(/, keys %{"C2::"}), "\n";
my $s = "sv"; my $r = \$s; *D::w = $r; $D::w = "via-alias";
my $g = *R::as_string; my $gr = \$g; *E::x = $gr;
print "s=$s E::x=", E::x(), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    binmode($fh, ':raw'); print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want,
       '#135: use overload writes perl\'s stash entries; a role-style copy of them (code, then the method-name scalar through a glob ref) overloads the target; *y = $r aliases (perl oracle)');
}

# #1003 (closed s543c; fixed by an unknown earlier change, verified on
# 7ea827a6): the SAME overloaded object interpolated twice ADJACENTLY gave one
# copy ("$a$a" -> AB where perl gives ABAB); two distinct objects and a
# separated pair were already right.
{
    my $prog = <<'PL';
package S1; use overload q("") => sub { "AB" }; sub new { bless {}, shift }
package main;
my $a = S1->new; my $b = S1->new;
print "$a$b|$a $a|$a$a|$a$a$a\n";
my $s = "x"; my @l = (1); print "$s$s$s|$l[0]$l[0]\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want, '#1003: the same overloaded object interpolated twice adjacently stringifies twice (perl oracle)');
}

# #5465 (s543t): an overload HANDLER runs in SCALAR context whatever the
# operator's surroundings -- perl's amagic_call is G_SCALAR.  PCL's context is
# the dynamic *wantarray*, so a handler answering by `wantarray' (Math::BigInt's
# `/' returns quotient AND remainder in list context) leaked a list into a list
# assignment, a sub's tail called in list context, a `map' body -- even under a
# scalar assignment inside that body.  A handler whose last statement is an
# array or a hash answers its count.  A METHOD call keeps the caller's context.
{
    my $prog = <<'PL';
package Num;
use overload
  '/' => sub { wantarray ? ("L1", "L2") : "scalar" },
  '*' => sub { my @l = (1, 2, 3); @l },
  '-' => sub { return reverse("ab", "cd") },
  'neg' => sub { wantarray ? "negL" : "negS" };
sub new { bless {}, shift }
sub div { wantarray ? "mL" : "mS" }
package main;
my $x = Num->new;
my @r = ($x / 2);                      print scalar(@r), " [@r]\n";
sub tail { my $v = shift; $v / 2 }
my @t = tail($x);                      print scalar(@t), " [@t]\n";
my @m = map { my $q; $q = $x / 7; $q } 1, 2;  print "[@m]\n";
my $n = 0; $n++ for $x / 2;            print "$n\n";
my @s = (scalar($x / 2));              print "[@s]\n";
my @a = ($x * 1, $x - 1, -$x);         print "[@a]\n";
my @mc = $x->div(2);                   print "[@mc]\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want, '#5465: an overload handler runs in scalar context in a list assignment, a sub tail, a map body, a for list; an array-valued handler answers its count; a method call keeps list context (perl oracle)');
}

# #5468 (s543t): a bare ARRAY / HASH operand of an operator whose other
# operand is overloaded reaches the handler as its SCALAR value (the count),
# not flattened into @_ (which made it the first element and shifted the
# swapped flag); a REFERENCE operand stays the reference.
{
    my $prog = <<'PL';
package Num;
sub show { my ($op) = @_; sub { my ($x, $y, $sw) = @_; my $o = ref $y && ref $y ne 'Num' ? ref($y) : $y; $o = 'undef' unless defined $o; "$op(" . ($sw ? "$o,N" : "N,$o") . ")" } }
use overload '-' => show('-'), '+' => show('+'), '/' => show('/'), '==' => show('=='),
             'x' => show('x'), '<=>' => show('<=>'), '""' => sub { "N" };
sub new { bless {}, shift }
package main;
my @a = (7, 8, 9); my @e = (); my %h = (a => 1, b => 2); my $r = [4, 5];
my @aa = ([1], [2]);
my $n = Num->new;
print @a - $n, " ", $n + @a, " ", @e + $n, " ", %h + $n, " ", @$r - $n, "\n";
print $n / @a, " ", @a x $n, " ", $n <=> @a, " ", @aa == $n, " ", $r + $n, "\n";
my $m = Num->new; $m += @a; print "$m\n";
sub g { my $s = shift; $s / @_ } print g($n, 4, 5, 6), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want, '#5468: an array / hash operand beside an overloaded one reaches the handler as its count, on either side, in a comparison, `x`, a compound assignment and `/ @_`; a reference stays a reference (perl oracle)');
}

# #5467 (s543t): `int' is an overload key -- the class's OWN handler runs;
# without one perl autogenerates int from `0+' and never asks nomethod.
{
    my $prog = <<'PL';
package Num;
use overload 'int' => sub { "INT" }, 'abs' => sub { "ABS" }, '0+' => sub { 42.7 },
             'neg' => sub { Num->new }, fallback => 1;
sub new { bless {}, shift }
package OnlyNum; use overload '0+' => sub { 42.7 }, fallback => 1; sub new { bless {}, shift }
package NoMeth;  use overload 'nomethod' => sub { "NM" }, '0+' => sub { 9.5 }; sub new { bless {}, shift }
package main;
my $x = Num->new;
print int($x), " ", abs($x), " ", int(-$x), " ", int(OnlyNum->new), " ", int(NoMeth->new), "\n";
my @l = (int($x)); print scalar(@l), "\n";
print int(7.9), " ", int("12.5abc"), " ", int(-3.7), "\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>/dev/null`;
    is(run_cl($prog), $want, '#5467: int() calls the class\'s own `int` handler; without one it truncates the `0+` value and never asks nomethod; plain values unchanged (perl oracle)');
}

# #5501 + #1001(b)'s dedicated key (s543t): `$obj OP= $x' calls the class's
# own OP= handler as a MUTATOR (third argument undef) and assigns what it
# returns -- before, the base operator (or the numification) ran and the
# object was gone.  The `=' copy constructor runs before a mutator so a
# SHARED object's other holder keeps its value (own `++' too).
{
    my $prog = <<'PL';
package Tally;
use overload
    '+=' => sub { my ($t, $n, $s) = @_; $t->{log} .= "+$n" . (defined $s ? "D" : "U"); $t },
    '-=' => sub { my ($t, $n) = @_; $t->{log} .= "-$n"; $t },
    '.=' => sub { my ($t, $s) = @_; $t->{log} .= ".$s"; $t },
    '*=' => sub { Tally->new("fresh") },
    '+'  => sub { "plus" },
    '""' => sub { "Tally[" . $_[0]{log} . "]" };
sub new { bless { log => $_[1] // "" }, $_[0] }
package Cnt;
use overload '++' => sub { $_[0]{n}++; $_[0] }, '+=' => sub { $_[0]{n} += $_[1]; $_[0] },
             '=' => sub { bless { n => $_[0]{n} }, ref $_[0] }, '""' => sub { "C" . $_[0]{n} };
sub new { bless { n => $_[1] }, $_[0] }
package main;
my $t = Tally->new;
$t += 3; $t -= 1; $t .= "x";
print ref($t) || "plain", " $t\n";
my %h = (k => Tally->new); $h{k} += 2; $h{k} *= 9; print ref($h{k}), " $h{k}\n";
my $c = Cnt->new(5); my $c2 = $c; $c++; $c += 10; print "$c $c2\n";
my @a; for (my $i = Cnt->new(0); $i->{n} < 3; $i++) { push @a, $i } print "@a\n";
PL
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want, '#5501: an overloaded assignment key is called as a mutator and its result assigned; the `=` copy constructor keeps a shared object\'s other holder (perl oracle)');
}

# #1006 (s544a): a PLAIN-SCALAR object (`bless \$n`) whose class has a mutator
# and NO `=' is copied by perl ITSELF before the mutator (gv.c `case
# copy_amg'), so a second holder keeps its value -- PCL mutated in place.  The
# copy step runs at every mutator site perl copies at: an own `++' / `OP=',
# `++' through `+=', nomethod for `+=' and `++' (and, for a class WITH `=',
# `++' through `+=' now copies too).  Values only: an object held ONCE gets a
# new address in PCL (docs/not-supported.md ns-overload-copy-constructor).
oracle_row(<<'PL', '#1006: a plain-scalar object without `=` is copied before a mutator, at every site perl copies at');
package Num;
use overload '++' => sub { ${$_[0]}++; $_[0] }, '+=' => sub { ${$_[0]} += $_[1]; $_[0] },
             '""' => sub { ${$_[0]} };
sub new { my $n = $_[1]; bless \$n, $_[0] }
package Fb1; our @ISA = ('Num'); use overload fallback => 1;
package NMs; use overload nomethod => sub { ${$_[0]} += 100; "NM($_[3])" };
sub new { my $n = $_[1]; bless \$n, $_[0] }
package Via; use overload '+=' => sub { ${$_[0]} += 10; $_[0] }, '""' => sub { ${$_[0]} };
sub new { my $n = $_[1]; bless \$n, $_[0] }
package ViaH; our $copies = 0;
use overload '+=' => sub { $_[0]{n} += 10; $_[0] }, '""' => sub { $_[0]{n} },
             '=' => sub { $ViaH::copies++; bless { n => $_[0]{n} }, ref $_[0] };
sub new { bless { n => $_[1] }, $_[0] }
package Bool; use overload '0+' => sub { ${$_[0]} }, '++' => sub { $_[0] = ${$_[0]} + 1 }, fallback => 1;
package main;
my $o = Num->new(5); my $c = $o; $c++; $c += 10; print "own: o=$o c=$c ", ref($c), "\n";
my $f = Fb1->new(5); my $g = $f; ++$g; print "fallback 1: f=$f g=$g\n";
my $u = Num->new(1); $u++; $u += 2; ++$u; my $r = $u++; print "held once: u=$u r=$r ", ref($u), "\n";
sub bump { $_[0]++ } my $b = Num->new(7); my $b2 = $b; bump($b2); print "\$_[0]: b=$b b2=$b2\n";
my $n = NMs->new(5); my $n2 = $n; $n2 += 1; my $m = NMs->new(5); my $m2 = $m; $m2++;
print "nomethod: n=$$n n2=$n2 m=$$m m2=$$m2\n";
my $v = Via->new(5); my $w = $v; $w++; print "++ via +=: v=$v w=$w\n";
my $hv = ViaH->new(5); my $hw = $hv; $hw++; print "++ via += with =: hv=$hv hw=$hw copies=$ViaH::copies\n";
my $t = bless \(my $d = 0), 'Bool'; my $t2 = $t; my $x = ++$t2; print "assigns \$_[0]: t=$$t t2=$t2 x=$x ", (ref($t2) || 'plain'), "\n";
PL

# s543af: rows checked against perl itself (the oracle), one program each.
sub oracle_row {
    my ($prog, $name) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    is(run_cl($prog), $want, "$name (perl oracle)");
}

# s543af member 0 (c)'s two gaps: what perl's XS reads with SvNV / SvIV -- pack's
# arguments, List::Util's uniqnum -- is the numeric CONVERSION (`0+'), never the
# `+' OPERATOR, which a class may overload differently (and which dies for a
# class with only `0+' and no fallback).  builtin::numify is that read.
oracle_row(<<'PL', 's543af: pack and uniqnum read an object\'s 0+ conversion, never its + operator');
package O; our ($plus, $num) = (0, 0);
use overload '+' => sub { $O::plus++; 7 }, '0+' => sub { $O::num++; $_[0][0] };
package main;
use List::Util qw(uniqnum);
my @o = map { bless [$_], 'O' } 42, 42, 5;
print join(",", unpack("C n N w U", pack("C n N w U", @o[0, 0, 1, 2, 2]))), "\n";
print scalar(uniqnum(@o)), " plus=$O::plus\n";
print join(",", uniqnum(0, -0.0, 1, 1.0)), "\n";
PL

# s543af member 2 (#960 = #1915 = #3880): perl's `not_found' rule in ONE place.
# No handler, no autogeneration, no nomethod -> the ordinary operation only when
# every overloaded operand says `fallback => 1', else perl's die, perl-shaped and
# trappable.  One row per class of die: a binary op, an assignment variant (an
# assignment key on the RIGHT operand is not a handler for it), a conversion
# under fallback 0, `.' / `x' under fallback 0 (#1006(b)), two classes with
# different fallbacks (perl reads BOTH tables), and nomethod's name for `-='.
oracle_row(<<'PL', 's543af: no method found -- binary, assignment, conversion, fallback 0, two fallbacks, nomethod');
no warnings;
sub t { my $r = eval { $_[0]->() }; my $e = $@; $e =~ s/\n\t/ | /g; $e =~ s/ at \S+ line \d+\.\n//;
        print defined $r ? "[$r]" : "DIED $e", "\n" }
package S;  use overload '""' => sub { "s" };
package S0; use overload '""' => sub { "s0" }, '0+' => sub { 5 }, fallback => 0;
package S1; use overload '""' => sub { "7" }, fallback => 1;
package RA; use overload '+=' => sub { "RA+=" }, '""' => sub { "ra" };
package NM; use overload '0+' => sub { 3 }, nomethod => sub { "NM($_[3]," . (defined $_[2] ? "'$_[2]'" : "U") . ")" };
package main;
my ($s, $s0, $s1, $ra, $nm) = map { bless [], $_ } qw(S S0 S1 RA NM);
t(sub { $s . "x" }); t(sub { $s x 2 }); t(sub { $s + 1 }); t(sub { $s eq "s" }); t(sub { -$s }); t(sub { !$s });
t(sub { my $c = $s; $c += 1; $c }); t(sub { my $c = 1; $c += $ra; $c }); t(sub { my $c = "a"; $c .= $s; $c });
t(sub { "$s0" }); t(sub { $s0 . "x" }); t(sub { $s0 x 2 }); t(sub { int($s0) }); t(sub { $s0 ? 1 : 0 });
t(sub { $s1 + $s }); t(sub { $s + $s1 }); t(sub { $s1 + 1 }); t(sub { $s1 . $s });
t(sub { $nm - 1 }); t(sub { my $c = 1; $c -= $nm; $c }); t(sub { "$nm" });
PL

# ...and the dispatch through INHERITANCE: a handler, `fallback' and `nomethod'
# each live in a PARENT class; a subclass's own fallback overrides its parent's.
oracle_row(<<'PL', 's543af: inherited handler, fallback and nomethod decide as the class\'s own');
no warnings;
sub t { my $r = eval { $_[0]->() }; my $e = $@; $e =~ s/\n\t/ | /g; $e =~ s/ at \S+ line \d+\.\n//;
        print defined $r ? "[$r]" : "DIED $e", "\n" }
package P0; use overload fallback => 0;
package C0; our @ISA = ('P0'); use overload '""' => sub { "c0" }, '0+' => sub { 4 };
package P1; use overload fallback => 1;
package C1; our @ISA = ('P1'); use overload '""' => sub { "9" };
package PN; use overload nomethod => sub { "PN($_[3])" };
package CN; our @ISA = ('PN'); use overload 'neg' => sub { "neg" };
package PO; use overload '""' => sub { "6" }, fallback => 1;
package CO; our @ISA = ('PO'); use overload fallback => 0;
package main;
my ($c0, $c1, $cn, $co) = map { bless [], $_ } qw(C0 C1 CN CO);
t(sub { $c0 + 1 }); t(sub { $c0 . "x" }); t(sub { $c1 + 1 }); t(sub { $c1 . "x" });
t(sub { $cn * 2 }); t(sub { -$cn }); t(sub { $co + 1 }); t(sub { "$co" });
PL

# s543af member 3 (#5761 #1001 #961 #5792): the FIRST switch's substitutes and
# perl's argument conventions -- `neg' from `-' as 0 - $o (swapped); `abs' from
# `<' (or `<=>') and `neg' (or `-'); `!' from bool / 0+ / "" negated, else
# nomethod("!"); `++' from `+=' (a mutator: its answer is discarded) or `+'
# (its answer replaces), called ($o, 1, undef); the comparison substitution
# compares the three-way answer's INTEGER part; with fallback 1 and nothing to
# autogenerate, `++' works on the reference's address and drops the class and
# `~.' numifies its operand first; a -X handler's answer is truth-tested.
oracle_row(<<'PL', 's543af: neg / abs / ! / ++ substitutions, the undef third argument, fallback-1 ++ and ~., -X');
no warnings;
sub t { my $r = eval { $_[0]->() }; my $e = $@; $e =~ s/\n\t/ | /g; $e =~ s/ at \S+ line \d+\.\n//;
        print defined $r ? "[$r]" : "DIED $e", "\n" }
our @L;
package N; use overload '-' => sub { my ($x, $y, $sw) = @_; "minus(" . ($sw ? "swapped" : "plain") . ",$y)" };
package A; use overload '<' => sub { push @main::L, "lt($_[1])"; 1 }, 'neg' => sub { "neg" }, fallback => 1;
package A2; use overload '<' => sub { push @main::L, "lt"; 0 }, 'neg' => sub { "neg" }, '""' => sub { "a2" };
package Q; use overload '<=>' => sub { push @main::L, "ncmp"; -1 }, '-' => sub { "sub($_[1],$_[2])" };
package M; use overload nomethod => sub { "nomethod($_[3])" };
package B0; use overload 'bool' => sub { 0 };
package PE; use overload '+=' => sub { push @main::L, "pe+=(" . (defined $_[2] ? "D" : "U") . ")"; bless [ $_[0][0] + 10 ], 'PE' }, '""' => sub { "PE$_[0][0]" };
package PL; use overload '+' => sub { push @main::L, "pl+(" . (defined $_[2] ? "'$_[2]'" : "U") . ")"; bless [ $_[0][0] + 10 ], 'PL' }, '""' => sub { "PL$_[0][0]" };
package HC; use overload '<=>' => sub { 0.5 }, '""' => sub { "hc" };
package F1; use overload '""' => sub { "S5" }, '0+' => sub { 5 }, fallback => 1;
package FX; use overload '-X' => sub { bless [], 'TB' };
package TB; use overload 'bool' => sub { push @main::L, "bool"; 1 }, '""' => sub { "tb" };
package main;
my ($n, $a, $a2, $q, $m) = map { bless [], $_ } qw(N A A2 Q M);
t(sub { -$n }); t(sub { abs($a) }); t(sub { ref(abs($a2)) }); t(sub { abs($q) });
t(sub { !$m }); t(sub { !(bless [], 'B0') });
t(sub { my $c = bless [1], 'PE'; $c++; "$c" }); t(sub { my $c = bless [1], 'PL'; my $r = $c++; "$c $r" });
t(sub { my $c = bless [1], 'PL'; $c--; "$c" });
t(sub { (bless [], 'HC') < 1 ? "lt" : "nlt" }); t(sub { (bless [], 'HC') == 1 ? "eq" : "ne" });
t(sub { my $c = bless [], 'F1'; $c++; ref($c) || "plain" });
t(sub { use feature 'bitwise'; my $s = ~.(bless [], 'F1'); length($s) . ":" . ord($s) });
t(sub { my $r = [1, 2, 3]; $r++; ref($r) || "plain" });
t(sub { ref(-e bless [], 'FX') });
print "L=@L\n";
PL

# s543af member 5 (#5762): `${}' and `*{}' through the ONE dereference resolver
# (%p-deref-overload, as `@{}' / `%{}'), and `&.=' `|.=' `^.=' through
# %p-assign-op like every other assignment variant (own key, else the base key
# called as a mutator).
oracle_row(<<'PL', 's543af: ${} and *{} dereference overloads, the string-bitwise assignment variants');
use feature 'bitwise'; no warnings;
sub t { my $r = eval { $_[0]->() }; my $e = $@; $e =~ s/\n\t/ | /g; $e =~ s/ at \S+ line \d+\.\n//;
        print defined $r ? "[$r]" : "DIED $e", "\n" }
package S; use overload '${}' => sub { \ "via-sderef" };
package SS; my $store = "w0"; use overload '${}' => sub { \$store }, '""' => sub { "ss" };
package G; use overload '*{}' => sub { \*STDOUT };
package B; use overload '&.=' => sub { "via-band-assign(" . (defined $_[2] ? "D" : "U") . ")" }, '=' => sub { bless [], ref $_[0] };
package BS; use overload '&.' => sub { "via-band(" . (defined $_[2] ? "'$_[2]'" : "U") . ")" };
package main;
my ($s, $ss, $g, $b, $bs) = map { bless [], $_ } qw(S SS G B BS);
t(sub { ${$s} }); t(sub { $$ss = "w1"; $$ss }); t(sub { *{$g}{NAME} });
t(sub { my $c = $b; $c &.= 3; "$c" }); t(sub { my $c = $bs; $c &.= 3; "$c" });
t(sub { my $c = "ab"; $c &.= "a"; $c }); t(sub { my $c = "a"; $c |.= "b"; $c });
PL

# s550b member 2 (#6302): \&$x, \&{$x}, defined &$x and exists &$x of an OPERAND that is
# not code: an object overloading `&{}' stands for its handler's answer (also a chain
# of two), a handler answer that is no reference dies, any other reference dies `Not a
# subroutine reference'; a NAME stays late-bound (#517).  Every reference used to be read
# as a sub NAME (`main::HASH(0x...)'): Moo's isa / coerce over a Type::Tiny constraint.
oracle_row(<<'PL', 's550b #6302: \\&$x / defined / exists of an &{}-overloaded object, a chain, a non-reference answer, any other reference, a name');
no warnings;
package C; use overload '&{}' => sub { my $s = shift; sub { "called(@_)" } }, fallback => 1;
package NC; use overload '&{}' => sub { 42 }, fallback => 1;
package NC2; use overload '&{}' => sub { {} }, fallback => 1;
package Chain; use overload '&{}' => sub { bless {}, 'C' }, fallback => 1;
package main;
sub named { "named(@_)" }
my %k = (code => sub { "code(@_)" }, ovl => bless({}, 'C'), hash => {}, array => [], sref => \1,
         blessed => bless({}, 'Plain'), name => "named", nc => bless({}, 'NC'), nc2 => bless([], 'NC2'),
         chain => bless({}, 'Chain'));
sub e { my $m = $@; $m =~ s/ at .*//s; "died: $m" }
for my $k (sort keys %k) {
  my $v = $k{$k};
  my $r = eval { my $c = \&$v; ref($c) . " " . (eval { $c->(1) } // e()) } // e();
  my $rb = eval { my $c = \&{$v}; ref($c) } // e();
  my $d = eval { defined &$v ? "def" : "undef" } // e();
  my $x = eval { exists &$v ? "ex" : "noex" } // e();
  print "$k: $r | $rb | $d | $x\n";
}
PL

# s551a member 4 (#6156): a conversion handler (`bool', `""', `0+') that answers the
# object ITSELF -- Template::Direct::Directory's `bool' does when asked from inside its
# own package -- is not converted again: perl runs the ORDINARY conversion of the
# reference (sv.c: `SvRV(tmpsv) != SvRV(sv)'): true, CLASS=HASH(0x..), the address.  An
# answer that is ANOTHER overloaded object is still converted (Z's false).  And chomp /
# chop read an object as perl reads the scalar: its `""' string, the scalar becomes that
# string.  FAILS on 8d189b89: the first program never ends (the run is cut at 120 s),
# the second chomps nothing.
sub oracle_row_timed {
    my ($prog, $name) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog; close $fh;
    my $want = `perl $pl_file 2>&1`;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `timeout -k 5 120 sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    is($out, $want, "$name (perl oracle)");
}
oracle_row_timed(<<'PL', 's551a #6156: a bool / "" / 0+ handler answering the object itself runs the ordinary conversion');
use Scalar::Util qw(refaddr);
package D;
use overload 'bool' => \&ab, '""' => sub { "D" };
sub new { bless {}, shift }
sub ab { my ($self) = @_; my ($p) = caller; return 1 if $p ne ref($self); return $self; }
sub selftest { my $s = shift; return $s ? "T" : "F" }
package S; use overload '""' => sub { $_[0] }, fallback => 1;
package N; use overload '0+' => sub { $_[0] }, fallback => 1;
package B2; use overload 'bool' => sub { $_[0] };
package Z; use overload 'bool' => sub { 0 };
package C2; use overload 'bool' => sub { bless {}, 'Z' };
package main;
my $d = D->new;
print(($d ? "t" : "f"), " ", $d->selftest, "\n");
my $s = bless {}, 'S';
print((("$s" =~ /^S=HASH\(0x[0-9a-f]+\)\z/) ? "plain" : "other"), "\n");
my $n = bless [], 'N';
print((($n + 0) == refaddr($n) ? "addr" : "other"), "\n");
my $b = bless {}, 'B2';
print(($b ? "true" : "false"), " ", (!$b ? "neg" : "pos"), "\n");
my $c = bless {}, 'C2';
print(($c ? "true" : "false"), "\n");
PL
oracle_row_timed(<<'PL', 's551a #6156: chomp / chop of an object read its "" string; the scalar becomes the string');
package F; use overload '""' => sub { "abc\n" };
sub new { bless {}, shift }
package main;
my $x = F->new; my $n = chomp($x);
print "[$x] n=$n ", (ref($x) ? "ref" : "plain"), "\n";
my %h = (c => F->new); chomp($h{c});
print "[$h{c}] ", (ref($h{c}) ? "ref" : "plain"), "\n";
my $y = F->new; chop($y);
print "[$y] ", (ref($y) ? "ref" : "plain"), "\n";
my $r = [1]; my $m = chomp($r);
print "n=$m ", ref($r), "\n";
PL
