#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tie-fetch-once-01.t — guard for task #1813: AN OPERATOR READS ITS OPERAND
# ONCE.
#
# perl calls a tied scalar's FETCH exactly once per operator.  An operator that
# first INSPECTS its operand — to pick a string arm over a numeric one, or to
# find the old value of a postfix `++` — and then COERCES the same PLACE again
# with to-string / to-number is reading it TWICE, and for a tie that second
# read is a second FETCH with the program's side effects in it.  #1430 fixed
# one member of this family (the range operator); these were the rest:
#
#     unary -   x   post ++   post --   &   ^   |   ~   length
#
# all measured at 2 FETCHes against perl's 1 (t/op/tie_fetch_count.t rows 4,
# 13, 20, 21, 38, 39, 40, 41).  The fix is `%p-read-operand`, which hands the
# coercion the value the inspection already produced — except for a box that
# carries a bless class, the is-ref flag, or a cached numeric half, where the
# CONTAINER is what must be coerced.  Rows 10-14 below are that exception and
# are the cases the fix would break if it were spelled as a plain `unbox`.
#
# The expectations are perl 5.40.3's own output for the same two programs.
#
# Both programs run in ONE SBCL launch each — a Pl/t file's cost is its wall
# time, not its row count.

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

plan tests => 45;

sub run_pcl {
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
    return $out;
}

# ---------------------------------------------------------------- program 1
# The FETCH counts themselves.  Every row is 1 under perl 5.40.3.
my $COUNTS = <<'PERL';
my $count = 0;
sub TIESCALAR { my $pack = shift; bless [@_], $pack }
sub FETCH { $count++; ${$_[0]}[0] }
sub STORE { ${$_[0]}[0] = $_[1] }
sub chk { print "$_[0]=$count\n"; $count = 0 }
my $dummy;
tie my $var => 'main', 1;
$dummy = -$var    ; chk 'neg';
$dummy = $var x 1 ; chk 'x';
$dummy = $var++   ; chk 'postinc';
$dummy = $var--   ; chk 'postdec';
$dummy = $var & 1 ; chk 'and';
$dummy = $var ^ 1 ; chk 'xor';
$dummy = $var | 1 ; chk 'or';
$dummy = ~$var    ; chk 'not';
tie my $s => 'main', "abc";
$dummy = length $s; chk 'length';
PERL

my $counts = run_pcl($COUNTS);
for my $op (qw(neg x postinc postdec and xor or not length)) {
    like($counts, qr/^\Q$op\E=1$/m, "FETCH called just once using '$op'")
        or diag("counts output:\n$counts");
}

# ---------------------------------------------------------------- program 2
# THE CASES THE NARROWING PROTECTS.  A plain `unbox` before the coercion would
# answer each of these wrongly, because the identity these operands coerce
# through lives on the CONTAINER, not in the value:
#   an overloaded object (`""` / `0+` handlers live on the box);
#   a dualvar (`$!` numifies to the errno, not by re-reading its string);
#   a reference (perl numifies one to the referent's ADDRESS, and PCL's
#   address comes from the box — so two distinct arrays must differ).
my $KEEP = <<'PERL';
package Str;
use overload '""' => sub { "STR" }, '0+' => sub { 7 }, fallback => 1;
sub new { bless {}, shift }
package main;
no warnings;
my $o = Str->new;
print "ov-neg=",  (-$o),        "\n";
print "ov-x=",    ($o x 2),     "\n";
print "ov-len=",  length($o),   "\n";
print "ov-and=",  ($o & 255),   "\n";
$! = 2;
my $e = $!;
print "dual-and=", ($e & 255),  "\n";
print "ref-not=",  ((~ [1]) == (~ [1]) ? "same" : "diff"), "\n";
PERL

my $keep = run_pcl($KEEP);
like($keep, qr/^ov-neg=-7$/m,    'unary - on an overloaded object numifies through 0+');
like($keep, qr/^ov-x=STRSTR$/m,  'x on an overloaded object repeats its "" string');
like($keep, qr/^ov-len=3$/m,     'length of an overloaded object measures its "" string');
like($keep, qr/^ov-and=7$/m,     '& on an overloaded object numifies through 0+');
like($keep, qr/^dual-and=2$/m,   '& on a dualvar uses its cached numeric half');
like($keep, qr/^ref-not=diff$/m, '~ of two distinct refs gives two distinct addresses');

# ---------------------------------------------------------------- program 3
# #3672 (s523b): a REFERENCE stored into a tied scalar reaches STORE as a
# reference (it used to arrive as the bare referent, so every FETCH read
# ref() = ''), and the introspection primitives fetch ONCE (reftype unboxed and
# then asked ref(); refaddr read the raw slot).  Probed vs perl 5.40.3; the
# counts are Scalar-List-Utils t/getmagic-once.t's.
my $REFS = <<'PERL';
use Scalar::Util qw(blessed reftype refaddr);
my $n;
{ package H; sub TIESCALAR { bless {}, shift } sub FETCH { $n++; $_[0]{v} } sub STORE { $_[0]{v} = $_[1] } }
tie my $v, 'H';
$v = [1]; print "r-aref=", ref($v), "\n";
$v = \"x"; print "r-sref=", ref($v), ${$v}, "\n";
$v = \*STDOUT; print "r-glob=", ref($v), "\n";
my @l = (1, 2); $v = \@l; push @$v, 3; print "r-alias=@l\n";
$v = bless {}, 'K';
$n = 0; my $b = blessed($v); print "c-blessed=$n $b\n";
$n = 0; my $t = reftype($v); print "c-reftype=$n $t\n";
$n = 0; my $a = refaddr($v); print "c-refaddr=$n ", ($a ? "addr" : "undef"), "\n";
$n = 0; my $r = ref($v); print "c-ref=$n $r\n";
$n = 0; my $y = $v; print "c-copy=$n\n";
PERL

my $refs = run_pcl($REFS);
like($refs, qr/^r-aref=ARRAY$/m,     'an array ref stored into a tied scalar is a ref');
like($refs, qr/^r-sref=SCALARx$/m,   '... a scalar ref, dereferenceable');
like($refs, qr/^r-glob=GLOB$/m,      '... a glob ref');
like($refs, qr/^r-alias=1 2 3$/m,    '... and it refers to the SAME array');
like($refs, qr/^c-blessed=1 K$/m,    'blessed of a tied scalar: FETCH once');
like($refs, qr/^c-reftype=1 HASH$/m, 'reftype of a tied scalar: FETCH once');
like($refs, qr/^c-refaddr=1 addr$/m, 'refaddr of a tied scalar: FETCH once, an address');
like($refs, qr/^c-ref=1 K$/m,        'ref of a tied scalar: FETCH once');
like($refs, qr/^c-copy=1$/m,         'a copy of a tied scalar: FETCH once');
unlike($refs, qr/error|PCL:/i,       'program 3 runs clean') or diag($refs);

# ---------------------------------------------------------------- program 4
# #1814 / #2601 (s536a, Text-CSV 76_magic.t row 12): a tied scalar COPIED into
# an aggregate -- `[$t]`, `@a = ($t)`, push / unshift / splice -- is FETCHed
# ONCE and the element holds the VALUE: a later write to $t does not reach it
# and a write to the element does not STORE into $t.  It held a box around the
# tie PROXY (an alias).  Every expectation is the perl 5.40.3 line.
my $COPIES = <<'PERL';
our $n = 0;
{ package T2; sub TIESCALAR { my $v; bless \$v, shift } sub FETCH { $main::n++; ${$_[0]} } sub STORE { ${$_[0]} = $_[1] } }
tie my $t, 'T2'; $t = "one";
$n = 0; my $g = [$t, 1]; my $f1 = $n; $t = "two";
print "a-anon=$g->[0] fetch=$f1 tied=", (tied($g->[0]) ? 1 : 0), "\n";
$n = 0; my @o = ($t, 1); my $f2 = $n; $t = "three"; print "a-list=@o fetch=$f2\n";
$n = 0; my @p; push @p, $t; unshift @p, $t; splice @p, 1, 0, $t; my $f3 = $n; $t = "four"; print "a-push=@p fetch=$f3\n";
$p[0] = "Z"; print "a-nowrite=$t\n";
$t = [7]; my @r = ($t); $t = 0; print "a-ref=", ref($r[0]), " $r[0][0]\n";
PERL

my $copies = run_pcl($COPIES);
like($copies, qr/^a-anon=one fetch=1 tied=0$/m, '[$tied] copies the FETCHed value once (#1814)');
like($copies, qr/^a-list=two 1 fetch=1$/m,      '@a = ($tied, ...) copies the value once (#2601)');
like($copies, qr/^a-push=three three three fetch=3$/m, 'push / unshift / splice copy the value, one FETCH each');
like($copies, qr/^a-nowrite=four$/m,            'a write to the element does not STORE into the tied scalar');
like($copies, qr/^a-ref=ARRAY 7$/m,             'a reference FETCHed into an element stays an unblessed ARRAY ref');

# ---------------------------------------------------------------- program 5
# #4664 (s537a): a multi-argument `push` FETCHed a tied argument TWICE (its
# item loop unboxed to classify, then the store read the proxy again);
# p-unshift's PEEK is the rule.  #4325 (s537a): an `eval { }` that is a whole
# VOID statement copied its last value out of the frame -- a FETCH perl never
# makes (`eval { bless $tr, 'Q' };` 2 vs 1, `eval { $tr };` 1 vs 0).  Every
# expectation is the perl 5.40.3 line; INVERSE: main 4a39a1c7 prints
# p-push2=2 p-push3=4 p-eval-bless=2 p-eval-var=1 p-eval-loop=2.
my $ONCE = <<'PERL';
our $n = 0;
{ package T3; sub TIESCALAR { my $v = $_[1]; bless \$v, $_[0] } sub FETCH { $main::n++; ${$_[0]} } }
tie my $t, 'T3', "v";
$n = 0; push my @a, $t, 5; print "p-push2=$n @a\n";
$n = 0; push my @b, 5, $t, $t; print "p-push3=$n @b\n";
$n = 0; unshift my @c, $t, 5; print "p-unshift2=$n @c\n";
my $u = [];
tie our $tr, 'T3', $u;
$n = 0; eval { bless $tr, 'Q' }; print "p-eval-bless=$n ", ref($u), "\n";
$n = 0; eval { $tr }; print "p-eval-var=$n\n";
$n = 0; my $v = eval { $tr }; print "p-eval-kept=$n\n";
$n = 0; for my $i (1) { eval { bless $tr, 'R' } } print "p-eval-loop=$n ", ref($u), "\n";
PERL

my $once = run_pcl($ONCE);
like($once, qr/^p-push2=1 v 5$/m,     'push with two arguments FETCHes a tied one once (#4664)');
like($once, qr/^p-push3=2 5 v v$/m,   '... and a tied argument given twice twice');
like($once, qr/^p-unshift2=1 v 5$/m,  'unshift with two arguments: once (control)');
like($once, qr/^p-eval-bless=1 Q$/m,  'a void eval { bless $tied } FETCHes once (#4325)');
like($once, qr/^p-eval-var=0$/m,      'a void eval { $tied } never FETCHes');
like($once, qr/^p-eval-kept=1$/m,     'an eval whose value is kept FETCHes once (control)');
like($once, qr/^p-eval-loop=1 R$/m,   'a void eval in a loop body: once');

# ---------------------------------------------------------------- program 6
# #5680 (s543ae): a HANDLE operand that is a tied scalar is read ONCE and its
# VALUE is the handle -- `tie $t, ..., \*DATA; <$t>` reads DATA's next line
# (t/op/tie_fetch_count.t row 58, `<readline>`).  It died `Not a GLOB
# reference` (the tie proxy reached the handle resolver, which found no
# handle, and the non-handle-reference check FETCHed and saw a GLOB ref).
# Every expectation is the perl 5.40.3 line; INVERSE: main 019fd9e6 prints
# h-lex=1 DIED / h-globref=1 DIED and then aborts.
my $HANDLES = <<'PERL';
our $n = 0;
{ package T6; sub TIESCALAR { bless [$_[1]], $_[0] } sub FETCH { $main::n++; $_[0][0] } sub STORE { } }
open my $g, '<', \"b1\nb2\n" or die;
tie my $t1, 'T6', $g;     $n = 0; my $l1 = eval { scalar(<$t1>) } // "DIED $@"; print "h-lex=$n $l1";
tie my $t2, 'T6', \*DATA; $n = 0; my $l2 = eval { scalar(<$t2>) } // "DIED $@"; print "h-globref=$n $l2";
tie my $t3, 'T6', *DATA;  $n = 0; my $l3 = eval { scalar(<$t3>) } // "DIED $@"; print "h-glob=$n $l3";
open my $g2, '<', \"c1\nc2\nc3\n" or die;
tie my $t4, 'T6', $g2; $n = 0; my @l = <$t4>; print "h-list=$n ", scalar(@l), " $l[2]";
my $buf = ''; open my $o, '>', \$buf or die;
tie my $t5, 'T6', $o; $n = 0; print {$t5} "x"; printf {$t5} "%s", "y"; print "h-print=$n $buf\n";
open my $f, '<', __FILE__ or die;
tie my $t6, 'T6', $f; $n = 0; my $e = -e $t6 ? 1 : 0; print "h-e=$n $e\n";
opendir my $d, '/' or die;
tie my $t7, 'T6', $d; $n = 0; my $r = defined(readdir $t7) ? 1 : 0; print "h-readdir=$n $r\n";
tie my $t8, 'T6', $g; $n = 0; my $z = eof($t8) ? 1 : 0; print "h-eof=$n $z\n";
__DATA__
d1
d2
PERL

my $handles = run_pcl($HANDLES);
like($handles, qr/^h-lex=1 b1$/m,      '<$tied> holding a lexical handle reads its line, one FETCH (#5680)');
like($handles, qr/^h-globref=1 d1$/m,  '<$tied> holding \*DATA reads DATA, one FETCH');
like($handles, qr/^h-glob=1 d2$/m,     '<$tied> holding *DATA reads DATA, one FETCH');
like($handles, qr/^h-list=1 3 c3$/m,   'a list <$tied> reads every record from ONE FETCH');
like($handles, qr/^h-print=2 xy$/m,    'print {$tied} / printf {$tied} write to the FETCHed handle, one FETCH each');
like($handles, qr/^h-e=1 1$/m,         '-e $tied on a handle: one FETCH');
like($handles, qr/^h-readdir=1 1$/m,   'readdir $tied on a dirhandle: one FETCH');
like($handles, qr/^h-eof=1 0$/m,       'eof($tied): one FETCH');
