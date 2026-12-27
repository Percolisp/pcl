#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

use v5.30;
use strict;
use warnings;

use Test::More;
use File::Temp qw(tempfile);

use lib ".";
use Pl::Parser2;
use FindBin;
use lib "$FindBin::Bin";
use PCLCore;

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to spell `sbcl --noinform --non-interactive --load
# cl/pcl-runtime.lisp` itself, which recompiles the whole runtime on EVERY row
# -- 2.89 CPU-s a row against 0.007 s from the core (measured s473u, #1544) --
# and ran on the default 2 MB stack, which is exactly the drift #344 exists to
# stop.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");

sub run_pl {
    my $code = shift;
        my $cl_code = Pl::Parser2->parse_code($code);

    my ($fh, $filename) = tempfile(SUFFIX => '.lisp');
    print $fh $cl_code;
    close $fh;

    my $output = `sbcl @sbcl_rt --load "$filename" 2>&1`;
    unlink $filename;

    $output =~ s/^;.*\n//gm;
    $output =~ s/^\s*\n//gm;
    $output =~ s/PCL Runtime loaded\n?//g;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s+//;

    return $output;
}

plan tests => 49;

# ─── Group A: (setf p-aref) intermediate slots must be nil, not boxes ───
# When @a=('a','b','c') and we assign $a[4], slot 3 should !exist.

{
    my $out = run_pl(q{
our @a = ('a','b','c');
$a[4] = 'd';
say exists $a[3] ? "exists" : "not-exists";
say defined $a[3] ? "defined" : "undef";
say scalar(@a);
});
    is($out, "not-exists\nundef\n5\n", 'A1: intermediate slot not-exists/undef after extension');
}

# ─── Group B: local($a[N]) = $a[N] — RHS evaluated before fresh box ───

{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    local($a[1]) = 'X';
    local($a[2]) = $a[2];
    say $a[1];
    say $a[2];
}
say $a[1];
say $a[2];
});
    is($out, "X\nc\nb\nc\n", 'B1: local($a[N])=$a[N] copies old value, restores on exit');
}

# ─── Group C: undef @a inside local scope — restore re-extends array ───

{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    local($a[1]) = 'X';
    local($a[2]) = $a[2];
    undef @a;
}
say defined $a[0] ? $a[0] : "undef";
say $a[1];
say $a[2];
});
    is($out, "undef\nb\nc\n", 'C1: elements restored after undef @a inside local scope');
}

# ─── Group D: non-local body elements survive restore ───
# local($a[5])='z'; $a[4]='y' (independent) must NOT be removed on restore.

{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    local($a[5]) = 'z';
    $a[4] = 'y';
}
say scalar(@a);
say $a[4];
say exists $a[5] ? "exists" : "not-exists";
});
    is($out, "5\ny\nnot-exists\n", 'D1: non-local body element survives; local element removed');
}

# Slice version: local(@a[4,6])=('x','z'); $a[5]='y' (independent)
{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    local(@a[4,6]) = ('x','z');
    $a[5] = 'y';
}
say scalar(@a);
say defined $a[4] ? $a[4] : "undef";
say $a[5];
say exists $a[6] ? "exists" : "not-exists";
});
    is($out, "6\nundef\ny\nnot-exists\n", 'D2: slice local: non-local a[5] survives, local a[4]/a[6] removed');
}

# ─── Group E: delete local $a[N] for non-existent N doesn't change scalar() ───

{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    delete local $a[888];
    say scalar(@a);
    say exists $a[888] ? "exists" : "not-exists";
}
say scalar(@a);
});
    is($out, "3\nnot-exists\n3\n", 'E1: delete local non-existent keeps scalar() unchanged');
}

# ─── Group F: local @arr = @arr — init RHS must not be ignored ───

{
    my $out = run_pl(q{
our @a = (1,2,3);
my $d = "@a";
{
    local @a = @a;
    say "@a" eq $d ? "same" : "different";
}
say "@a" eq $d ? "restored" : "changed";
});
    is($out, "same\nrestored\n", 'F1: local @a = @a preserves elements inside scope');
}

# ─── Group G: my $c = delete local $a[N] — must wrap in p-local-array-elem ───

{
    my $out = run_pl(q{
our @a = ('a','b','c');
{
    my $c = delete local $a[1];
    say $c;
    say exists $a[1] ? "exists" : "not-exists";
}
say $a[1];
});
    is($out, "b\nnot-exists\nb\n", 'G1: my $c = delete local $a[N]: returns val, restores on exit');
}

{
    my $out = run_pl(q{
our @a = ('a','b','c',undef,'d');
{
    my ($x,$y) = delete local @a[1,4];
    say $x;
    say $y;
    say exists $a[1] ? "exists" : "not-exists";
    say exists $a[4] ? "exists" : "not-exists";
}
say $a[1];
say $a[4];
});
    is($out, "b\nd\nnot-exists\nnot-exists\nb\nd\n",
       'G2: my ($x,$y) = delete local @a[N,M]: returns vals, restores on exit');
}

# ─── Group H: my $c = delete local $h{key} — must wrap in p-local-hash-elem ───

{
    my $out = run_pl(q{
our %h = (a=>1, b=>2, c=>3);
{
    my $c = delete local $h{b};
    say $c;
    say exists $h{b} ? "exists" : "not-exists";
}
say $h{b};
});
    is($out, "2\nnot-exists\n2\n", 'H1: my $c = delete local $h{k}: returns val, restores on exit');
}

{
    my $out = run_pl(q{
our %h = (a=>1, b=>2, c=>3, d=>4);
{
    my ($x,$y) = delete local @h{qw/b d/};
    say $x;
    say $y;
    say exists $h{b} ? "exists" : "not-exists";
    say exists $h{d} ? "exists" : "not-exists";
}
say $h{b};
say $h{d};
});
    is($out, "2\n4\nnot-exists\nnot-exists\n2\n4\n",
       'H2: my ($x,$y) = delete local @h{k1,k2}: returns vals, restores on exit');
}

# ─── Integration: combined scenario from perl-tests/local.t ───

{
    my $out = run_pl(q{
our @a = ('a','b','c');
$a[4] = 'd';
{
    delete local $a[1];
    say exists $a[3] ? "exists" : "not-exists";
    say $a[4];
    {
        delete local $a[888];
        say scalar(@a);
        my ($dd,$zzz) = delete local @a[4,999];
        say scalar(@a);
        say $dd;
        say defined $zzz ? $zzz : "undef";
        my $cc = delete local $a[2];
        say scalar(@a);
        say $cc;
    }
}
say scalar(@a);
say $a[1];
say $a[2];
say $a[4];
});
    is($out, "not-exists\nd\n5\n3\nd\nundef\n1\nc\n5\nb\nc\nd\n",
       'I1: combined delete local array scenario matches perl-tests/local.t');
}

{
    my $out = run_pl(q{
our %h = (a=>1, b=>2, c=>3, d=>4);
{
    delete local $h{b};
    {
        delete local $h{yyy};
        my ($dd,$zzz) = delete local @h{qw/d zzz/};
        my $cc = delete local $h{c};
        say $dd;
        say defined $zzz ? $zzz : "undef";
        say $cc;
        $h{yyy} = 888;
        $h{zzz} = 999;
    }
}
say scalar(keys %h);
say $h{b};
say $h{c};
say $h{d};
say exists $h{yyy} ? "exists" : "not-exists";
say exists $h{zzz} ? "exists" : "not-exists";
});
    is($out, "4\nundef\n3\n4\n2\n3\n4\nnot-exists\nnot-exists\n",
       'I2: combined delete local hash scenario matches perl-tests/local.t');
}

# ─── Per-fix verification tests ───────────────────────────────────────────────

# Fix A: setf-p-aref fills intermediate slots with nil
{
    my $out = run_pl(q{
our @a;
$a[0] = 'a';
$a[3] = 'd';
say exists $a[1] ? "exists" : "not-exists";
say exists $a[2] ? "exists" : "not-exists";
say defined $a[1] ? "defined" : "undef";
say scalar(@a);
});
    is($out, "not-exists\nnot-exists\nundef\n4\n",
       'Fix-A: sparse assignment creates non-existing intermediate slots');
}

# Fix B: local($h{k}) = $h{k} RHS before fresh box
{
    my $out = run_pl(q{
our %h = (a=>1, b=>2);
{
    local($h{a}) = $h{a};
    say $h{a};
}
say $h{a};
});
    is($out, "1\n1\n", 'Fix-B: local($h{k}) = $h{k} copies old value');
}

# Fix C: local $hash{key} = EXPR where RHS depends on other local
{
    my $out = run_pl(q{
our %h = (a=>10, b=>20);
{
    local $h{a} = $h{b};
    say $h{a};
}
say $h{a};
});
    is($out, "20\n10\n", 'Fix-C: local $h{a} = $h{b} reads b correctly');
}

# Fix D: local @hash = %hash
{
    my $out = run_pl(q{
our %h = (a=>1, b=>2);
my $orig = join(",", map { "$_=$h{$_}" } sort keys %h);
{
    local %h = %h;
    say join(",", map { "$_=$h{$_}" } sort keys %h) eq $orig ? "same" : "diff";
}
say join(",", map { "$_=$h{$_}" } sort keys %h) eq $orig ? "same" : "diff";
});
    is($out, "same\nsame\n", 'Fix-D: local %h = %h preserves and restores hash');
}

# Fix E: p-local-array-elem restore with orig-len trimming
{
    my $out = run_pl(q{
our @a = (1,2,3);
{
    local $a[5] = 99;
    $a[4] = 77;
}
say scalar(@a);
say $a[4];
say exists $a[5] ? "exists" : "not-exists";
});
    is($out, "5\n77\nnot-exists\n", 'Fix-E: only local element removed; body-assigned element survives');
}

# Fix F: delete local does not affect other elements
{
    my $out = run_pl(q{
our @a = ('a','b','c',undef,'d');
{
    delete local $a[1];
    $a[3] = 'e';
}
say $a[1];
say $a[3];
say scalar(@a);
});
    is($out, "b\ne\n5\n", 'Fix-F: delete local restores deleted; body-assigned survives');
}

# Fix G: my $c = delete local scalar and restore
{
    my $out = run_pl(q{
our @a = (10,20,30);
{
    my $val = delete local $a[1];
    say $val;
    say scalar(@a);
}
say $a[1];
say scalar(@a);
});
    is($out, "20\n3\n20\n3\n", 'Fix-G: delete local scalar returns value, restores element');
}

# Fix H: delete local slice and restore
{
    my $out = run_pl(q{
our %h = (x=>10, y=>20, z=>30);
{
    my ($a,$b) = delete local @h{qw/x z/};
    say $a;
    say $b;
    say scalar(keys %h);
}
say $h{x};
say $h{z};
say scalar(keys %h);
});
    is($out, "10\n30\n1\n10\n30\n3\n", 'Fix-H: delete local hash slice returns values, restores');
}

# Fix I: delete local $h{k} for non-existent key — removed on exit
{
    my $out = run_pl(q{
our %h = (a=>1);
{
    delete local $h{nosuchkey};
    $h{nosuchkey} = 999;
}
say exists $h{nosuchkey} ? "exists" : "not-exists";
});
    is($out, "not-exists\n", 'Fix-I: delete local non-existent key — new val removed on exit');
}

# Fix J: local @a = @a then modify in scope; outer unchanged
{
    my $out = run_pl(q{
our @a = (1,2,3);
{
    local @a = @a;
    push @a, 99;
    say scalar(@a);
}
say scalar(@a);
});
    is($out, "4\n3\n", 'Fix-J: local @a = @a makes independent copy; outer unchanged after scope');
}

# Fix K: exists check inside delete local $a[N] block
{
    my $out = run_pl(q{
our @a = ('a','b','c');
$a[4] = 'd';
{
    delete local $a[1];
    say exists $a[3] ? "exists" : "not-exists";
}
});
    is($out, "not-exists\n", 'Fix-K: exists $a[3] false inside delete local $a[1] block (no box fill)');
}

# RT #7411: local $#a = N truncates the array inside the block.
# Perl localizes the array-length magic; the truncation takes effect immediately.
# (Perl does NOT restore on scope exit — that is a known Perl limitation, RT #7411,
# marked local $::TODO in perl-tests/local.t — so we only assert the in-block effect.)
{
    my $out = run_pl(q{
my @a = (1..5);
{
    local $#a = 2;
    say "$#a [@a]";
}
});
    is($out, "2 [1 2 3]\n", 'RT #7411: local $#a = 2 shortens array inside block');
}

# local $#a = N can also extend the array (with undef tail) inside the block.
{
    my $out = run_pl(q{
my @a = (1,2,3);
{
    local $#a = 4;
    say scalar(@a);
}
});
    is($out, "5\n", 'RT #7411: local $#a = 4 extends array length inside block');
}

# ─── Group I: delete local on an ARROW-DEREF element ($ref->{k} / $ref->[N]) ──
# Was silently dropping the `local` (no save/restore) so the element never
# restored on scope exit (local.t 119/120).  Both `my $x = delete local …` and
# the standalone form must wrap in p-local-{hash,array}-elem on the referent.
{
    my $out = run_pl(q{
my $a = { b => 1 };
{
    my $bb = delete local $a->{b};
    say "$bb ", scalar(keys %$a);
    $a->{d} = 3;
}
say scalar(keys %$a), " ", $a->{b}, " ", $a->{d};
});
    is($out, "1 0\n2 1 3\n",
       'I1: my $x = delete local $ref->{k} restores the hash elem on exit');
}

{
    my $out = run_pl(q{
my $a = [10, 20, 30];
{
    my $x = delete local $a->[1];
    say "$x ", join(",", map { defined $_ ? $_ : "u" } @$a);
}
say join(",", map { defined $_ ? $_ : "u" } @$a);
});
    is($out, "20 10,u,30\n10,20,30\n",
       'I2: my $x = delete local $ref->[N] restores the array elem on exit');
}

{
    my $out = run_pl(q{
my $a = { b => 1, c => 2 };
{
    delete local $a->{b};
    say join(",", sort keys %$a);
}
say join(",", sort keys %$a);
});
    is($out, "c\nb,c\n",
       'I3: standalone delete local $ref->{k} restores the hash elem on exit');
}

# ─── Group J: plain `local $ref->{k} = v` (no delete) on an arrow-deref ───────
# Was mis-binding the scalar $ref itself to the RHS (a runtime crash); must wrap
# the referent's element in p-local-hash-elem-init / p-local-array-elem-init.
{
    my $out = run_pl(q{
my $a = { b => 1 };
{
    local $a->{b} = 99;
    say $a->{b};
}
say $a->{b};
});
    is($out, "99\n1\n",
       'J1: local $ref->{k} = v installs then restores the hash elem');
}

{
    my $out = run_pl(q{
my $a = [10, 20, 30];
{
    local $a->[1] = 99;
    say $a->[1];
}
say $a->[1];
});
    is($out, "99\n20\n",
       'J2: local $ref->[N] = v installs then restores the array elem');
}

# ─── Group K: conditional `local X = V if/unless COND` (statement modifier) ───
# Previously the modifier leaked into the RHS parse and died ("Missing case").
# True cond: localize+assign then restore.  False cond: value unchanged.
{
    my $out = run_pl(q{
our %h = (k => 7);
{ local $h{k} = 99 if 1; say "in=$h{k}"; }
say "out=$h{k}";
});
    is($out, "in=99\nout=7\n", 'K1: local $h{k}=V if TRUE installs then restores');
}
{
    my $out = run_pl(q{
our %h = (k => 7);
{ local $h{k} = 99 if 0; say "in=$h{k}"; }
say "out=$h{k}";
});
    is($out, "in=7\nout=7\n", 'K2: local $h{k}=V if FALSE leaves value unchanged');
}
{
    my $out = run_pl(q{
our $x = 3;
{ local $x = 9 unless 0; say "in=$x"; }
say "out=$x";
});
    is($out, "in=9\nout=3\n", 'K3: local $x=V unless FALSE installs then restores');
}
{
    my $out = run_pl(q{
our @y = (1, 2);
{ local @y = (8, 9) if 0; say "in=@y"; }
say "out=@y";
});
    is($out, "in=1 2\nout=1 2\n", 'K4: local @y=LIST if FALSE leaves array unchanged');
}

# ─── Group L: the key of a LOCAL hash element is the element's key (#4062) ───
# `local $h{@a}` keys on @a's COUNT, as `$h{@a}` does (#3865): the v1 seam
# compiled the subscript as a free expression and keyed on the array itself.
# Expected text probed under perl 5.40.3 (scratch/s530c/pr/loc1.pl).
{
    my $out = run_pl(q{
my @a = (1,2); our %h = (2 => "two", 1 => "one"); our @b = (10, 11, 12, 13);
{ local $h{@a} = "loc"; print "1 $h{2}\n"; } print "2 $h{2}\n";
{ local $h{@a}; print "3 ", (defined $h{2} ? $h{2} : "undef"), "\n"; } print "4 $h{2}\n";
{ local $b[@a] = 99; print "5 @b\n"; } print "6 @b\n";
my $r = \@a;
{ local $h{@$r} = "lr"; print "9 $h{2}\n"; } print "10 $h{2}\n";
{ local @h{@a} = ("x", "y"); print "11 $h{1} $h{2}\n"; } print "12 $h{1} $h{2}\n";
{ local ($h{@a}, $b[0]) = ("p", "q"); print "13 $h{2} $b[0]\n"; } print "14 $h{2} $b[0]\n";
our $hr = \%h; { local $hr->{@a} = "dr"; print "15 $h{2}\n"; } print "16 $h{2}\n";
});
    is($out, "1 loc\n2 two\n3 undef\n4 two\n5 10 11 99 13\n6 10 11 12 13\n9 lr\n10 two\n"
           . "11 x y\n12 one two\n13 p q\n14 two 10\n15 dr\n16 two\n",
       'L1: local $h{@a} / $hr->{@a} / ($h{@a}, ...) key on the COUNT; slices still spread');
}

# ─── Group M: a CHAINED / expression element as a `local` target (s543g) ─────
# The element is the target's LAST subscript; its container is the run before
# it, evaluated once as an ordinary expression (an element container vivifies,
# p-viv-container; a reference value is dereferenced) -- Pl::Stmt::
# local_expr_elem_base, Parser2::_local_expr_container.  #540 #1190 #3415: the
# base localized the chain's FIRST element and stored the value there (the
# inner element read empty), dropped the list / call spellings, and `local
# $_[0]` localized $_.  Expected text probed under perl 5.40.3
# (scratch/s543g/probes/guardA); every row FAILS on the 8959afae extraction.
{
    my $out = run_pl(q{
our %hh; $hh{a} = {b => 1}; our @a = ({k => 1}, [5, 6]); our %rm = (R => {c => 3});
my $r = {a => {b => 1}, l => [0, {k => 2}]}; my $o = bless {list => [1, 2, 3]}, 'Obj';
my %m = (x => {y => 1}); %Foo::h = (a => {b => 1});
my %store = (a => {b => 1}); sub f { \%store }
{ local $hh{a}{b} = 6; local $a[0]{k} = 7; local $a[1][1] = 8; local $r->{a}{b} = 9;
  local $r->{l}[1]{k} = 10; local $rm{R}->{c} = 11; local $$r{a}{b} = 12; local $o->{list}[2] = 13;
  local $m{x}{y} = 14; local $Foo::h{a}{b} = 15; local f()->{a}{b} = 16;
  print "1 $hh{a}{b} $a[0]{k} $a[1][1] $r->{a}{b} $r->{l}[1]{k} $rm{R}{c} $o->{list}[2] $m{x}{y} $Foo::h{a}{b} $store{a}{b}\n"; }
print "2 $hh{a}{b} $a[0]{k} $a[1][1] $r->{a}{b} $r->{l}[1]{k} $rm{R}{c} $o->{list}[2] $m{x}{y} $Foo::h{a}{b} $store{a}{b}\n";
});
    is($out, "1 6 7 8 12 10 11 13 14 15 16\n"
           . "2 1 1 6 1 2 3 3 1 1 1\n",
       'M1: local on a CHAINED element localizes the LAST subscript of the chain, every spelling (#540 #3415)');
}

{
    my $out = run_pl(q{
my %h; my @y; our %g = (a => {b => 1});
{ local $h{a}{b} = 5; local $y[0][0] = 6; print "1 $h{a}{b} $y[0][0]\n"; }
print "2 ", (exists $h{a} ? "viv" : "-"), (exists $h{a}{b} ? "E" : "N"), (defined $y[0] ? "viv" : "-"), "\n";
my @w; { my $q = local $w[0][0]; } print "3 ", (defined $w[0] ? "viv" : "-"), "\n";
{ local $g{a}{b}; print "4 ", (defined $g{a}{b} ? "def" : "undef"), (exists $g{a}{b} ? "E" : "N"), "\n"; }
{ local $g{a}{b} = $g{a}{b} + 1; print "5 $g{a}{b}\n"; }
sub v { local $g{a}{b} = 7 } print "6 ", v(), " $g{a}{b}\n";
my ($t, $u) = (1, 0); { local $g{a}{b} = 8 if $t; print "7 $g{a}{b}\n"; }
{ local $g{a}{b} = 9 if $u; $g{a}{b} = 10; } print "8 $g{a}{b}\n";
});
    is($out, "1 5 6\n"
           . "2 vivNviv\n"
           . "3 viv\n"
           . "4 undefE\n"
           . "5 2\n"
           . "6 7 1\n"
           . "7 8\n"
           . "8 10\n",
       'M2: a chained local vivifies the container, restores to non-existence, keeps the stale read, the value and the modifier (#1190)');
}

{
    my $out = run_pl(q{
our %h = (a => {b => 1, c => 2}, x => [1, 2]); our $p = 0;
{ local ($p, $h{a}{b}, $h{x}[0]) = (5, 6, 7); print "1 $p $h{a}{b} $h{x}[0]\n"; }
print "2 $p $h{a}{b} $h{x}[0]\n";
{ delete local $h{a}{b}; print "3 ", join(",", sort keys %{$h{a}}), "\n"; }
print "4 ", join(",", sort keys %{$h{a}}), "\n";
});
    is($out, "1 5 6 7\n"
           . "2 0 1 1\n"
           . "3 c\n"
           . "4 b,c\n",
       'M3: a chained element in a local LIST and under delete local (#540)');
}

{
    my $out = run_pl(q{
my $x = {a => 1, b => 2, c => 3}; my @k = qw(a b); our %h = (q => {x => 1, y => 2, z => 3}); my $r = [10, 20, 30];
{ local $x->@{@k}; print "1 ", join(",", map { $_ // "u" } @$x{qw(a b c)}), "\n"; }
{ local $h{q}->@{qw(x y)} = (5, 6); print "2 ", join(",", @{$h{q}}{qw(x y z)}), "\n"; }
{ local $r->@[1, 2] = (7, 8); print "3 @$r\n"; }
print "4 ", join(",", @$x{qw(a b c)}), " ", join(",", @{$h{q}}{qw(x y z)}), " @$r\n";
});
    is($out, "1 u,u,3\n"
           . "2 5,6,3\n"
           . "3 10 7 8\n"
           . "4 1,2,3 1,2,3 10 20 30\n",
       'M4: a postfix slice local localizes the named elements of the referent (#3415)');
}

{
    my $out = run_pl(q{
sub f { local $_[0] = 5; return $_[0] } my $v = 1; print "1 ", f($v), " $v\n";
sub TA::TIEARRAY { bless {a => []}, shift } sub TA::FETCH { $_[0]{a}[$_[1]] } sub TA::STORE { $_[0]{a}[$_[1]] = $_[2] }
sub TA::FETCHSIZE { scalar @{$_[0]{a}} } sub TA::STORESIZE {}
tie my @t, 'TA'; $t[1] = {n => "N"};
{ local $t[1]{n} = "LN"; print "2 $t[1]{n}\n"; } print "3 $t[1]{n}\n";
});
    is($out, "1 5 1\n"
           . "2 LN\n"
           . "3 N\n",
       'M5: local $_[0] is the element of @_; a chained local under a tied OUTER array calls no EXISTS (#1190)');
}

{
    my $out = run_pl(q{
our %g = (d => 'kept'); my %h = (d => 'kept', e => 'E'); our @a = (1, 2, 3); our %c = (a => {x => 1, y => 2});
sub dl { my $v; { $v = delete local $h{d}; } "1 $v " . ($h{d} // 'U') }
sub dg { my @v = delete local @a[0, 1]; "2 @v " . scalar(grep { defined } @a) }
sub show { "[@_]" . (exists $g{d} ? "E" : "N") }
sub ca { show(delete local $g{d}) }
sub rt { return delete local $g{d} }
sub ch { my $v = delete local $c{a}{x}; $v . (exists $c{a}{x} ? "E" : "N") }
print dl(), "\n", dg(), " @a\n", "3 ", ca(), " $g{d}\n", "4 ", rt(), " $g{d}\n", "5 ", ch(), " $c{a}{x}\n";
my $t = do { delete local $h{e} }; print "6 $t $h{e}\n";
});
    is($out, "1 kept kept\n"
           . "2 1 2 1 1 2 3\n"
           . "3 [kept]N kept\n"
           . "4 kept kept\n"
           . "5 1N 1\n"
           . "6 E E\n",
       'M6: delete local as an EXPRESSION term: the value is the deleted element, the restore at the block end (#5001)');
}

{
    my $out = run_pl(q{
our %h = (k => 1, a => 1, b => 2); my $c = 0;
{ delete local $h{k} if $c; print "1 ", (exists $h{k} ? "E" : "N"), "\n"; $h{k} = 9; }
{ delete local @h{qw(a b)} unless $c; print "2 ", join(",", sort keys %h), "\n"; }
{ delete local $h{k} if !$c; print "3 ", (exists $h{k} ? "E" : "N"), "\n"; $h{k} = 7; }
print "4 $h{k} ", join(",", sort keys %h), "\n";
});
    is($out, "1 E\n"
           . "2 k\n"
           . "3 N\n"
           . "4 9 a,b,k\n",
       'M7: delete local ELEM if / unless COND saves, deletes and restores only when COND holds (#5250)');
}

# M8: the #5001 hoist on a TIED container keeps the deleted VALUE: the old
# element is copied before the local stores undef (a first cut's `local ELEM
# = ELEM` FETCHed after it -- perl-tests/local.t's tied rows; perl's own order
# reads the same).  Passes on main too: the breaking shape, not an inverse row.
{
    my $out = run_pl(q{
sub TA::TIEARRAY { bless [], $_[0] } sub TA::STORE { $_[0]->[$_[1]] = $_[2] } sub TA::FETCH { $_[0]->[$_[1]] }
sub TA::EXISTS { exists $_[0]->[$_[1]] } sub TA::DELETE { delete $_[0]->[$_[1]] } sub TA::CLEAR { @{$_[0]} = () }
sub TA::FETCHSIZE { scalar(@{$_[0]}) } sub TA::STORESIZE { $#{$_[0]} = $_[1] - 1 } sub TA::EXTEND {}
tie my @a, 'TA'; @a = ('a', 'b', 'c'); $a[4] = 'd';
{ my ($d, $z) = delete local @a[4, 999]; print "1 ", ($d // 'u'), " ", ($z // 'u'), " ", scalar(@a), "\n";
  my $c = delete local $a[2]; print "2 ", ($c // 'u'), " ", scalar(@a), "\n"; }
print "3 ", scalar(@a), " ", join(",", map { $_ // 'u' } @a), "\n";
});
    is($out, "1 d u 3\n"
           . "2 c 2\n"
           . "3 5 a,b,c,u,d\n",
       'M8: delete local as a term on a TIED array returns the deleted values and restores them (#5001)');
}

# ─── Group N: a BRACE-named `local` target is the plain spelling (s543l) ─────
# `${h}{k}` / `${a}[0]` / `@{h}{…}` / `${s}` / `$#{a}` / `${1}` under `local`
# (and `delete local`) read the NAME through Parser2::brace_name_of, the one
# brace-name reader (Pl::Stmt::brace_names_plain): #5372 -- the base read
# `${h}` as a block calling h() ("Undefined subroutine &main::h"), dropped the
# list spelling, and `delete local ${h}{k}` lost the restore silently.
# Expected text probed under perl 5.40.3 (scratch/s543l/probes/m1, m1b); N1
# and N2 FAIL on the 9fc6583b extraction; N3 is the breaking shapes (a real
# dereference stays one), right on both.
{
    my $out = run_pl(q{
our %h = (k => "m", a => 1, b => 2); our @a = (1, 2); my %lh = (k => 1); our $s = "S";
sub g { (7, 8) }
sub f { local ${h}{k} = "L"; local ${a}[0] = 9; local @{h}{qw(a b)} = (5, 6); local ${lh}{k} = 2;
        local ${s} = "T"; "$h{k} @a $h{a}$h{b} $lh{k} $s" }
print "1 ", f(), " | $h{k} @a $h{a}$h{b} $lh{k} $s\n";
{ local (${h}{k}, ${s}) = (5, 6); print "2 $h{k} $s\n" } print "3 $h{k} $s\n";
{ local(${h}{k}) = g(); print "4 $h{k}\n" }
my $c = 0; sub mm { local ${a}[1] = 7 if $c; "@a" } print "5 ", mm(); $c = 1; print " ", mm(), " @a\n";
{ local $#{a} = 0; print "6 ", scalar(@a) } print " ", scalar(@a), "\n";
"ab" =~ /(b)/; { local ${1}; print "7 in\n" } print "8 $1\n";
});
    is($out, "1 L 9 2 56 2 T | m 1 2 12 1 S\n"
           . "2 5 6\n"
           . "3 m S\n"
           . "4 7\n"
           . "5 1 2 1 7 1 2\n"
           . "6 1 1\n"
           . "7 in\n"
           . "8 b\n",
       'N1: local of a brace-named element / slice / variable is the plain spelling (#5372)');
}

{
    my $out = run_pl(q{
our %h = (k => "K", j => "J", a => "A", b => "B"); our @a = (1, 2, 3);
sub f { delete local ${h}{k}; join(",", sort keys %h) } print "1 ", f(), "|", join(",", sort keys %h), "\n";
sub g { my $t = delete local ${h}{b}; "$t " . join(",", sort keys %h) } print "2 ", g(), "|", join(",", sort keys %h), "\n";
sub e { delete local @{h}{qw(a j)}; join(",", sort keys %h) } print "3 ", e(), "|", join(",", sort keys %h), "\n";
sub d { my $v = delete local ${a}[2]; "$v " . scalar(@a) } print "4 ", d(), " ", scalar(@a), "\n";
});
    is($out, "1 a,b,j|a,b,j,k\n"
           . "2 B a,j,k|a,b,j,k\n"
           . "3 b,k|a,b,j,k\n"
           . "4 3 2 3\n",
       'N2: delete local of a brace-named element restores it, as a statement and as a term (#5372)');
}

{
    my $out = run_pl(q{
our %g = (k => 1); my $r = \%g; sub f { \%g }
{ local ${ $r }{k} = 2; local ${ f() }{a} = 3; print "1 $g{k} $g{a}\n" } print "2 $g{k} ", (exists $g{a} ? "E" : "N"), "\n";
%Foo::h = (k => 1); { local ${Foo::h}{k} = 5; print "4 $Foo::h{k}\n" } print "5 $Foo::h{k}\n";
my $x = 1; my $xr = \$x; print "6 ", (eval { local ${ $xr } = 2; 1 } ? "lived" : "died"), "\n";
});
    is($out, "1 2 3\n"
           . "2 1 N\n"
           . "4 5\n"
           . "5 1\n"
           . "6 died\n",
       'N3: a real dereference under local stays one (a block, a call, a qualified name, a hard ref)');
}

# N4 (#5330, s543l): `delete local` after a VALUE operator, after an element
# comma of a list / constructor / an assignment's left list, and after an
# earlier `delete` of ANOTHER literal key of the same hash is hoisted (it was
# the #3370 refusal); a read of the SAME element before the term still
# refuses (the hoist would move the local above it).  Probed under perl 5.40.3
# (scratch/s543l/probes/m5); rows 1-6 died on the 9fc6583b extraction.  Line
# 7 is the BREAKING shape: perl runs it ("7 ran"); PCL keeps the LOUD #3370
# refusal by design -- the line guards that no widening turns it silent.
{
    my $out = run_pl(q{
our %h = (a => 'A', b => 'B', k => 5, j => 'J', c => 'C'); our @a = (1, 2, 3); my ($x, $y);
sub f1 { my @v = (delete local $h{a}, delete local $h{b}); "@v " . join(",", sort keys %h) }
sub f2 { my $n = 10 * delete local $h{k}; my $s = "s" . delete local $h{j}; "$n $s " . join(",", sort keys %h) }
sub f3 { ($x, $y) = (delete local $h{b}, 5); my $r = { q => delete local $h{c} }; "$x $y $r->{q} " . join(",", sort keys %h) }
sub f4 { my $s = 100 + delete local $a[2]; "$s " . scalar(@a) }
sub f5 { 1 + delete local $h{k}; exists $h{k} ? "E" : "N" }
sub f6 { my $t = $h{k} . delete local $h{k}; $t }
print "1 ", f1(), "\n2 ", f2(), "\n3 ", f3(), "\n4 ", f4(), "\n5 ", f5(), "\n";
print "6 ", join(",", map { "$_=$h{$_}" } sort keys %h), " @a\n";
print "7 ", (eval { f6(); 1 } ? "ran" : $@ =~ /local in this expression position/ ? "refused" : "other"), "\n";
});
    is($out, "1 A B c,j,k\n"
           . "2 50 sJ a,b,c\n"
           . "3 B 5 C a,j,k\n"
           . "4 103 2\n"
           . "5 N\n"
           . "6 a=A,b=B,c=C,j=J,k=5 1 2 3\n"
           . "7 refused\n",
       'N4: delete local after a value operator / an element comma / another key\'s delete is hoisted (#5330)');
}

# #7821 (s556k): several subscript parts under `$h{...}' are ONE key joined with
# $;, in every `local' target (statement, list item, delete local, expression
# container); a slice keeps its keys.  Expected text: live perl 5.40.3.  INVERSE:
# the base localizes each part as a key of its own.
is(run_pl(<<'PL'), <<'OUT', '#7821: local $h{$x, $y} localizes the one joined key');
our (%h, %g, $s, @a, @k); my ($x, $y) = ('p', 'q'); my $r = {}; @k = (1, 2); my $o = { h => {} };
sub K { join '|', map { my $k = $_; $k =~ s/\x1c/;/g; "$k=" . (ref $h{$_} ? 'r' : $h{$_} // 'u') } sort keys %h }
{ local $h{"a", "b"} = 1; print "1: ", K(), "\n" } print "2: [", K(), "]\n"; $h{1, 2} = 5; { delete local $h{1, 2}; print "3: [", K(), "]\n" } print "4: ", K(), "\n";
{ local $h{$x, $y}; $h{$x, $y} = 3; print "5: ", K(), "\n" } print "6: ", K(), "\n"; { local ($h{$x, $y}, $s) = (7, 8); print "7: ", K(), " $s\n" } print "8: ", K(), "\n";
{ local $r->{1, 2} = 4; print "9: ", join('|', map { s/\x1c/;/r } keys %$r), "\n" } print "10: ", scalar(keys %$r), "\n"; { local $$r{$x, 1, $y} = 4; print "11: ", join('|', map { s/\x1c/;/gr } keys %$r), "\n" }
{ local @h{'a', 'b'} = (1, 2); print "12: ", K(), "\n" } print "13: ", K(), "\n"; { local $h{@k, 'z'} = 1; print "14: ", K(), "\n" } { local $h{x} = 1; print "15: ", K(), "\n" }
{ local $o->{h}{1, 2} = 9; print "16: ", join('|', map { s/\x1c/;/r } keys %{$o->{h}}), "\n" } print "17: ", scalar(keys %{$o->{h}}), "\n"; { local ($o->{h}{1, 2}, $h{1, 2}) = (9, 8); print "18: ", $o->{h}{1, 2}, $h{1, 2}, "\n" } print "19: ", K(), "\n";
{ local $; = '-'; local $h{'m', 'n'} = 1; print "20: ", K(), "\n" } print "21: ", K(), "\n"; { local ($h{1, 2}) = (6, 7); print "22: ", K(), "\n" } { local $h{1, 2} = $h{1, 2} + 1; print "23: ", K(), "\n" }
{ local $h{1, 2} = 9 if 1; print "24: ", K(), "\n" } print "25: ", K(), "\n"; { delete local @h{(1, 2)}; print "26: ", K(), "\n" } { local ($h{x}, @h{'a', 'b'}) = (1, 2, 3); print "27: ", K(), "\n" } print "28: ", K(), "\n";
{ my $v = delete local $h{1, 2}; print "29: $v [", K(), "]\n" } print "30: ", K(), "\n"; { local @a[0, 1] = (4, 5); print "31: @a\n" } { delete local $r->{1, 2}; print "32: ", scalar(keys %$r), "\n" }
PL
1: a;b=1
2: []
3: []
4: 1;2=5
5: 1;2=5|p;q=3
6: 1;2=5
7: 1;2=5|p;q=7 8
8: 1;2=5
9: 1;2
10: 0
11: p;1;q
12: 1;2=5|a=1|b=2
13: 1;2=5
14: 1;2=5|1;2;z=1
15: 1;2=5|x=1
16: 1;2
17: 0
18: 98
19: 1;2=5
20: 1;2=5|m-n=1
21: 1;2=5
22: 1;2=6
23: 1;2=6
24: 1;2=9
25: 1;2=5
26: 1;2=5
27: 1;2=5|a=2|b=3|x=1
28: 1;2=5
29: 5 []
30: 1;2=5
31: 4 5
32: 0
OUT
