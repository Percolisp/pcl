#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# match-scope-01.t -- task #5545 (s543t2): the capture scope of a sub frame
# (#932's sub half, s543t) is built only for a body that can WRITE the match
# state inline.  Three rows:
#   1. THE REGISTRY: every EXPORTED runtime op from which the one writer,
#      %p-match-record, is reachable (cl/pcl-runtime.lisp's call graph, read
#      statically) is listed in Pl::Manifest::%MATCH_STATE_HEAD -- a new
#      writer that the compiler's walk would not see fails here, not as a
#      silent wrong at run time;
#   2. THE EMISSION: a body without a match carries no scope (a named sub's
#      `:needs` lacks `:match`, an anonymous sub's frame is `:no-match`), a
#      body with one keeps it;
#   3. THE RUN: a sub without a match that calls one with a match leaves the
#      caller's $1, and a sub that only READS $1 reads the caller's (perl
#      oracle).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use lib "$RealBin/../..";
use PCLCore;
use Pl::Manifest ();

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 6;

# ---- 1. the registry against the runtime's call graph ---------------------
{
  open my $h, '<', $runtime or die "$runtime: $!";
  my $src = do { local $/; <$h> };
  close $h;
  my %exported;
  $exported{lc $1} = 1 while $src =~ /#:([^\s()#|]+)/g;
  # Strings (docstrings), comments and character literals name functions
  # without calling them: one left-to-right pass removes all three (a `;'
  # inside a docstring is not a comment), keeping the newlines.
  $src =~ s{("(?:[^"\\]|\\.)*")|(\#\|.*?\|\#)|(;[^\n]*)|(\#\\.)}
           { defined $1 ? '""' . ("\n" x ($1 =~ tr/\n//))
           : defined $2 ? ("\n" x ($2 =~ tr/\n//)) : defined $3 ? '' : 'CHAR' }gse;
  my (%body, $cur);
  for my $l (split /^/, $src) {
    if ($l =~ /^\((?:defun|defmacro|define-compiler-macro|defmethod)\s+(\(setf\s+)?([^\s()]+)/) {
      $cur = ($1 ? 'setf ' : '') . lc $2;
    }
    elsif ($l =~ /^\S/) { $cur = undef }
    next if !defined $cur;
    $body{$cur} .= $l;
  }
  my %w = map { $_ => 1 }
          grep { $_ ne '%p-match-record' && $body{$_} =~ /\(%p-match-record\s/ } keys %body;
  for (my $changed = 1; $changed; ) {
    $changed = 0;
    for my $n (keys %body) {
      next if $w{$n};
      for my $c (keys %w) {
        next if $c =~ /\Asetf /;
        if ($body{$n} =~ /[(\s'`,]\Q$c\E[\s)]/) { $w{$n} = 1; $changed = 1; last }
      }
    }
  }
  my @reach = sort grep { $exported{$_} } keys %w;
  my @missing = grep { !$Pl::Manifest::MATCH_STATE_HEAD{$_} } @reach;
  ok(@reach && !@missing,
     "#5545: every exported op reaching %p-match-record is in Pl::Manifest::%MATCH_STATE_HEAD (reach: @reach)"
     . (@missing ? " -- MISSING: @missing" : ''));
}

# ---- 2. the emission ------------------------------------------------------
{
  my $prog = <<'PL';
sub plain { $_[0] + 1 }
sub matches { my $s = shift; $s =~ /(\d)/; $1 }
my $a1 = sub { 2 };
my $a2 = sub { "x" =~ /(x)/; $1 };
print plain(1), matches("a7"), $a1->(), $a2->(), "\n";
PL
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh $prog; close $fh;
  my $cl = PCLCore::strip_loc(PCLCore::transpile("$pl2cl $pl_file"));
  my ($plain)   = $cl =~ /\(p-sub pl-plain\s*\n[^\n]*\n\s*(\([^\n]*\))/;
  my ($matches) = $cl =~ /\(p-sub pl-matches\s*\n[^\n]*\n\s*(\([^\n]*\))/;
  my @frames = $cl =~ /\(p-sub-frame(\s+:no-match)?/g;
  ok(defined $plain && $plain =~ /:needs \(\)/ && $plain !~ /:match/
     && defined $matches && $matches =~ /:needs \([^)]*:match\)/
     && @frames == 2 && defined $frames[0] && !defined $frames[1],
     '#5545: a named sub without a match has no :match in its :needs, one with a match has it; an anonymous sub without one is (p-sub-frame :no-match ...), with one the plain frame'
     . " (plain: " . ($plain // 'none') . "; matches: " . ($matches // 'none') . ")");
}

# ---- 3. the run (perl oracle) --------------------------------------------
{
  my $prog = <<'PL';
sub inner { "zz" =~ /(z)/; $1 }
sub nomatch { my $r = inner(); "nm:$r" }
sub reads { "rd:" . (defined $1 ? $1 : "u") }
my $an = sub { my $r = inner(); "an:$r" };
"ABC" =~ /(B)/;
my $v = nomatch(); print "$v [$1]\n";
$v = reads();      print "$v [$1]\n";
$v = $an->();      print "$v [$1]\n";
sub inmap { my @l = map { /(\d)/; $1 } @_; "@l" }
$v = inmap("a1", "b2"); print "$v [$1]\n";
PL
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh $prog; close $fh;
  my $want = `perl $pl_file 2>&1`;
  my $cl = PCLCore::transpile("$pl2cl $pl_file");
  my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  print $cfh $cl; close $cfh;
  my $got = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $got =~ s/^;.*\n//gm;
  $got =~ s/^PCL Runtime loaded\n//gm;
  $got =~ s/^\s*\n//gm;
  is($got, $want, '#5545: a sub without a match that calls one with a match, a sub that only reads $1, an anon sub, a match inside map: the caller keeps its capture (perl oracle)');
}

# ---- 4-6. EVERY BLOCK PERL LEAVES IS A SCOPE (task #684, s550b) ----------
# perl restores the match variables when it leaves an if / elsif / else /
# unless block, a bare block, a do / eval BLOCK, an eval STRING, a required
# file, a while / until / foreach / C-for loop (once: the body persists
# between iterations, a C-for body excepted), a map / grep / sort block or
# EXPR (per element), on a normal exit AND on a die / last / next / return;
# a statement modifier, an if CONDITION and a foreach LIST are not scopes.
# Inverse: the base leaks the inner match in every block row (`1 if-block: a`,
# `11 [d]`, the module's `[4] plain`), and its emission has no p-match-scope.
sub oracle_rows {
  my ($prog, @inc) = @_;
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh $prog; close $fh;
  my $I = join ' ', map { "-I$_" } @inc;
  my $want = `perl $I $pl_file 2>&1`;
  local $ENV{PERL5LIB} = join ':', @inc, ($ENV{PERL5LIB} // ());
  my $cl = PCLCore::transpile("$pl2cl $pl_file");
  my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
  print $cfh $cl; close $cfh;
  my $got = `sbcl @sbcl_rt --load $cl_file 2>&1`;
  $got =~ s/^;.*\n//gm;
  $got =~ s/^PCL Runtime loaded\n//gm;
  $got =~ s/^\s*\n//gm;
  return ($got, $want);
}
{
  my ($got, $want) = oracle_rows(<<'PL');
sub v { defined $1 ? $1 : "u" }
"z" =~ /(z)/;
if (1) { "a" =~ /(a)/ } print "1 if-block: ", v(), "\n";
if (1) { my $q; "a" =~ /(a)/ } print "2 if-block+my: ", v(), "\n";
{ "b" =~ /(b)/ } print "3 bare: ", v(), "\n";
my @seen; for my $x (qw(a1 b c3)) { push @seen, v(); $x =~ /(\d)/ } print "4 for: @seen after=", v(), "\n";
@seen = (); my $i = 0; while ($i < 3) { push @seen, v(); "k$i" =~ /(\d)/; $i++ } print "5 while: @seen after=", v(), "\n";
@seen = (); $i = 0; while ($i < 3) { my $m; push @seen, v(); "k$i" =~ /(\d)/; $i++ } print "6 while+my: @seen after=", v(), "\n";
@seen = (); for (my $j = 0; $j < 3; $j++) { push @seen, v(); "k$j" =~ /(\d)/ } print "7 cfor: @seen after=", v(), "\n";
@seen = map { push @seen, v(); /(\d)/; $1 } qw(m1 m2 m3); print "8 map: after=", v(), "\n";
my @s2; my @r = map { push @s2, v(); /(\d)/; $1 } qw(m1 n m3); print "9 map seen: @s2 r=@r after=", v(), "\n";
@s2 = (); @r = grep { push @s2, v(); /(\d)/ } qw(g1 h g3); print "10 grep seen: @s2 after=", v(), "\n";
@s2 = (); @r = map { push @s2, v(); /(\d)/ ? $1 : () } qw(e1 f e3); print "11 map ?: seen: @s2\n";
@r = map /(\d)/, qw(x1 x2); print "12 map EXPR: after=", v(), "\n";
eval { "e" =~ /(e)/ }; print "13 eval block: ", v(), "\n";
eval q{"s" =~ /(s)/}; print "14 eval str: ", v(), "\n";
do { "d" =~ /(d)/ }; print "15 do block: ", v(), "\n";
unless (0) { "u" =~ /(u)/ } print "16 unless: ", v(), "\n";
if (0) { } else { "l" =~ /(l)/ } print "17 else: ", v(), "\n";
"t" =~ /(t)/ if 1; print "18 stmt-if: ", v(), "\n";
"z" =~ /(z)/;
@seen = (); for my $x (qw(a1 b c3)) { push @seen, v(); if ($x =~ /(\d)/) { push @seen, "in" . v() } } print "19 for+if-cond: @seen after=", v(), "\n";
@seen = (); my @l = ("w1", "w2"); while (my $x = shift @l) { if ($x =~ /(\d)/) { push @seen, v() } push @seen, "/" . v() } print "20: @seen after=", v(), "\n";
"z" =~ /(z)/; $i = 2;
"q" =~ /(q)/ while $i--; print "21 stmt-while: ", v(), "\n";
"z" =~ /(z)/; $i = 1;
"y" =~ /(y)/ until !$i--; print "22 stmt-until: ", v(), "\n";
"z" =~ /(z)/; my $n = 0; my $s = "a1b2";
$n++ while $s =~ /(\d)/g; print "23 stmt-while cond: $n ", v(), "\n";
"z" =~ /(z)/; $i = 2;
while ($i--) { "q" =~ /(q)/ } print "24 block-while: ", v(), "\n";
"z" =~ /(z)/;
"f" =~ /(f)/ for 1; print "25 stmt-for: ", v(), "\n";
PL
  is($got, $want, '#684: if / unless / else / bare / do / eval blocks, eval STRING, while / until / foreach / C-for loops, map / grep blocks and EXPR and a `for` modifier restore the match variables; an `if` / `while` / `until` modifier does not (perl oracle)');
}
{
  my $lib = File::Temp::tempdir(CLEANUP => 1);
  open my $mh, '>', "$lib/LoadMatch684.pm" or die "LoadMatch684.pm: $!";
  print $mh <<'PM';
package LoadMatch684;
our $VERSION = sprintf "%d.%02d", q$Revision: 1.4 $ =~ /(\d+)/g;
sub loc { my $s = shift; $s =~ s/^(.+\/+)//; my $loc = $1; return defined $loc ? "[$loc] $s" : "[undef] $s" }
1;
PM
  close $mh;
  my ($got, $want) = oracle_rows(<<'PL', $lib);
use LoadMatch684;
print "LM ", LoadMatch684::loc("a/b"), " ", LoadMatch684::loc("plain"), "\n";
sub v { defined $1 ? $1 : "u" }
"z" =~ /(z)/;
for my $x ("a1" =~ /(\w)(\d)/) { } print "1 foreach-list: ", v(), "\n";
"z" =~ /(z)/;
my @seen; my @s = sort { push @seen, v(); "q$a" =~ /(\d)/; $a <=> $b } 3, 1, 2; print "2 sort: @seen after=", v(), "\n";
"z" =~ /(z)/;
my $i = 0; while ("w$i" =~ /(\d)/ and $i < 2) { $i++ } print "3 while-cond: ", v(), "\n";
"z" =~ /(z)/;
for (my $j = 0; "c$j" =~ /(\d)/ && $j < 2; $j++) { } print "4 cfor-cond: ", v(), "\n";
"z" =~ /(z)/;
for (my $j = ("i7" =~ /(\d)/ ? 1 : 0); $j < 3; $j++) { "x" =~ /(x)/ } print "4b cfor-my-init: ", v(), "\n";
"z" =~ /(z)/;
@seen = (); for (qw(a1 b2)) { if (1) { /(\d)/; next } } print "5 next-out: ", v(), "\n";
@seen = (); for (qw(a1 b2)) { push @seen, v(); if (1) { /(\d)/; next } } print "6 next-out seen: @seen\n";
"z" =~ /(z)/;
sub r1 { if (1) { "r" =~ /(r)/; return v() } } print "7 return-from-if: ", r1(), " after=", v(), "\n";
"z" =~ /(z)/;
my @o = do { "d1 d2" =~ /(d)(\d)/g }; print "8 do-list: @o ", v(), "\n";
"z" =~ /(z)/;
{ local $_ = "y9"; /(\d)/; } print "9 bare-local: ", v(), "\n";
"z" =~ /(z)/;
if ("i5" =~ /(\d)/) { print "10 in-if: ", v(), "\n" } print "10 after-if: ", v(), "\n";
"zq" =~ /(z)/; $_ = "p1 p2 p3"; while (/(p\d)/g) { } print "1 one=[$1] amp=[$&]\n";
{ "bb" =~ /(b)/; } print "2 [", v(), "]\n";
if ("st" =~ /(s)(t)/) { eval { "zz" =~ /(z)/; die "x\n" }; print "3 $1\n" }
sub a { "x//h:8/p" =~ m,^(x)(?://([^/]*))?(.*)$, or die; if (@_) { my $v = shift; if (defined $v) { $v =~ s/(h)/H/; my ($u) = $v =~ /^(.)(.)/; } } $2 }
print "4 ", a("h:9"), "\n";
"x" =~ /(x)/; my @l = map { /(\d)/; $1 } qw(a1 b2); print "9 @l [", v(), "]\n";
sub viaeval { eval { "ee" =~ /(e)/; die "x\n" }; defined $1 ? $1 : "u" } "T" =~ /(T)/; my $ve = viaeval(); print "10 $ve [$1]\n";
sub dies { "dd" =~ /(d)/; die "boom\n" } "K" =~ /(K)/; eval { dies() }; print "11 [$1]\n";
"QZ" =~ /(.)(.)/; sub mm { my $r = join "|", map /(.)/, @_; "$r/$1" } print "12 ", mm("kl", "mn"), "\n";
sub gg { my $r = join "|", grep /(x)/, @_; "$r/$1" } print "13 ", gg("ax", "b"), "\n";
# inverses
"F1" =~ /(F)(\d)/; { "nomatch" =~ /(q)/; print "15 in=", v(), " "; } print "out=", v(), "\n";
"o" =~ /(o)/; { "w7" =~ /(\d)/; my $x = 1; print "16 later=", v(), " call=", v(), " "; } print "out=", v(), "\n";
my $kept; { "k5" =~ /(\d)/; $kept = $1 } print "17 kept=$kept out=", v(), "\n";
"AbC" =~ /(?<n>b)/; { "xyz" =~ /(?<n>y)/; } print "18 amp=$& pre=$` post=$' minus=@- plus=@+ n=$+{n}\n";
my $str = "aaa"; $str =~ /a/g; { $str =~ /a/g; } print "19 pos=", pos($str), "\n";
"o" =~ /(o)/; for (1..2) { if (1) { "m3" =~ /(\d)/; last } } print "20 last=", v(), "\n";
sub rr { if (1) { "r4" =~ /(\d)/; return v() } } print "21 ret=", rr(), " out=", v(), "\n";
"o" =~ /(o)/; my @sorted = sort { "s9" =~ /(\d)/; $a <=> $b } 2, 1; print "22 sort out=", v(), "\n";
"o" =~ /(o)/; my $d = do { "d8" =~ /(\d)/; $1 }; print "23 do=$d out=", v(), "\n";
"o" =~ /(o)/; eval q{ "e6" =~ /(\d)/ }; print "24 evalstr out=", v(), "\n";
"o" =~ /(o)/; unless (0) { "u2" =~ /(\d)/ } print "25 unless out=", v(), "\n";
"o" =~ /(o)/; my $n = 0; until ($n++ > 1) { "t1" =~ /(\d)/ } print "26 until out=", v(), "\n";
"o" =~ /(o)/; my @g2 = grep { /(\d)/ } qw(g1 h); print "27 grep out=", v(), "\n";
"o" =~ /(o)/; if (0) { } elsif (1) { "e3" =~ /(\d)/ } print "28 elsif out=", v(), "\n";
PL
  is($got, $want, '#684: a required file, a die through a sub frame and an eval, last / next / return out of a matching block, sort / do / eval STRING, @- @+ %+ $& restored with $1, pos() not, a foreach LIST, a C-for `my` INIT and an if CONDITION outside the scope (perl oracle)');
}
{
  my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh <<'PL'; close $fh;
my @a = (1, 2);
if ($a[0]) { print "no match here\n" }
if ($a[1]) { "x" =~ /(x)/ }
for my $x (@a) { $x++ }
my @m = map { $_ * 2 } @a;
my @n = map { /(\d)/ } @a;
PL
  my $cl = PCLCore::transpile("$pl2cl $pl_file");
  my $n = () = $cl =~ /\(p-match-scope\b/g;
  is($n, 2, '#684: only a block whose walk finds a match carries (p-match-scope ...): the second if and the matching map, not the first if, the foreach without a match or the arithmetic map (count ' . $n . ')');
}
