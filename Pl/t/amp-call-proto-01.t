#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# amp-call-proto-01.t -- task #3859: `&NAME(LIST)` IGNORES the prototype
# (perlsub), so LIST is passed in LIST context as the flat @_ it is.
#
# Two halves, both fixed:
#   * CONTEXT: the prototype's `$` slot / reference slot imposed SCALAR context
#     on an & call's arguments (`sub g ($) {}  &g(L())` passed L's LAST value;
#     perl passes the list).  The one reading is Pl::PExpr::call_prototype,
#     which both the argument context and the emitter now ask.
#   * SPREAD: a sub the runtime defines natively with a fixed lambda list (the
#     TAP entries) received an array or a list-context call's vector as ONE
#     argument and died "invalid number of arguments" (`&is(@pair)`,
#     Pod-Simple's `&is( e "...", "..." )`).  An & call now spreads its
#     arguments at the call (p-amp-spread).
# Every expected value is perl's own: each program runs under perl AND pcl
# and its whole output is compared.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);

my $project_root = "$RealBin/../..";
# runpcl, not pcl: a FIRST `pcl` run of a Test::More program prints its plan
# line twice (#2702, the first run from a compiled file), and every run here
# is a first run.
my $pcl_bin      = "$project_root/runpcl";

plan skip_all => "pcl not found"  unless -x $pcl_bin;
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;

my @progs = (
  # #4362 (s532a): `&CORE::NAME(LIST)` is the BUILTIN call -- never the
  # prototype-ignoring & spread, which APPLIED a runtime macro head (p-binmode,
  # p-push, p-open) and died "is a macro, not a function" (a regression of
  # #3859; base d47caabe ran these).  The coreargs ARITY rows (`&CORE::undef(1)`
  # dies, `&CORE::pop(\@a)`) are #1577's family and are not asserted here.
  ['core-amp', q{
my @b = &CORE::binmode(\*STDOUT); print "binmode:", scalar(@b), "\n";
print "lc:", &CORE::lc("Ab"), " join:", &CORE::join("-", 1, 2), " len:", &CORE::length("Ab"), "\n";
print "sprintf:", &CORE::sprintf("%03d", 7), " abs:", &CORE::abs(-3), " ref:", &CORE::ref([]), "\n";
print &CORE::open(my $fh, '<', $0) ? "open:ok\n" : "open:fail\n";
my @l = &CORE::uc("x"); print scalar(@l), " @l\n";
print eval { &CORE::ucfirst(1,2); 1 } ? "nodie" : "die", "\n";
my @u = &CORE::ucfirst("q"); print scalar(@u), " ", &CORE::ucfirst("ab"), "\n";
sub f ($) { scalar(@_) } my @two = (1, 2); print "f:", &f(@two), " ", &f(1, 2), "\n";
}],
  # #4383 (s536f): `&CORE::NAME(REF, ...)` follows the builtin's prototype --
  # an aggregate first slot (`\@` push / unshift / splice / pop / shift,
  # `\[%@]` keys / values / each) takes a REFERENCE; anything else dies perl's
  # "Type of arg 1 ..." (push died "Experimental push on scalar", unshift
  # with a raw Lisp type error).  `\&CORE::push` as a code ref is #1577's.
  ['core-amp-aggr', q{
my @st = (1, 2);
my $n = &CORE::push(\@st, 3); print "1 $n @st\n";
$n = &CORE::unshift(\@st, 0); print "2 $n @st\n";
my $p = &CORE::pop(\@st); my $s = &CORE::shift(\@st); print "3 $p $s @st\n";
my @sp = &CORE::splice(\@st, 0, 1, 9, 8); print "4 @sp | @st\n";
my %h = (a => 1, b => 2);
print "5 ", join(",", sort(&CORE::keys(\%h))), " ", join(",", sort(&CORE::values(\%h))), " ", join(",", &CORE::keys(\@st)), "\n";
my @e = &CORE::each(\%h); print "6 ", scalar(@e), "\n";
for my $c (sub { &CORE::push(\%h, 1) }, sub { &CORE::push(@st, 1) }, sub { &CORE::keys(\"s") }, sub { &CORE::pop(1) }) {
  eval { $c->() }; print "7 ", ($@ =~ /^(Type of arg 1 to &CORE::\w+ must be [\w ]+ reference)/ ? $1 : "no: $@"), "\n";
}
print "8 @st\n";
}],
  ['context', q{
sub L { return (7,8) }
sub g ($) { print "g [@_]\n" }
sub ga (\@) { print "ga [", join(",", map { ref($_) || $_ } @_), "]\n" }
sub gc (&) { print "gc [", join(",", map { ref($_) || $_ } @_), "]\n" }
sub gs ($$) { print "gs [@_]\n" }
sub w { print "w ", (wantarray ? "list" : defined(wantarray) ? "scalar" : "void"), "\n"; 1 }
my @a = (1, 2, 3);
&g(L());
&g(@a);
&ga(@a);
&gc(sub { 1 }, 5);
&gs(L(), 9);
&g(w());
g(w());
sub outer { &g; &g(); }
outer(4, 5);
my $r = &g(@a);
sub h ($) { return scalar(@_) }
my $n = &h(L());
print "n $n\n";
my @l = (&h(@a), h(@a));
print "l @l\n";
&g((L())[0], L());
}],
  ['spread', q{
use strict; use warnings;
use Test::More tests => 4;
my @x = (1, 1, "n");
&is(@x);
sub two { (2, 2) }
&is(two(), "m");
sub e2 { die "list only\n" unless wantarray; @_ }
&is( e2("a", "a"), "e2 list");
&ok(1, "ok spread");
package A; our $AUTOLOAD; sub AUTOLOAD { print "auto $AUTOLOAD [@_]\n"; 7 }
package main;
my @q = (3, 4);
&A::nosuch(@q);
{ my sub ls { "ls[@_]" } print &ls(@q), "\n"; }
sub wr { $_[0] = "w"; $_[1] = "v" } my @t = (1, 2); &wr(@t); print "@t\n";
my %h = (k => 1); sub cnt { scalar @_ } print &cnt(%h), "\n";
}],
  # #4807 (s543aa): `&$_(LIST)` -- the code-ref call through a MAGIC scalar
  # (`$_`, `$1`, `$0`) -- was DROPPED ("Fell through"): the reduction asked
  # for a PPI::Token::Symbol by exact class and $_ is a Magic token.  It asks
  # the one scalar-variable predicate now (print's handle slot's).  INVERSE:
  # 9b762281 drops every statement below that holds `&$_(` / `&$1(` / `&$0(`.
  ['amp-magic-coderef', q{
sub aa { "A(@_)" } $_ = "aa";
my $x = &$_(); print "$x ", &$_(1, 2), " ", &{$_}(3), "\n";
my @fs = (sub { $_[0] + $_[1] }, sub { $_[0] * $_[1] }); my $t = 1;
for (@fs) { $t = &$_($t, 5) } print "$t\n";
print join(",", map { &$_(3) } @fs[0, 1], \&aa), "\n";
"aa" =~ /(\w+)/; print &$1(9), "\n";
sub w { $_ = "aa"; &$_ } print w(7, 8), "\n";
print eval { &$0(1); 1 } ? "ran\n" : "died\n";
}],
);

plan tests => scalar(@progs);

for my $p (@progs) {
  my ($name, $code) = @$p;
  my ($fh, $pl) = tempfile(SUFFIX => '.pl', UNLINK => 1);
  print $fh $code;
  close $fh;
  my $perl = `perl $pl 2>&1 </dev/null`;
  my $pcl  = `$pcl_bin $pl 2>&1 </dev/null`;
  is($pcl, $perl, "$name: pcl's output is perl's");
}
