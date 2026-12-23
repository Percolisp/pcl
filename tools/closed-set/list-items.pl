#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# list-items.pl -- closed set F (batch s553t): CONSTRUCTS THAT CAN YIELD
# NOTHING x the LIST POSITIONS that must then hold nothing, perl against PCL.
#
#   list-items.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: a list is what the ops between the marks left on the stack.
# An op in list context that has nothing to give pushes NOTHING (pp_ctl.c
# pp_leaveeval / die_unwind, pp_hot.c pp_leavesub and pp_match, pp.c
# pp_splice, pp_ctl.c pp_flop ...); the same op in scalar context pushes one
# undef (or its own false value).  So every row has ONE answer per context,
# whatever consumes it.
#
# ROWS: a dying eval BLOCK / eval STRING, an empty eval text, `()', a sub that
# falls off its end / returns nothing / returns an empty array / a false
# postfix `if', `do {}' and a do of an empty array, a failed match with and
# without groups, a grep and a map of nothing, a splice of nothing, an empty
# range, an unmatched optional group (which IS one undef), a slice of an
# empty list and of an empty array, a wantarray sub, a dying readline-free
# `sort' of nothing, `keys' of an empty hash, a false `x' repetition.
# COLUMNS: first / middle / last item of a literal list, a push argument, a
# hash initialiser's value and tail, a call's and a method's arguments, an
# array and a hash constructor, a foreach list, join's and print's list, a
# return value, a ternary arm, a subscript list, a list assignment's right
# side and its count, map's body, a scalar assignment, `// "d"', `|| "d"',
# a boolean test, a string.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my $PRE = <<'EOP';
use strict; no warnings;
my (@none, %none); my @full = (1, 2, 3); my $str = "abc"; my $false = 0;
sub d { my $v = shift; return defined $v ? "'$v'" : 'U' }
sub l { return scalar(@_) . ':' . join(',', map { d($_) } @_) }
sub m1 { shift; return l(@_) }
sub dies { die "x\n" }
sub falls { my $q = 1; if ($false) { return 1 } }
sub ret { return }
sub reta { return @none }
sub want { return wantarray ? () : 'S' }
sub out { print join(' ', @_), "\n" }
EOP

my @X = (
  [eval_die    => 'eval { dies() }'],
  [eval_die_i  => 'eval { die "x\n"; 1 }'],
  [evals_die   => 'eval "die 1"'],
  [evals_empty => 'eval ""'],
  [evalb_empty => 'eval { }'],
  [paren       => '()'],
  [ret         => 'ret()'],
  [want        => 'want()'],
  [do_empty    => 'do { }'],
  [do_arr      => 'do { 1; @none }'],
  [array       => '@none'],
  [hash        => '%none'],
  [match       => '($str =~ /z/)'],
  [match_grp   => '$str =~ /(z)/'],
  [match_g     => '$str =~ /z/g'],
  [match_opt   => '$str =~ /a(z)?/'],
  [grep        => '(grep { $_ > 9 } @full)'],
  [map         => '(map { () } @full)'],
  [splice      => 'splice(@none, 0)'],
  [range       => '(5 .. 1)'],
  [lslice      => '()[0, 1]'],
  [sort        => '(sort @none)'],
  [reverse     => '(reverse @none)'],
  [keys        => 'keys(%none)'],
  [repeat      => '(1) x 0'],
  [split       => 'split(/,/, "")'],
  [ternary     => '($false ? 1 : ())'],
);
my @P = (
  [first    => 'my @a = (X, 8, 9); out(l(@a));'],
  [middle   => 'my @a = (8, X, 9); out(l(@a));'],
  [last     => 'my @a = (8, 9, X); out(l(@a));'],
  [only     => 'my @a = X; out(l(@a));'],
  [push     => 'my @a = (8); push @a, X; out(l(@a));'],
  [hashval  => 'my %h = (k => X, j => 9); out(l(map { ($_, $h{$_}) } sort keys %h));'],
  [args     => 'out(l(8, X, 9));'],
  [method   => 'out(main->m1(X, 9));'],
  [aref     => 'my $r = [X, 9]; out(l(@$r));'],
  [href     => 'my $r = { X, 8, 9 }; out(l(sort { ($a // "~") cmp ($b // "~") } %$r));'],   # undef and "" are not one item
  [foreach  => 'my $n = 0; for my $e (X) { $n++ } out($n);'],
  [join     => 'out(join("-", 8, X, 9));'],
  [return_1 => 'my $f = sub { return X }; my @a = (7, $f->()); out(l(@a));'],
  [tail     => 'my $f = sub { X }; my @a = (7, $f->()); out(l(@a));'],
  [ternary  => 'my @a = (7, (1 ? X : 3)); out(l(@a));'],
  [subscr   => 'my @a = @full[0, X]; out(l(@a));'],
  [count    => 'my $n = () = X; out($n);'],
  [listas   => 'my ($p, $q) = (X, 9); out(d($p), d($q));'],
  [listas_b => 'if (my ($p) = X) { out("T") } else { out("F") }'],
  [map      => 'my @a = map { (X, $_) } 1, 2; out(l(@a));'],
  [scalar   => 'my $s = X; out(d($s));'],
  [dor      => 'my $s = X // "d"; out(d($s));'],
  [bool     => 'if (X) { out("T") } else { out("F") }'],
);

sub cells {
  my @c;
  for my $x (@X) {
    for my $p (@P) {
      (my $code = $p->[1]) =~ s/\bX\b/$x->[1]/g;
      push @c, ClosedSet::cell(id => "i-$x->[0]-$p->[0]", set => 'list-items', name => $x->[0], shape => $p->[0],
                               flags => 'rc01', pre => $PRE, body => $code);
    }
  }
  return \@c;
}

ClosedSet::cli('list-items', \&cells);
