#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# decl-sites.pl -- closed set G (batch s553t): WHERE a declaration can sit x
# WHAT IS DONE with the variable, perl against PCL.
#
#   decl-sites.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: `my' is an expression whose value is its variable(s)
# (perldoc perlsub "Private Variables via my()"); its scope begins at the next
# statement and ends with the enclosing block, a loop's condition and header
# included; pad.c gives a variable that something still holds a new body when
# its scope is left (SAVEt_CLEARSV), so what is kept in round 1 is not what
# round 2 writes.  None of it depends on the syntax around the declaration.
#
# ROWS: the site -- a statement in a loop body, in a sub, in a bare block; a
# while / until / if / elsif / unless condition, the else branch after it; the
# parts of a C-style for; the foreach variable; a statement modifier's left
# side; a call's argument; an operand of && and of a ternary's test; a list,
# an array constructor; a do block; a map / grep / sort block; a string eval;
# BEGIN / INIT / END; a signature.
# COLUMNS: DECL-USE.  DECL: s = `my $v = nx()', l = `my ($v) = row()', a =
# `my @v = row()', m = `my ($v, @w) = row()', p = `my ($v, $w)', o = `our $v',
# n = `my $v' with no value, op = `my $v .= nx()', st = `state'.  USE: read it;
# keep \$v / \@v; keep a closure; keep a reference to an element; and at the
# sites with a statement of their own the TAILS (`or next', `|| next',
# `and ...', `// ...', an `if' modifier) and the loop controls after it.
# Every cell collects into @o (values) or @k (things kept) and prints both.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my $PRE = <<'EOP';
use strict; no warnings; use feature qw(state signatures);
our ($v, @v); my (@o, @k); my @in = ([1, 2], [3, 4], [5, 6]); my $n = 0;
sub row { my $r = shift @in; return $r ? @$r : () }
sub nx { my $r = shift @in; return $r ? $r->[0] : undef }
sub id { return wantarray ? @_ : $_[-1] }
sub d { my $x = shift; return 'U' if !defined $x; return '[' . join(',', map { d($_) } @$x) . ']' if ref $x eq 'ARRAY'; return d($$x) if ref $x eq 'SCALAR' || ref $x eq 'REF'; return d($x->()) if ref $x eq 'CODE'; return $x }
sub show { print 'O=', join('|', map { d($_) } @o), ' K=', join('|', map { d($_) } @k), "\n" }
EOP

# DECL id => [ the declaration, its value in uses, ref, closure, element ref ]
my %D = (
  s  => ['my $v = nx()',          '$v',     '\$v', 'sub { $v }'],
  l  => ['my ($v) = row()',       '$v',     '\$v', 'sub { $v }'],
  a  => ['my @v = row()',         '"@v"',   '\@v', 'sub { "@v" }', '\$v[0]'],
  m  => ['my ($v, @w) = row()',   '"$v @w"', '\$v, \@w', 'sub { "$v @w" }', '\$w[0]'],
  p  => ['my ($v, $w) = row()',   '"$v $w"', '\$v, \$w', 'sub { "$v $w" }'],
  h  => ['my %v = row()',         'join(" ", %v)', '[%v]', 'sub { join(" ", %v) }'],
  o  => ['our $v = nx()',         '$v'],
  op => ['my $v .= nx()',         '$v',     '\$v'],
);
my %U = (read => 1, ref => 2, clos => 3, elem => 4);
# the site; DECL stands for the declaration, USE for the statement that uses it
my @S = (
  [stmt     => 'for my $i (1 .. 3) { DECL; USE }'],
  [insub    => 'my $f = sub { DECL; USE }; $f->() for 1 .. 3;'],
  [bare     => '{ DECL; USE } { DECL; USE }'],
  [while    => 'while (DECL) { USE }'],
  [until    => 'until (!(DECL)) { USE }'],
  [whiledef => 'while (defined(DECL)) { USE }', 's'],   # (`my $v .= nx()' is always defined: no end)
  [whileand => 'while ((DECL) && $n++ < 2) { USE }'],
  [if       => 'for my $i (1 .. 3) { if (DECL) { USE } }'],
  [elsif    => 'for my $i (1 .. 3) { if (0) { } elsif (DECL) { USE } }'],
  [else     => 'for my $i (1 .. 3) { if (!(DECL)) { } else { USE } }'],
  [unless   => 'for my $i (1 .. 3) { unless (!(DECL)) { USE } }'],
  [cinit    => 'for (DECL; $n < 2; $n++) { USE }'],
  [ccond    => 'for (; DECL; $n++) { USE }'],
  [cstep    => 'for (my $i = 0; $i < 3; my $z = $i++) { DECL; USE }'],
  [modif    => 'for my $i (1 .. 3) { DECL if 1; USE }'],
  [arg      => 'for my $i (1 .. 3) { id(DECL); USE }'],
  [argval   => 'for my $i (1 .. 3) { push @o, "g", id(DECL); USE }'],
  [and      => 'for my $i (1 .. 3) { $i && (DECL); USE }'],
  [test     => 'for my $i (1 .. 3) { push @o, (DECL) ? "t" : "f"; USE }'],
  [aref     => 'for my $i (1 .. 3) { my $r = [DECL]; push @o, $r; USE }'],
  [dolast   => 'for my $i (1 .. 3) { my @r = do { DECL }; push @o, "@r"; }'],
  [doblk    => 'for my $i (1 .. 3) { do { DECL; USE } }'],
  [map      => 'my @r = map { DECL; USE; 1 } 1 .. 3;'],
  [streval  => 'for my $i (1 .. 3) { eval q{DECL; USE; 1} or push @o, "DIED" }'],
  [begin    => 'BEGIN { @in = ([1, 2], [3, 4]); for my $i (1, 2) { DECL; USE } }', undef, 'solo'],
  [init     => 'INIT { @in = ([1, 2], [3, 4]); for my $i (1, 2) { DECL; USE } }', undef, 'solo'],
  [end      => 'END { @in = ([1, 2], [3, 4]); @o = @k = (); { DECL; USE } show(); }', undef, 'solo'],
);
# sites that are no DECL: the variable of a foreach, a signature's
my @OWN = (
  [foreach  => 'for my $v (1, 2, 3) { USE }', 's'],
  [foreacho => 'for our $v (1, 2, 3) { USE }', 's'],
  [foreachr => 'for my $v (@in) { USE }', 's'],
  [foreach2 => 'for my ($v, $w) (1, 2, 3, 4) { USE }', 'p'],
  [sig      => 'my $f = sub ($v) { USE }; $f->($_) for 1 .. 3;', 's'],
  [sig2     => 'my $f = sub ($v, @w) { USE }; $f->($_, $_ + 1) for 1 .. 3;', 'm'],
  [sigdef   => 'my $f = sub ($v = nx()) { USE }; $f->() for 1 .. 3;', 's'],
  [shiftarg => 'my $f = sub { my $v = shift; USE }; $f->($_) for 1 .. 3;', 's'],
  [grep     => 'my @r = grep { my $v = $_; USE; 1 } 1 .. 3;', 's'],
  [sort     => 'my @r = sort { my $v = $a + $b; USE; $a <=> $b } 3, 1;', 's'],
);
# TAILS and controls, for a statement in each kind of block: T is the tail
my @T = (
  [or_next   => 'DECL or next; push @o, VAL;'],
  [oror_next => 'DECL || next; push @o, VAL;'],
  [dor_next  => 'DECL // next; push @o, VAL;', 's o'],
  [and_push  => 'DECL and push @o, "y"; push @o, VAL;'],
  [or_push   => 'DECL or push @o, "n"; push @o, VAL;'],
  [if_mod    => 'DECL if $i < 9; push @o, VAL;'],
  [for_mod   => 'push @o, VAL for DECL;', 'x'],
  [next      => 'DECL; push @k, KEEP; next if $i == 2; push @o, VAL;'],
  [last      => 'DECL; push @k, KEEP; last if $i == 2; push @o, VAL;'],
  [redo      => 'DECL; push @k, KEEP; redo if !$n++; push @o, VAL;'],
  [novalue   => 'my $q; push @o, $q; $q = $i; push @k, \$q;', 's'],
  [novalue_a => 'my @q; push @q, $i; push @k, \@q;', 's'],
  [state     => 'use feature "state"; state $q = 5; $q++; push @o, $q;', 's'],
  [state_a   => 'use feature "state"; state @q; push @q, $i; push @o, "@q";', 's'],
  [ctx_count => 'my $c = () = (DECL); push @o, $c, VAL;'],
  [ctx_scalar => 'my $c = (DECL); push @o, $c, VAL;'],
  [swap      => 'DECL; my ($x, $y) = (9, $i); ($x, $y) = ($y, $x); push @o, $x, $y, VAL;', 's'],
);
my @B = (
  [loop  => 'for my $i (1 .. 3) { TAIL }'],
  [sub   => 'sub { for my $i (1 .. 3) { TAIL } }->();'],
  [begin => 'BEGIN { @in = ([1, 2], [3, 4]); for my $i (1, 2) { TAIL } }', 'solo'],
  [end   => 'END { @in = ([1, 2], [3, 4]); $n = 0; @o = @k = (); for my $i (1, 2) { TAIL } show(); }', 'solo'],
);

sub cells {
  my @c;
  my $add = sub {
    my ($row, $col, $solo, $code) = @_;
    push @c, ClosedSet::cell(id => "d-$row-$col", set => 'decl-sites', name => $row, shape => $col,
                             flags => ($solo ? 'rc01,solo' : 'rc01'), pre => $PRE, body => "$code\nshow();\n");
  };
  my $use = sub {
    my ($d, $u) = @_;
    my $x = $D{$d}[ $U{$u} ] or return;
    return $u eq 'read' ? "push \@o, $x" : "push \@k, $x";
  };
  for my $s (@S, @OWN) {
    my ($sid, $tpl, $only, $solo) = @$s;
    my $own = $tpl !~ /\bDECL\b/;
    my %only = map { $_ => 1 } split ' ', $only // 's l a m p h o op';
    for my $d (sort grep { $only{$_} } keys %D) {
      for my $u (sort { $U{$a} <=> $U{$b} } keys %U) {
        next if $sid eq 'dolast' && $u ne 'read';
        my $x = $use->($d, $u) or next;
        (my $code = $tpl) =~ s/\bDECL\b/$D{$d}[0]/g;
        $code =~ s/\bUSE\b/$x/g;
        $add->($sid, "$d-$u", $solo, $code);
      }
    }
  }
  for my $b (@B) {
    for my $t (@T) {
      my ($tid, $tail, $only) = @$t;
      my %only = map { $_ => 1 } split ' ', $only // 's l a';
      for my $d (sort grep { $only{$_} } keys %D) {
        my $x = $tail;
        $x =~ s/\bDECL\b/$D{$d}[0]/g;
        $x =~ s/\bVAL\b/$D{$d}[1]/g;
        $x =~ s/\bKEEP\b/$D{$d}[2]/g;
        (my $code = $b->[1]) =~ s/\bTAIL\b/$x/g;
        $add->("t_$b->[0]", "$tid-$d", $b->[2], $code);
      }
    }
  }
  return \@c;
}

ClosedSet::cli('decl-sites', \&cells);
