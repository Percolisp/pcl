#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# hash-readers.pl -- closed set E (batch s553t): every kind of HASH (and of
# ARRAY) x every READER and WRITER of one, perl against PCL.
#
#   hash-readers.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: a magical hash is a hash.  pp_hot.c pp_rv2av (which also serves
# rv2hv / padhv) pushes the pairs of ANY hash through S_pushav / hv_pushkv,
# whatever its magic (perlvar: %ENV %INC %SIG %+ %-; perltie; a stash,
# perlmod "Symbol Tables"), and the consumer of the list never asks which
# hash it was.  The same for the arrays (@ARGV @INC @_ @- @+, a tied one).
#
# ROWS: the containers.  Each is brought to ONE content, two keys K1 K2 with
# values V1 V2 (ENV and INC are emptied key by key first; SIG's keys are
# signals, `%+' / `%-' come from a match), so a cell prints the same shape for
# every row.  COLUMNS (h- on the hashes, a- on the arrays): the list
# consumers, keys / values / each, the scalar and boolean readings, slices,
# exists / delete, map / grep / sort, iteration, assignment from and to,
# `local', a sub's return, a reference to it, interpolation; for %ENV also a
# child process.  A `restricted' hash is Hash::Util::lock_keys'.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my $PRE = <<'EOP';
use strict; no warnings; use feature 'postderef';
use Hash::Util ();
our (%oh, %lh, @oa, @la);
sub d { my $v = shift; return 'U' if !defined $v; return '[' . join(',', map { d($_) } @$v) . ']' if ref $v eq 'ARRAY'; return 'REF:' . ref($v) if ref $v; return "'$v'" }
sub l { return scalar(@_) . ':' . join(',', map { d($_) } @_) }
sub p { my @x = @_; my @o; while (@x) { my $k = shift @x; push @o, "$k=" . (@x ? d(shift @x) : 'NONE') } return scalar(@_) . ':' . join(',', sort @o) }
sub ph(\%) { my $h = shift; return p(map { ($_, $h->{$_}) } keys %$h) }
sub pa(\@) { my $a = shift; return l(map { $_ } @$a) }
sub out { print join(' ', @_), "\n" }
package TH { sub TIEHASH { bless {}, shift } sub STORE { $_[0]{ $_[1] } = $_[2] } sub FETCH { $_[0]{ $_[1] } }
  sub FIRSTKEY { my @k = sort keys %{ $_[0] }; $k[0] } sub NEXTKEY { my ($s, $l) = @_; my ($n) = grep { $_ gt $l } sort keys %$s; $n }
  sub EXISTS { exists $_[0]{ $_[1] } } sub DELETE { delete $_[0]{ $_[1] } } sub CLEAR { %{ $_[0] } = () } sub SCALAR { scalar keys %{ $_[0] } } }
package TA { sub TIEARRAY { bless [], shift } sub STORE { $_[0][ $_[1] ] = $_[2] } sub FETCH { $_[0][ $_[1] ] } sub FETCHSIZE { scalar @{ $_[0] } }
  sub STORESIZE { $#{ $_[0] } = $_[1] - 1 } sub CLEAR { @{ $_[0] } = () } sub PUSH { my $s = shift; push @$s, @_ } sub POP { pop @{ $_[0] } }
  sub SHIFT { shift @{ $_[0] } } sub UNSHIFT { my $s = shift; unshift @$s, @_ } sub EXTEND { } sub EXISTS { exists $_[0][ $_[1] ] } sub DELETE { delete $_[0][ $_[1] ] }
  sub SPLICE { my $s = shift; my $o = shift; my $n = shift; splice @$s, $o, $n, @_ } }
package main;
EOP

# id => { set, h (the hash), e (`$name' for an element: E{k}), s (`@name' for
# a slice), v (`%name' for a key/value slice), k => [K1 K2 K3], x (expected
# extras) }
my %AB = (k => [qw(a b n)]);
my @H = (
  [my      => { %AB, set => 'my %h = (a => 1, b => 2);', n => 'h' }],
  [our     => { %AB, set => '%oh = (a => 1, b => 2);', n => 'oh' }],
  [ref     => { %AB, set => 'my $r = { a => 1, b => 2 };', h => '%$r', e => '$r->', s => '@$r', v => '%$r' }],
  [postref => { %AB, set => 'my $r = { a => 1, b => 2 };', h => '$r->%*', e => '$r->', s => '$r->@', v => '$r->%' }],
  [ENV     => { %AB, set => 'delete $ENV{$_} for keys %ENV; $ENV{a} = 1; $ENV{b} = 2;', n => 'ENV' }],
  [INC     => { %AB, set => 'delete $INC{$_} for keys %INC; $INC{a} = 1; $INC{b} = 2;', n => 'INC' }],
  [SIG     => { k => [qw(USR1 USR2 HUP)], set => '$SIG{USR1} = "IGNORE"; $SIG{USR2} = "DEFAULT"; $SIG{FPE} = "DEFAULT";', n => 'SIG', solo => 1 }],
  [plus    => { %AB, set => '"12" =~ /(?<a>1)(?<b>2)/;', n => '+' }],
  [minus   => { %AB, set => '"12" =~ /(?<a>1)(?<b>2)/;', n => '-' }],
  [stash   => { %AB, set => '{ no strict "refs"; ${"Stsh::a"} = 1; ${"Stsh::b"} = 2; }', n => 'Stsh::' }],
  [tied    => { %AB, set => 'tie my %h, "TH"; $h{a} = 1; $h{b} = 2;', n => 'h' }],
  [localed => { %AB, set => '%lh = (z => 9); local %lh = (a => 1, b => 2);', n => 'lh' }],
  [empty   => { %AB, set => 'my %h;', n => 'h' }],
  [locked  => { %AB, set => 'my %h = (a => 1, b => 2); Hash::Util::lock_keys(%h);', n => 'h' }],
);
# H the hash, E{x} an element, S{x} a slice, V{x} a key/value slice; K1 K2 K3 keys
my @HC = (
  [l_array  => 'my @x = H; out(p(@x));'],
  [l_hash   => 'my %x = H; out(ph(%x));'],
  [l_anon   => 'my $x = { H }; out(ph(%$x));'],
  [l_anon_a => 'my $x = { H, zz => 5 }; out(ph(%$x));'],
  [l_aref   => 'my $x = [ H ]; out(p(@$x));'],
  [l_args   => 'out(p(H));'],
  [l_push   => 'my @x = ("q", 1); push @x, H; out(p(@x));'],
  [l_join   => 'out(length(join "", H));'],
  [keys_l   => 'out(l(sort keys H));'],
  [keys_s   => 'out(scalar(keys H));'],
  [values_l => 'out(l(sort { d($a) cmp d($b) } values H));'],
  [values_w => '$_ .= "z" for values H; out(ph(H));'],
  [each_w   => 'my @x; while (my ($k, $v) = each H) { push @x, $k, $v; last if @x > 400 } out(p(@x));'],
  [scalar   => 'out(scalar(H));'],
  [bool     => 'out(H ? "T" : "F");'],
  [if       => 'if (H) { out("T") } else { out("F") }'],
  [slice    => 'out(l(S{"K1", "K2", "K3"}));'],
  [kvslice  => 'out(p(V{"K1", "K3"}));'],
  [elem     => 'out(d(E{K1}), d(E{K3}));'],
  [interp   => 'out("<E{K1}>");'],
  [exists   => 'out(exists E{K1} ? 1 : 0, exists E{K3} ? 1 : 0);'],
  [delete   => 'my $x = delete E{K1}; out(d($x), ph(H));'],
  [delete_s => 'my @x = delete S{"K1", "K2"}; out(l(@x), ph(H));'],
  [delete_v => 'my %x = delete V{"K1", "K2"}; out(ph(%x), ph(H));'],
  [delete_l => 'my $x; { delete local E{K1}; $x = exists E{K1} ? 1 : 0; } out($x, ph(H));'],
  [store    => 'E{K1} = "HUP"; E{K3} = "IGNORE"; out(ph(H));'],
  [incr     => 'E{K1}++; E{K2} .= "x"; out(ph(H));'],
  [slice_as => 'S{"K1", "K3"} = ("IGNORE", 4); out(ph(H));'],
  [map      => 'out(l(sort map { d($_) } H));'],
  [grep     => 'out(scalar(grep { defined } H));'],
  [sort     => 'out(l(sort { d($a) cmp d($b) } H));'],
  [foreach  => 'my @x; for my $e (H) { push @x, $e } out(p(@x));'],
  [foreach2 => 'my @x; for my ($k, $v) (H) { push @x, $k, $v } out(p(@x));'],
  [clear    => 'H = (); out(scalar(keys H));'],
  [undef    => 'undef H; out(scalar(keys H));'],
  [assign   => 'H = (K3 => 4); out(ph(H));'],
  [merge    => 'H = (H, K3 => 4); out(ph(H));'],
  [assign_n => 'my $n = (H = (K1 => 3, K3 => 4)); out($n, ph(H));'],
  [local    => 'my $x; { local H = (K3 => 4); $x = ph(H); } out($x, ph(H));'],
  [local_m  => 'my $x; { local H = (H, K3 => 4); $x = ph(H); } out($x, ph(H));'],
  [local_e  => 'my $x; { local E{K1} = 4; $x = ph(H); } out($x, ph(H));'],
  [return_l => 'my $f = sub { return H }; my @x = $f->(); out(p(@x));'],
  [return_s => 'my $f = sub { return H }; my $x = $f->(); out(d($x));'],
  [ref      => 'my $x = \H; out(ref($x), d($x->{K1}), scalar(keys %$x));'],
  [proto    => 'out(ph(H));'],
  [ternary  => 'my %x = (1 ? H : ()); out(ph(%x));'],
  [child    => 'print STDOUT ""; $| = 1; { local $ENV{K3} = 4; system("/bin/sh", "-c", "echo \"\$a/\$b/\$n\""); }', 'ENV'],
  [child_l  => '$| = 1; { local H = (H, K3 => 4); system("/bin/sh", "-c", "echo \"\$a/\$b/\$n\""); }', 'ENV'],
  [child_d  => '$| = 1; delete E{K1}; print `/bin/sh -c "echo \"\\\$a/\\\$b\""`;', 'ENV'],
);

# the arrays: A the array, E[i], S[..], V[..], L (`$#a')
my @A = (
  [my_a     => { set => 'my @a = (1, 2);', n => 'a' }],
  [ref_a    => { set => 'my $r = [1, 2];', a => '@$r', e => '$r->', s => '@$r', v => '%$r', l => '$#$r' }],
  [ARGV     => { set => '@ARGV = (1, 2);', n => 'ARGV' }],
  [INC_a    => { set => '@INC = (1, 2);', n => 'INC' }],
  [ISA      => { set => '@Kd::ISA = (1, 2);', n => 'Kd::ISA' }],
  [args     => { set => '@_ = (1, 2);', n => '_' }],
  [minus_a  => { set => '"xab" =~ /(b)/;', n => '-' }],
  [plus_a   => { set => '"xab" =~ /(b)/;', n => '+' }],
  [tied_a   => { set => 'tie my @a, "TA"; $a[0] = 1; $a[1] = 2;', n => 'a' }],
  [localed_a => { set => '@la = (9); local @la = (1, 2);', n => 'la' }],
  [empty_a  => { set => 'my @a;', n => 'a' }],
);
my @AC = (
  [l_array  => 'my @x = A; out(l(@x));'],
  [l_anon   => 'my $x = { A }; out(ph(%$x));'],
  [l_aref   => 'my $x = [ A, 5 ]; out(l(@$x));'],
  [l_args   => 'out(l(A));'],
  [l_push   => 'my @x = (0); push @x, A; out(l(@x));'],
  [scalar   => 'out(scalar(A), A + 0);'],
  [bool     => 'if (A) { out("T") } else { out("F") }'],
  [elem     => 'out(d(E[0]), d(E[-1]), d(E[7]));'],
  [slice    => 'out(l(S[0, 1]));'],
  [exists   => 'out(exists E[1] ? 1 : 0, exists E[7] ? 1 : 0);'],
  [map      => 'out(l(map { $_ . "m" } A));'],
  [grep     => 'out(scalar(grep { $_ > 1 } A));'],
  [foreach  => 'my @x; for my $e (A) { push @x, $e } out(l(@x));'],
  [alias    => '$_ .= "z" for A; out(pa(A));'],
  [push     => 'push A, 5; out(pa(A));'],
  [shift    => 'my $x = shift A; out(d($x), pa(A));'],
  [unshift  => 'unshift A, 5; out(pa(A));'],
  [splice   => 'my @x = splice(A, 0, 1, 8, 9); out(l(@x), pa(A));'],
  [clear    => 'A = (); out(scalar(A));'],
  [assign   => 'A = (A, 5); out(pa(A));'],
  [store    => 'E[1] = 6; out(pa(A));'],
  [local    => 'my $x; { local A = (A, 4); $x = pa(A); } out($x, pa(A));'],
  [return_s => 'my $f = sub { return A }; my $x = $f->(); out(d($x));'],
  [ref      => 'my $x = \A; out(ref($x), d($x->[0]), scalar(@$x));'],
);

sub cells {
  my @c;
  my $add = sub {
    my ($id, $row, $col, $o, $code) = @_;
    # a cell that asks a child process or a signal table is not the fork's to answer
    my $flags = join ',', 'rc01', $o->{solo} ? 'solo' : ();
    push @c, ClosedSet::cell(id => $id, set => 'hash-readers', name => $row, shape => $col, flags => $flags,
                             pre => $PRE, body => "$o->{set}\n$code\n");
  };
  for my $r (@H) {
    my ($rid, $o) = @$r;
    my %o = defined $o->{n} ? (h => "%$o->{n}", e => "\$$o->{n}", s => "\@$o->{n}", v => "%$o->{n}", %$o) : %$o;
    for my $c (@HC) {
      my ($cid, $code, $only) = @$c;
      next if $only && $only ne $rid;
      $code =~ s/\bH\b(?!=|>)/$o{h}/g;
      $code =~ s/\bE\{/$o{e}\{/g;
      $code =~ s/\bS\{/$o{s}\{/g;
      $code =~ s/\bV\{/$o{v}\{/g;
      $code =~ s/\bK([123])\b/$o{k}[$1 - 1]/g;
      $add->("h-$rid-$cid", $rid, "h-$cid", { %o, solo => $o{solo} || $only }, $code);
    }
  }
  for my $r (@A) {
    my ($rid, $o) = @$r;
    my %o = defined $o->{n} ? (a => "\@$o->{n}", e => "\$$o->{n}", s => "\@$o->{n}", v => "%$o->{n}", l => "\$#$o->{n}", %$o) : %$o;
    $o{l} = "\$#{$o->{n}}" if ($o->{n} // '') =~ /^[-+]$/;
    for my $c (@AC) {
      my ($cid, $code) = @$c;
      $code =~ s/\bA\b/$o{a}/g;
      $code =~ s/\bL\b/$o{l}/g;
      $code =~ s/\bE\[/$o{e}\[/g;
      $code =~ s/\bS\[/$o{s}\[/g;
      $code =~ s/\bV\[/$o{v}\[/g;
      $add->("a-$rid-$cid", $rid, "a-$cid", \%o, $code);
    }
  }
  return \@c;
}

ClosedSet::cli('hash-readers', \&cells);
