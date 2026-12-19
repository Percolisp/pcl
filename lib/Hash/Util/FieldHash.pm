# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).
#
# Hash::Util::FieldHash without XS (task #6634, batch s552c): perl's own
# FieldHash.pm is found, and its XSLoader::load died, so `use
# Hash::Util::FieldHash` stopped every program that keeps inside-out data
# (Mojo::DynamicMethods, HealthCheck, Mango) and the pure-Perl
# B::Hooks::EndOfScope.
#
# A FIELD HASH IS A HIDDEN TIE HERE (the pattern of lib/Hash/Util.pm): a hash
# whose REFERENCE keys are stored under the reference's id -- its address in
# decimal, Scalar::Util::refaddr, which PCL never gives to a second object (a
# monotonic counter: an id is stable for the object's life and never reused,
# so an entry can never be found by a later object).  The tie object holds the
# entries; `tied` answers undef for it, as in perl, where a field hash is magic
# and not a tie.  A tied hash's methods receive the subscript AS GIVEN, so a
# reference arrives as a reference wherever it is used (docs/tie-aggregates.md).
#
# What is perl's: fieldhash / fieldhashes / idhash / idhashes (the existing
# entries kept, a second call a no-op), id (a non-reference comes back
# unchanged), id_2obj (the object for the id of a REGISTERED object, else
# undef), register (dies "Attempt to register a non-ref"; returns the object);
# a reference STORED as a field-hash key registers its object (an idhash does
# not, a fetch or `exists` does not); keys are the ids, a plain string key is
# a plain key.
#
# NOT perl's (docs/not-supported.md ns-fieldhash-no-gc): perl deletes an
# object's entries from every field hash -- and the object from the registry --
# when the object is freed.  PCL has no reference counts (DESTROY runs at exit
# only), so an entry, and a registered object, stays until the program deletes
# it or exits: a long-running program that keys a field hash by objects it
# makes over and over keeps them all.  The registry's thread re-keying has no
# PCL counterpart (no threads).

package Hash::Util::FieldHash;

use strict;
use warnings;
use Scalar::Util ();

our $VERSION = '1.27';

use Exporter 'import';
our %EXPORT_TAGS = (
  'all' => [qw(fieldhash fieldhashes idhash idhashes id id_2obj register)],
);
our @EXPORT_OK = (@{ $EXPORT_TAGS{'all'} });

my %ob_reg;    # id -> the registered object (id_2obj)

sub id ($) {
  my ($r) = @_;
  return ref $r ? Scalar::Util::refaddr($r) : $r;
}

sub id_2obj ($) {
  my ($id) = @_;
  return undef if ref $id || !defined $id;
  return $ob_reg{$id};
}

sub register ($@) {
  my ($obj, @hashes) = @_;
  if (!ref $obj) {
    require Carp;
    Carp::croak('Attempt to register a non-ref');
  }
  $ob_reg{ Scalar::Util::refaddr($obj) } = $obj;
  return $obj;
}

# MODE 2 = a field hash (a stored reference key registers its object), 1 = an
# idhash.  A hash that is one already keeps its mode (perl's _fieldhash(H, 0)).
sub _make {
  my ($h, $mode) = @_;
  return unless ref $h && Scalar::Util::reftype($h) eq 'HASH';
  my $t = builtin::hidden_tie_object($h);
  return $h if ref $t && ref $t eq 'Hash::Util::FieldHash::_Hash';
  my @pairs = %$h;
  tie %$h, 'Hash::Util::FieldHash::_Hash', $mode;
  builtin::hide_tie($h);
  my $self = builtin::hidden_tie_object($h);
  while (@pairs) {
    my ($k, $v) = splice @pairs, 0, 2;
    $self->{d}{$k} = $v;
  }
  return $h;
}

sub fieldhash (\%) { return _make($_[0], 2) }
sub idhash (\%)    { return _make($_[0], 1) }
sub fieldhashes { map &fieldhash($_), @_ }
sub idhashes    { map &idhash($_), @_ }

package Hash::Util::FieldHash::_Hash;

sub TIEHASH {
  my ($class, $mode) = @_;
  return bless { m => $mode, d => {} }, $class;
}

sub _key {
  my ($key) = @_;
  return ref $key ? Scalar::Util::refaddr($key) : $key;
}

sub STORE {
  my ($self, $key, $value) = @_;
  if (ref $key) {
    my $id = Scalar::Util::refaddr($key);
    $ob_reg{$id} = $key if $self->{m} == 2;
    $key = $id;
  }
  $self->{d}{$key} = $value;
}

sub FETCH    { $_[0]{d}{ _key($_[1]) } }
sub EXISTS   { exists $_[0]{d}{ _key($_[1]) } }
sub DELETE   { delete $_[0]{d}{ _key($_[1]) } }
sub CLEAR    { %{ $_[0]{d} } = () }
sub FIRSTKEY { my $n = keys %{ $_[0]{d} }; each %{ $_[0]{d} } }
sub NEXTKEY  { each %{ $_[0]{d} } }
sub SCALAR   { scalar %{ $_[0]{d} } }

1;
