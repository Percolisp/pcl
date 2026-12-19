# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the CPAN module's pure-Perl backend adds a symbol by
# aliasing a scratch stash to the package's (`local *__ANON__:: = $stash`) and
# reading the glob back out of the stash hash; PCL's stash hashes are views,
# not the symbol table (docs/not-supported.md ns-live-stash-hashes), so every
# add_symbol died and namespace::clean, which adds one on each import, could
# not load (s552c, #6634).  This shim is found BEFORE @INC is searched; the
# real Package::Stash front and Module::Implementation still load and pick it
# (they try ::XS, which is not there, then ::PP).
#
# PCL's own implementation of the Package::Stash API, written for PCL from
# the module's documentation, in the spelling of symbolic references --
# `*{"PKG::NAME"}{SLOT}`, `*{"PKG::NAME"} = REF`, `delete ${"PKG::"}{NAME}`,
# `keys %{"PKG::"}` -- which PCL answers from the package itself.
#
# NOT perl's (docs/not-supported.md ns-package-stash-pp):
# * has_symbol('$x') and list_all_symbols('SCALAR') answer by "the package
#   scalar holds a DEFINED value" (perl: "the glob has a scalar slot", true
#   for a declared `our $x` that is undef, false for a name that is only a
#   sub until something reads its scalar);
# * remove_symbol / remove_glob of a name that is BOTH a sub and a package
#   variable removes the sub only (PCL's stash delete; the variable stays);
# * namespace() is the package's stash VIEW, a fresh copy at each call, not
#   the symbol table: a write into it is lost;
# * an anonymous stash (new with a hash reference) and add_symbol of an IO
#   slot with no value die naming the call.

package Package::Stash::PP;

use strict;
use warnings;
use Carp ();
use Scalar::Util ();

our $VERSION = '0.40';

my %SLOT_OF = ('$' => 'SCALAR', '@' => 'ARRAY', '%' => 'HASH', '&' => 'CODE', '' => 'IO');
my %SIGIL_OF = reverse %SLOT_OF;

sub new {
  my ($class, $package) = @_;
  if (!defined $package || (ref $package && Scalar::Util::reftype($package) ne 'HASH')) {
    Carp::confess('Package::Stash->new must be passed the name of the package to access');
  }
  if (ref $package) {
    Carp::confess('Package::Stash->new with a hash reference (an anonymous stash) is not'
                  . ' supported by PCL (docs/not-supported.md ns-package-stash-pp)');
  }
  if ($package !~ /\A[0-9A-Z_a-z]+(?:::[0-9A-Z_a-z]+)*\z/) {
    Carp::confess("$package is not a module name");
  }
  return bless { package => $package }, $class;
}

sub name {
  Carp::confess("Can't call name as a class method") if !Scalar::Util::blessed($_[0]);
  return $_[0]->{package};
}

sub namespace {
  Carp::confess("Can't call namespace as a class method") if !Scalar::Util::blessed($_[0]);
  no strict 'refs';
  return \%{ $_[0]->{package} . '::' };
}

# A variable spec -- '$foo', '@foo', '%foo', '&foo', 'foo' (the IO slot), or
# { name => ..., sigil => ..., type => ... } -- as (NAME, SIGIL, SLOT).
sub _spec {
  my ($spec) = @_;
  my ($name, $sigil, $slot);
  if (ref $spec eq 'HASH') {
    ($name, $sigil, $slot) = @{$spec}{qw(name sigil type)};
  }
  else {
    Carp::confess('You must pass a variable name') if !defined $spec || !length $spec;
    $sigil = substr($spec, 0, 1);
    if (exists $SLOT_OF{$sigil} && length $sigil) {
      $name = substr($spec, 1);
    }
    else {
      ($name, $sigil) = ($spec, '');
    }
    $slot = $SLOT_OF{$sigil};
  }
  Carp::confess('Variable names may not contain ::') if $name =~ /::/;
  return ($name, $sigil, $slot);
}

sub _fits {
  my ($value, $slot) = @_;
  my $rt = Scalar::Util::reftype($value);
  if ($slot eq 'SCALAR') {
    return !defined $rt || $rt eq 'SCALAR' || $rt eq 'REF' || $rt eq 'LVALUE'
        || $rt eq 'REGEXP' || $rt eq 'VSTRING';
  }
  return defined $rt && $rt eq $slot;
}

sub _empty_for {
  my ($slot, $self, $name) = @_;
  return [] if $slot eq 'ARRAY';
  return {} if $slot eq 'HASH';
  return \undef if $slot eq 'SCALAR';
  Carp::confess("Don't know how to vivify CODE variables") if $slot eq 'CODE';
  if ($slot eq 'IO') {
    require Symbol;
    my $io = Symbol::geniosym();
    return $io if defined $io;
    Carp::confess("Package::Stash add_symbol of the IO slot '$name' with no value is not"
                  . ' supported by PCL (docs/not-supported.md ns-package-stash-pp)');
  }
  Carp::confess("Unknown type $slot in vivication");
}

sub add_symbol {
  my ($self, $spec, $value, %opts) = @_;
  my ($name, $sigil, $slot) = _spec($spec);
  my $full = $self->{package} . '::' . $name;
  if (@_ > 2) {
    _fits($value, $slot) || Carp::confess("$value is not of type $slot");
    # the debugger's sub-line record (perldebguts), as the module keeps it
    if ($^P && ($^P & 0x10) && $sigil eq '&') {
      no warnings q{once};
      my $file = $opts{filename};
      my $first = $opts{first_line_num};
      (undef, $file, $first) = caller if !defined $file;
      my $last = $opts{last_line_num} || ($first ||= 0);
      $DB::sub{$full} = "$file:$first-$last";
    }
    no strict 'refs';
    no warnings 'redefine';
    *{$full} = ref $value ? $value : \$value;
  }
  else {
    no strict 'refs';
    *{$full} = _empty_for($slot, $self, $name);
  }
  return;
}

sub remove_glob {
  my ($self, $name) = @_;
  no strict 'refs';
  return delete ${ $self->{package} . '::' }{$name};
}

sub _exists {
  my ($self, $name) = @_;
  no strict 'refs';
  return exists ${ $self->{package} . '::' }{$name};
}

sub _has {
  my ($self, $name, $slot) = @_;
  no strict 'refs';
  my $full = $self->{package} . '::' . $name;
  return defined ${ *{$full}{SCALAR} } if $slot eq 'SCALAR';
  return defined *{$full}{$slot};
}

sub has_symbol {
  my ($self, $spec) = @_;
  my ($name, undef, $slot) = _spec($spec);
  return if !_exists($self, $name);
  return _has($self, $name, $slot) ? 1 : '';
}

sub get_symbol {
  my ($self, $spec, %opts) = @_;
  my ($name, undef, $slot) = _spec($spec);
  if (!_exists($self, $name)) {
    return undef if !$opts{vivify};
    $self->add_symbol($spec);
  }
  no strict 'refs';
  return *{ $self->{package} . '::' . $name }{$slot};
}

sub get_or_add_symbol {
  my $self = shift;
  return $self->get_symbol(@_, vivify => 1);
}

sub remove_symbol {
  my ($self, $spec) = @_;
  my ($name, undef, $slot) = _spec($spec);
  my %keep;
  for my $other (grep { $_ ne $slot } sort keys %SIGIL_OF) {
    my $o = { name => $name, sigil => $SIGIL_OF{$other}, type => $other };
    $keep{$other} = $self->get_symbol($o) if $self->has_symbol($o);
  }
  $self->remove_glob($name);
  for my $other (sort keys %keep) {
    next if !defined $keep{$other};
    $self->add_symbol({ name => $name, sigil => $SIGIL_OF{$other}, type => $other }, $keep{$other});
  }
  return;
}

sub list_all_symbols {
  my ($self, $slot) = @_;
  my @names = keys %{ $self->namespace };
  return @names if !defined $slot;
  return grep { !/::\z/ && _has($self, $_, $slot) } @names;
}

sub get_all_symbols {
  my ($self, $slot) = @_;
  return { %{ $self->namespace } } if !defined $slot;
  return { map { ($_ => $self->get_symbol({ name => $_, sigil => $SIGIL_OF{$slot}, type => $slot })) }
           $self->list_all_symbols($slot) };
}

1;
