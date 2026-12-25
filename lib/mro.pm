# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

#
# mro - PCL shim.
#
# The real `mro` is partly XS.  What it computes is the runtime's own answer to
# "which classes does a lookup from this class search, in what order" -- the
# list every method call walks (docs/ir-spec.md 7, "The ancestors of a class",
# s555w) -- so this shim asks for it (builtin::linear_isa, builtin::class_mro:
# PCL's own names, not perl's) and computes nothing.  `use mro 'c3'' and
# mro::set_mro really switch a class's order.  Not emulated: get_isarev
# (docs/not-supported.md ns-mro).

package mro;
use strict;
use warnings;

our $VERSION = '1.29';

sub import { set_mro(scalar(caller), $_[1]) if $_[1] }

# get_linear_isa(CLASS [, KIND]) -> arrayref of class names, CLASS first, in
# KIND's order ('dfs', 'c3') or the class's own; UNIVERSAL is not in it.
sub get_linear_isa { return [ builtin::linear_isa($_[0], $_[1]) ] }
sub get_mro { return builtin::class_mro($_[0]) }
sub set_mro { builtin::class_mro($_[0], $_[1]); return }

# Reverse-ISA would need to enumerate every known package (live stash
# support, deferred — docs/not-supported.md §symbol-table hashes); an empty
# list keeps callers running.
sub get_isarev { return [] }

sub is_universal {
    my ($class) = @_;
    return 1 if $class eq 'UNIVERSAL';
    no strict 'refs';
    for my $u (@{"UNIVERSAL::ISA"}) {
        return 1 if $u eq $class;
    }
    return 0;
}

# A kept list is compared with the @ISA arrays at each use: nothing to drop.
sub invalidate_all_method_caches { return }
sub method_changed_in { return }

# --- next::method / next::can / maybe::next::method (task #6709, s552h) ---
# perl's own mro.pm layout: the three are plain Perl wrappers in the packages
# `next' and `maybe::next' over mro::_nextcan, which perl writes in XS
# (ext/mro/mro.xs __nextcan) and this shim in Perl over `caller'.  So, as in
# perl, they exist once `use mro' / `require mro' has run (Mojo::Base,
# Class::C3, MRO::Compat do it).  docs/not-supported.md ns-mro.
#
# _nextcan(SELF, THROW): the method NAME and the CLASS to resume after are the
# contextually enclosing method's -- walking OUT from the wrapper's caller:
# perl's loop counts two real named sub frames (the first is the wrapper
# itself, next::method / next::can / maybe::next::method, called from the
# method), skipping a sub named `__ANON__' and a frame that is no sub call
# (`(eval)').  A Sub::Util::set_subname name counts as a name: Mojo::Base's
# `weak => 1' attributes install an anonymous `new' named CLASS::_Base::new.
# Then the next class after that package in SELF's C3 linearization (always
# C3, perl's S_mro_get_linear_isa_c3, whatever the class's own mro) whose OWN
# package defines that name.  None: undef / the empty list, or with THROW
# perl's die, located as perl's XS croak is: at the wrapper's line (the
# statement that called _nextcan, in mro.pm).  The linearization is
# kept by the runtime; the frames are walked on every call.
sub _croak_at_wrapper {
    my @at = (caller 1)[1, 2];    # where _nextcan was called: the wrapper's line
    die "$_[0] at $at[0] line $at[1].\n";
}
sub _nextcan {
    my ($self, $throw_nomethod) = @_;
    my $class = ref($self) || $self;
    my ($fq, $found) = (undef, 0);
    for (my $i = 1; ; $i++) {
        my @c = caller($i);
        _croak_at_wrapper("next::method/next::can/maybe::next::method must be used in method context")
            if !@c;
        my $sub = $c[3];
        next if !defined $sub || $sub eq '(eval)' || $sub eq 'DB::sub';
        next if substr($sub, -10) eq '::__ANON__';
        if (++$found == 2) { $fq = $sub; last }
    }
    my $sep = rindex($fq, '::');
    _croak_at_wrapper("next::method/next::can/maybe::next::method cannot find enclosing method")
        if $sep < 0;
    my $stash = substr($fq, 0, $sep);
    my $name  = substr($fq, $sep + 2);
    my @linear = builtin::linear_isa($class, 'c3');
    my $i = 0;
    $i++ while $i < @linear && $linear[$i] ne $stash;
    no strict 'refs';
    for my $c (@linear[$i + 1 .. $#linear]) {
        return \&{"${c}::$name"} if defined &{"${c}::$name"};
    }
    _croak_at_wrapper("No next::method '$name' found for $class") if $throw_nomethod;
    return;
}

package    # perl's mro.pm hides it from PAUSE the same way
    next;

sub can { mro::_nextcan($_[0], 0) }

sub method {
    my $method = mro::_nextcan($_[0], 1);
    goto &$method;
}

package    # hide from PAUSE
    maybe::next;

sub method {
    my $method = mro::_nextcan($_[0], 0);
    goto &$method if defined $method;
    return;
}

1;
