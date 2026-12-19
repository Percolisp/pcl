# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

#
# mro - PCL shim (C3-only).
#
# The real `mro` is a core, partly-XS facility PCL cannot transpile.  PCL's
# object system is CLOS-backed and dispatches in C3 *always*, so this shim
# provides only what real consumers need — `mro::get_linear_isa` computed in C3
# from @ISA — and accepts `use mro` / `require mro`, and the C3 next-method
# family `next::method` / `next::can` / `maybe::next::method` (s552h, #6709;
# `_nextcan` at the end).  Perl's DFS default, the ability to switch
# ordering, and set_mro/get_mro/get_isarev are intentionally NOT emulated;
# see docs/not-supported.md ("mro pragma") and docs/mro-plan.md.  This is provisional
# and will be revisited if a real module is shown to depend on the missing parts.

package mro;
use strict;
use warnings;

our $VERSION = '1.29';

# `use mro;` / `use mro 'c3';` — no-op (PCL is C3 already).  Not exported.
sub import { }
sub unimport { }

# get_linear_isa($class [, $type]) -> arrayref of class names, $class first,
# in C3 order.  $type is accepted and ignored (PCL is always C3; a DFS request
# still returns C3 — documented divergence).
sub get_linear_isa {
    my ($class, $type) = @_;
    return [ @{ _c3_cached($class) } ];
}

# THE LINEARIZATION, KEPT (s552h, #6709): next::method asks for it on every
# call.  Validated on use, never invalidated (docs/method-lookup-eval-s534.md:
# an @ISA is written by too many paths for a writer to be trusted to say so):
# a class's C3 order is a function of the @ISA of exactly the classes in it,
# so an entry keeps those @ISA lists joined and is good while they read the
# same.  mro::method_changed_in / invalidate_all_method_caches need not touch
# it.  The answer is shared -- get_linear_isa hands out a copy.
my %C3_KEPT;
sub _c3_isa_key {
    no strict 'refs';
    my $key = '';
    for my $c (@{ $_[0] }) { $key .= join("\x00", @{"${c}::ISA"}) . "\x01" }
    return $key;
}
sub _c3_cached {
    my ($class) = @_;
    my $kept = $C3_KEPT{$class};
    return $kept->[0] if $kept && _c3_isa_key($kept->[0]) eq $kept->[1];
    my $linear = _c3_linearize($class);
    $C3_KEPT{$class} = [ $linear, _c3_isa_key($linear) ];
    return $linear;
}

# --- Tier 2, C3-only no-crash versions (t/mro files call these bare; an
# --- undefined-function abort would kill the whole file).  Values are
# --- honest for a C3-only world; DFS answers are a documented divergence.
sub get_mro { return 'c3' }             # PCL is always C3
sub set_mro { return }                  # ordering is not switchable — no-op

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

# CLOS has no perl-style method cache to poke.
sub invalidate_all_method_caches { return }
sub method_changed_in { return }

# Standard C3 linearization over @ISA:
#   L[C] = C  followed by  merge( L[P1], ..., L[Pn], [P1, ..., Pn] )
sub _c3_linearize {
    my ($class, $seen) = @_;
    no strict 'refs';

    # Recursive @ISA (a class inheriting from itself, directly or through a
    # cycle) must die like perl, not exhaust the stack (t/mro/recursion_c3.t).
    $seen = { %{ $seen || {} } };
    if ($seen->{$class}++) {
        die "Recursive inheritance detected in package '$class'\n";
    }

    my @parents = @{"${class}::ISA"};

    # Leaf class: just itself.
    return [$class] unless @parents;

    # ONE parent: merge(L[P], [P]) is L[P] itself (P heads L[P] and nothing
    # else is left to interleave), so L[C] = C, L[P] -- the merge loop below
    # would produce exactly that, at several times the cost.  The common
    # case, and next::method asks it on every call (s552h, #6709).
    return [$class, @{ _c3_linearize($parents[0], $seen) }] if @parents == 1;

    my @seqs = map { [ @{ _c3_linearize($_, $seen) } ] } @parents;
    push @seqs, [@parents];

    my @result = ($class);
    while (1) {
        @seqs = grep { scalar @$_ } @seqs;   # drop emptied sequences
        last unless @seqs;

        # Pick the first head that does not appear in the tail of any sequence.
        my $cand;
        for my $seq (@seqs) {
            my $head = $seq->[0];
            my $in_tail = 0;
            for my $s (@seqs) {
                for my $i (1 .. $#$s) {
                    if ($s->[$i] eq $head) { $in_tail = 1; last; }
                }
                last if $in_tail;
            }
            unless ($in_tail) { $cand = $head; last; }
        }

        die "Inconsistent hierarchy during C3 merge of '$class'\n"
            unless defined $cand;

        push @result, $cand;

        # Remove the chosen class from the head of every sequence.
        for my $seq (@seqs) {
            shift @$seq if @$seq && $seq->[0] eq $cand;
        }
    }

    return \@result;
}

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
# statement that called _nextcan, in mro.pm).  The linearization is kept
# (_c3_cached); the frames are walked on every call.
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
    my $linear = _c3_cached($class);
    my $i = 0;
    $i++ while $i < @$linear && $linear->[$i] ne $stash;
    no strict 'refs';
    for my $c (@$linear[$i + 1 .. $#$linear]) {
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
