# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# MooShapes.pm -- the Moo classes of objchurn.pl --mode moo (the soak corpus,
# task #2945): the same objects as its plain Shape / Logged classes, built
# with Moo (`has` with lazy builders, BUILD, `extends`, `around`, DEMOLISH).
package MooShape;
use Moo;

has id   => (is => 'ro', required => 1);
has tags => (is => 'lazy');
has meta => (is => 'lazy');

sub _build_tags { my ($s) = @_; return [ map { "t$_" } 1 .. 1 + $s->id % 5 ] }
sub _build_meta { my ($s) = @_; return { n => $s->id, sq => ($s->id * $s->id) % 1009 } }
sub BUILD       { $main::made++ }
sub weight      { my ($s) = @_; my $w = $s->meta->{sq}; $w += length $_ for @{ $s->tags }; return $w }
sub DEMOLISH    { $main::destroyed++ }

package MooLogged;
use Moo;
extends 'MooShape';

has dir => (is => 'ro', required => 1);
has fh  => (is => 'lazy');

sub _build_fh {
    my ($s) = @_;
    my $file = $s->dir . '/obj-' . ($s->id % 50) . '.log';
    open my $fh, '>>', $file or die "objchurn: open $file: $!\n";
    print $fh 'object ', $s->id, "\n";
    return $fh;
}
sub BUILD    { my ($s) = @_; $s->fh }           # the file is opened at construction
around weight => sub { my ($orig, $s) = @_; return $s->$orig() + 7 };
sub DEMOLISH { my ($s) = @_; if ($s->{fh}) { close $s->{fh}; $main::closed++ } }

1;
