#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# objchurn.pl -- the soak corpus's object churn (task #2945, s551b;
# docs/soak-test.md): objects created and dropped in a loop.  Each iteration
# makes --per-iter objects of a small class hierarchy (blessed hashes holding
# an array and a hash); every --fh-every-th object also opens a file in
# $SOAK_DIR (one of 50 names, appended to) and keeps the handle; a DESTROY
# closes that handle and counts.  The batch is dropped when the iteration's
# block ends -- perl destroys every object there and closes every handle.
# PCL is EXPECTED to differ (docs/not-supported.md ns-destroy-gc: DESTROY runs
# at program exit only; ns-escaping-filehandle: a handle that escapes its
# block is closed at a trigger or at exit): this program measures HOW MUCH --
# the descriptors at the peak, the memory slope.  `--mode moo` makes the same
# objects with Moo (`has`, a DEMOLISH that closes and counts).
#
# It stops after --iterations N, or at SIGTERM.  Progress: `SOAK <iterations>`
# on STDERR (see tools/soak.pl).  The last line on STDOUT is `RESULT ...`,
# the same under perl and PCL for the same --iterations: it holds what the
# objects COMPUTED, not the destructor counts, which are the listed
# difference and go to STDERR as `SOAK-INFO`.
use strict;
use warnings;
use Getopt::Long;
use FindBin;
use lib $FindBin::Bin;              # MooShapes.pm, for --mode moo

my %opt = (iterations => 0, mode => 'plain', 'per-iter' => 200, 'fh-every' => 10);
GetOptions(\%opt, 'iterations=i', 'mode=s', 'per-iter=i', 'fh-every=i')
    or die "usage: objchurn.pl [--iterations N] [--mode plain|moo] [--per-iter N] [--fh-every N]\n";
$opt{mode} =~ /^(?:plain|moo)$/ or die "objchurn: --mode is plain or moo, not $opt{mode}\n";
our $DIR = $ENV{SOAK_DIR} // die "objchurn: SOAK_DIR is not set\n";
our ($made, $destroyed, $closed) = (0, 0, 0);

package Shape;
sub new {
    my ($class, %a) = @_;
    my $id = $a{id};
    my $self = bless { id => $id, tags => [ map { "t$_" } 1 .. 1 + $id % 5 ],
                       meta => { n => $id, sq => ($id * $id) % 1009 } }, $class;
    $main::made++;
    return $self;
}
sub weight { my ($s) = @_; my $w = $s->{meta}{sq}; $w += length $_ for @{ $s->{tags} }; return $w }
sub DESTROY { $main::destroyed++ }

package Logged;
our @ISA = ('Shape');
sub new {
    my ($class, %a) = @_;
    my $self = Shape::new($class, %a);
    my $file = "$main::DIR/obj-" . ($a{id} % 50) . '.log';
    open my $fh, '>>', $file or die "objchurn: open $file: $!\n";
    print $fh "object $a{id}\n";
    $self->{fh} = $fh;
    return $self;
}
sub weight { my ($s) = @_; return $s->SUPER::weight() + 7 }
sub DESTROY {
    my ($s) = @_;
    if ($s->{fh}) { close $s->{fh}; $main::closed++ }
    $s->SUPER::DESTROY();
}

package main;

my ($stop, $i, $sum) = (0, 0, 0);
$SIG{TERM} = sub { $stop = 1; print STDERR "SOAK-SIG TERM $i\n" };
$SIG{HUP}  = sub { print STDERR "SOAK-SIG HUP $i\n" };
my ($plain_cls, $logged_cls) = ('Shape', 'Logged');
if ($opt{mode} eq 'moo') {
    require MooShapes;                    # beside this file: tools/soak/MooShapes.pm
    ($plain_cls, $logged_cls) = ('MooShape', 'MooLogged');
}

my $last = time;
while (!$stop) {
    $i++;
    {
        my @batch;
        for my $k (1 .. $opt{'per-iter'}) {
            my $id = ($i - 1) * $opt{'per-iter'} + $k;
            push @batch, $id % $opt{'fh-every'} ? $plain_cls->new(id => $id)
                                                : $logged_cls->new(id => $id, dir => $DIR);
        }
        $sum = ($sum + $_->weight) % 1_000_003 for @batch;
    }                                     # the batch is dropped here
    if ($i == 1 || time != $last) { print STDERR "SOAK $i\n"; $last = time }
    last if $opt{iterations} && $i >= $opt{iterations};
}

print STDERR "SOAK $i\n";
print STDERR "SOAK-INFO destructors: made=$made destroyed=$destroyed closed=$closed\n";
print "RESULT iterations=$i objects=$made sum=$sum mode=$opt{mode}\n";
unlink glob("$DIR/obj-*.log");
