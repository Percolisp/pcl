#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# WHAT IS THIS WORD? has ONE answerer, Pl::Bareword::kind (#7073, s556s1).
# Part 1: its answers, slot by slot.
use v5.20;
use strict;
use warnings;
use Test::More;
use FindBin;
use lib "$FindBin::Bin/../..";
use Pl::PExpr;
use Pl::Environment;
use Pl::Bareword;

# An environment that knows: a sub, a constant, an import, a sub of another
# package, a handle, a package.  Declarations stand in document 1.
my $env = Pl::Environment->new;
$env->add_declared_sub('above', 'main', { doc => 1, pos => [2, 1], end => [2, 20] });
$env->add_declared_sub('LATER', 'main', { doc => 1, pos => [9, 1], end => [9, 20] });
$env->add_declared_sub('SELF',  'main', { doc => 1, pos => [3, 1], end => [7, 1] });
$env->add_declared_sub('Other', 'Bar',  { doc => 1, pos => [2, 1], end => [2, 20] });
$env->add_prototype('KON', { params => [], min_params => 0, is_proto => 0 });
$env->add_prototype('imported', { params => [], min_params => -1, is_proto => 0, from_module => 1 });
$env->add_filehandle($_) for qw(fh BOTH);
$env->add_declared_sub('BOTH', 'main', { doc => 1, pos => [2, 1] });
$env->add_known_package('Pkg') if $env->can('add_known_package');
$env->known_packages->{Pkg} = 1;
my $site = { env => $env, at => { doc => 1, pos => [5, 1] } };

# slot => { word => answer }
my @want = (
    [ value     => above => 'call', LATER => 'string', SELF => 'string', Other => 'not-known',
                   'Bar::Other' => 'call', 'Foo::above' => 'not-known', KON => 'call', imported => 'call',
                   lc => 'call', 'CORE::lc' => 'call', last => 'call', NOPE => 'not-known', fh => 'not-known' ],
    [ quoted    => above => 'string', lc => 'string', 'Bar::Other' => 'call', 'Foo::above' => 'string' ],
    [ subscript => lc => 'call', study => 'call', above => 'call', LATER => 'string', nope => 'not-known' ],
    [ print     => above => 'call', KON => 'call', BOTH => 'call', fh => 'handle', LATER => 'handle', Other => 'not-known',
                   NOPE => 'handle', 'Foo::NOPE' => 'handle', nope => 'not-known', Nope => 'not-known' ],
    [ star      => above => 'call', fh => 'handle', NOPE => 'handle', nope => 'not-known', LATER => 'handle' ],
    [ user_star => above => 'call', fh => 'string', NOPE => 'string', nope => 'not-known' ],
    [ file      => above => 'call', fh => 'handle', NOPE => 'handle', nope => 'not-known' ],
    [ dup       => above => 'call', nope => 'handle' ],
    [ class     => above => 'call', LATER => 'class', Pkg => 'class', nope => 'class' ],
    [ invocant  => above => 'call', LATER => 'class', lc => 'call', fh => 'handle', Pkg => 'not-known' ],
    [ head      => above => 'call', lc => 'not-known', LATER => 'handle', nope => 'not-known' ],
    [ after     => Pkg => 'class', above => 'call', lc => 'call', if => 'call', Bar => 'class', Nope => 'not-known' ],
    [ after_new => Nope => 'class', NOPE => 'not-known', nope => 'not-known', 'My::Base' => 'class' ],
    [ sort      => lc => 'call', above => 'string', if => 'call' ],
    [ term      => time => 'call', KON => 'call', above => 'not-known', NOPE => 'not-known' ],
    [ term_caps => NOPE => 'call', nope => 'not-known' ],
    [ label     => LATER => 'label' ],
    [ leaf      => fh => 'handle', above => 'string' ],
);
for my $w (@want) {
    my ($slot, %e) = @$w;
    my %got = map { $_ => Pl::Bareword::kind($_, $slot, $site) } keys %e;
    is_deeply(\%got, \%e, "slot $slot");
}
is(Pl::Bareword::kind('nope', 'file', { %$site, in_eval => 1 }), 'not-known', 'a string eval cannot see the program\'s subs');
is(Pl::Bareword::kind('NOPE', 'file', { %$site, in_eval => 1 }), 'not-known', '... so capitals decide nothing there');
is(Pl::Bareword::kind('NOPE', 'print', {}), 'handle', 'bare tokens, no environment: the guess alone');
ok(!eval { Pl::Bareword::kind('x', 'nosuch', $site); 1 }, 'a slot the table does not hold dies');
like($@, qr/no slot 'nosuch'/, '... and names it');

done_testing;
