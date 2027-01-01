#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# WHAT IS THIS WORD? has ONE answerer, Pl::Bareword::kind (#7073, s556s1).
# Part 1: its answers, slot by slot.  Part 2: nobody else reads the knowledge it
# answers from, or guesses from a name's capitals.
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
    [ alone     => lc => 'call', study => 'call', above => 'call', LATER => 'string', nope => 'not-known' ],
    [ print     => above => 'call', KON => 'call', BOTH => 'call', fh => 'handle', LATER => 'handle', Other => 'not-known',
                   NOPE => 'handle', 'Foo::NOPE' => 'handle', nope => 'not-known', Nope => 'not-known' ],
    [ print_lone => above => 'call', KON => 'call', fh => 'handle', LATER => 'handle', study => 'call', lc => 'call',
                   NOPE => 'not-known', nope => 'not-known', 'Foo::NOPE' => 'not-known' ],
    [ star      => above => 'call', fh => 'handle', NOPE => 'handle', nope => 'not-known', LATER => 'handle' ],
    [ block     => above => 'call', fh => 'handle', LATER => 'handle', NOPE => 'not-known' ],
    [ user_star => above => 'call', fh => 'string', NOPE => 'not-known', nope => 'not-known' ],
    [ file      => above => 'call', fh => 'handle', NOPE => 'handle', nope => 'not-known' ],
    [ dup       => above => 'call', nope => 'handle' ],
    [ class     => above => 'call', LATER => 'class', Pkg => 'class', nope => 'class' ],
    [ invocant  => above => 'call', LATER => 'class', lc => 'call', fh => 'handle', Pkg => 'not-known' ],
    [ head      => above => 'call', lc => 'not-known', LATER => 'handle', nope => 'not-known' ],
    [ after     => Pkg => 'class', above => 'call', lc => 'call', if => 'call', Bar => 'class', Nope => 'not-known' ],
    [ after_new => Nope => 'class', NOPE => 'not-known', nope => 'not-known', 'My::Base' => 'class' ],
    [ after_caps => 'My::Base' => 'class', 'my::Base' => 'class', 'My::base' => 'not-known', fh => 'handle' ],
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

# PART 2, THE GUARD.  A second answerer needs what the first one knows: is there
# a sub, a handle, a package of this name, is the name in capitals.  So no line
# of Pl/ outside Pl::Bareword asks it.  (`get_prototype' is not on the list: it
# says how a CALL reads its operands, a question behind this one.)  A place that
# needs to know what a word is asks Pl::Bareword::kind, with a slot of its own
# in the table if no slot fits; it does not get a line in %ALLOWED.
my $KNOWLEDGE = qr{
    (?:->|\b)(?: is_filehandle | is_package | has_prototype | declared_sub_at_site ) \s* \(
  | \b(?: get_declared_subs | declared_subs ) \b
  | \\p\{Lu\} | \[A-Z\]\[A-Z
}x;
my %ALLOWED = (
  # the detector's table of the subs a unit declares: it lists, it asks no word
  'Pl/Parser2.pm' => 2,
);
sub deciders {
  my ($text) = @_;
  $text =~ s{^=\w.*?(?:^=cut\b|\z)}{ $& =~ tr!\n!!cdr }gemsx;      # POD
  my $n = 0;
  return grep { $_->[1] !~ m{^\s*\#} && $_->[1] =~ $KNOWLEDGE }
         map  { [ ++$n, $_ ] } split m{\n}, $text;
}
sub slurp { open my $fh, '<', $_[0] or die "$_[0]: $!"; local $/; return <$fh> }

my $root = "$FindBin::Bin/../..";
my (@files, %hits);
require File::Find;
File::Find::find({ no_chdir => 1, wanted => sub { push @files, $_ if m{\.pm\z} } }, "$root/Pl");
for my $file (sort @files) {
  (my $rel = $file) =~ s{\A\Q$root\E/}{};
  next if $rel =~ m{\APl/(?:Bareword|Environment)\.pm\z};     # the answerer, the store
  my @d = deciders(slurp($file));
  next if @d == ($ALLOWED{$rel} // 0);
  $hits{$rel} = [ map { "$rel:$_->[0]: $_->[1]" } @d ];
}
is(join("\n", map { @{ $hits{$_} } } sort keys %hits), '',
   'what a word is, is decided in Pl::Bareword only (#7073)');
cmp_ok(scalar @files, '>', 20, '... over the whole of Pl/');
# The guard sees an asker that comes back: the lines are the base's own.
is(scalar(deciders($_)), 1, "an asker restored is found: $_")
  for '  return 1 if !$same_pkg_only && $env->has_prototype($name);',
      '  next if $self->environment->is_filehandle($sub_name);',
      '  for my $s (@{ $env->get_declared_subs || [] }) {',
      '    && $c =~ /^[A-Z][A-Z0-9_]*\z/;';
is(scalar(deciders("# is_filehandle(\$x)\n\n=head2 is_package(\$n)\n\n=cut\n")), 0, 'a comment or POD is no asker');

done_testing;
