#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Unit tests for PCLDistPrereq -- the BUILT prerequisites' blibs that
# tools/run-dist-t.pl puts on PERL5LIB for a dist's run, as `make test` under
# the CPAN shell has them (task #3520).
#
# NOT part of the Pl/t gate (it measures a measurement tool).  Run it directly:
#   prove tools/t/dist-prereq.t
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use File::Path qw(make_path);
use FindBin;
use lib "$FindBin::RealBin/../lib";
use PCLDistPrereq;

my $tmp   = tempdir(CLEANUP => 1);
my $build = "$tmp/build";
my $dist  = "$build/My-Dist-1.0-0";

sub wfile { my ($p, $c) = @_; (my $d = $p) =~ s{/[^/]+\z}{}; make_path($d); open my $f, '>', $p or die "$p: $!"; print $f $c; close $f }
sub fake_build {
  my ($dir, $mod, $ver, $arch) = @_;
  (my $rel = "$mod.pm") =~ s{::}{/}g;
  wfile("$build/$dir/blib/lib/$rel", "package $mod;\nour \$VERSION = '$ver';\n1;\n");
  make_path("$build/$dir/blib/arch") if $arch;
}

# The dist requires: Fake::Xs 2.0 (box has 1.5; built 1.0 and 2.1),
# Fake::Ok 1.0 (box has 3 -- satisfied, nothing added), Fake::Gone 4 (box has
# none, built nowhere -- reported), and perl itself (never a module).
wfile("$dist/META.json", <<'J');
{ "name": "My-Dist", "version": "1.0",
  "prereqs": { "runtime": { "requires": { "perl": "5.006", "Fake::Xs": "2.0", "Fake::Ok": "1.0" } },
               "test":    { "requires": { "Fake::Gone": "4" } },
               "configure": { "requires": { "Fake::Cfg": "9" } } } }
J
fake_build('Fake-Xs-1.0-0', 'Fake::Xs', '1.0', 1);
fake_build('Fake-Xs-2.1-0', 'Fake::Xs', '2.1', 1);
fake_build('Fake-Ok-3-0',   'Fake::Ok', '3',   0);
# The dist's OWN blib never counts as a prerequisite's build.
fake_build('My-Dist-1.0-0', 'Fake::Gone', '5', 0);

my %box = ('Fake::Xs' => '1.5', 'Fake::Ok' => '3');
my ($added, $notes) = PCLDistPrereq::built_prereq_blibs(
  dist => $dist, build_root => $build, installed => sub { $box{$_[0]} });

is(scalar(@$added), 1, 'one prerequisite added: the one the box perl does not satisfy');
is($added->[0]{module}, 'Fake::Xs', '... Fake::Xs');
is($added->[0]{built}, '2.1', '... from the build whose version satisfies the requirement (not 1.0)');
is($added->[0]{dir}, "$build/Fake-Xs-2.1-0", '... that build dir');
is_deeply([PCLDistPrereq::perl5lib_dirs($added)],
          ["$build/Fake-Xs-2.1-0/blib/lib", "$build/Fake-Xs-2.1-0/blib/arch"],
          'PERL5LIB gets its blib/lib then blib/arch');
is(scalar(@$notes), 1, 'one requirement reported as built nowhere');
like($notes->[0], qr/^Fake::Gone 4: the box perl has none/, '... Fake::Gone (the dist\'s own blib is not a build of it)');
ok(!grep({ $_->{module} eq 'Fake::Cfg' } @$added) && !grep({ /Fake::Cfg/ } @$notes),
   'a CONFIGURE requirement is not a run-time one');

# A dist with no META adds nothing and reports nothing.
make_path("$build/Bare-0.1-0");
my ($a2, $n2) = PCLDistPrereq::built_prereq_blibs(
  dist => "$build/Bare-0.1-0", build_root => $build, installed => sub { undef });
is_deeply([$a2, $n2], [[], []], 'no META: nothing added, nothing reported');

# META.yml is read when there is no META.json.
wfile("$build/Yml-0.1-0/META.yml", "---\nname: Yml\nrequires:\n  Fake::Xs: 2.0\n");
my ($a3) = PCLDistPrereq::built_prereq_blibs(
  dist => "$build/Yml-0.1-0", build_root => $build, installed => sub { $box{$_[0]} });
is(join(',', map { "$_->{module}=$_->{built}" } @$a3), 'Fake::Xs=2.1', 'META.yml requires are read');

# ── THE CLOSURE of the fifth corpus (s551f, clauses 2-3 and 6 of the rule) ──
# A synthetic index and synthetic distribution facts: nothing is fetched.
require CPAN::Meta::Requirements;
sub req { my %r = @_; my $q = CPAN::Meta::Requirements->new; $q->add_string_requirement($_, $r{$_}) for keys %r; return $q }
my %CORE = ('Carp' => '1.54', 'Test::More' => '1.302199', 'strict' => '1.13');
our %INDEX = ('Carp' => 'X/XX/XAUTH/Carp-99.tar.gz', 'Aa::Mod' => 'A/AA/AAUTH/Aa-1.0.tar.gz', 'Bb::Mod' => 'B/BB/BAUTH/Bb-1.0.tar.gz',
             'Cc::Mod' => 'C/CC/CAUTH/Cc-1.0.tar.gz', 'Dd::Mod' => 'D/DD/DAUTH/Dd-1.0.tar.gz', 'Xs::Mod' => 'X/XS/XSAUTH/Xs-1.0.tar.gz',
             'Self::Mod' => 'S/SE/SAUTH/Self-1.0.tar.gz', 'Ee::Mod' => 'E/EE/EAUTH/Ee-1.0.tar.gz');
our %FACTS = (
  'Carp-99' => { requires => req() },
  'Aa'      => { requires => req('Bb::Mod' => 0) },             # Aa -> Bb -> Aa: a cycle
  'Bb'      => { requires => req('Aa::Mod' => 0, 'Carp' => 0) },
  'Cc'      => { requires => req('Xs::Mod' => 0) },             # Cc -> Xs (XS): two levels down from the candidate
  'Xs'      => { requires => req(), xs => ['Xs.xs'] },
  'Dd'      => { requires => req('Self::Mod' => 0) },           # a requirement on the candidate's own distribution
  'Ee'      => { requires => undef, no_meta => 1 },
);
my @asked;
sub dname { my ($p) = @_; my ($b) = $p =~ m{([^/]+)\.tar\.gz\z}; $b =~ s/-[0-9.]+\z// if $b ne 'Carp-99'; return $b }
sub clos {
  my (%req) = @_;
  @asked = ();
  return PCLDistPrereq::closure(requires => req(%req), self => 'S/SE/SAUTH/Self-1.0.tar.gz', core => \%CORE, perl => '5.040003',
    index => sub { $INDEX{ $_[0] } }, name => \&dname, max => 3,
    dist => sub { push @asked, dname($_[0]); return { xs => [], %{ $FACTS{ dname($_[0]) } } } });
}
my $c = clos('Carp' => '1.50', 'strict' => 0, 'Test::More' => 0);
is_deeply([$c->{order}, $c->{refusal}], [[], undef], 'closure: a requirement core satisfies (Carp 1.50, perl ships 1.54) adds nothing');
$c = clos('Carp' => '2');
is_deeply([map { $c->{names}{$_} } @{ $c->{order} }], ['Carp-99'], 'closure: a version above core\'s resolves to the index\'s distribution');
is($c->{refusal}, undef, 'closure: ... a pure one is admitted');
$c = clos('Aa::Mod' => 0);
is_deeply([map { $c->{names}{$_} } @{ $c->{order} }], ['Aa', 'Bb'], 'closure: a cycle (Aa -> Bb -> Aa) ends, each distribution once');
is_deeply([@asked], ['Aa', 'Bb'], 'closure: ... and each distribution\'s facts asked for once');
is_deeply([map { $c->{depth}{$_} } @{ $c->{order} }], [1, 2], 'closure: the depth of each (breadth-first)');
$c = clos('No::Such' => 0, 'Aa::Mod' => 0);
is($c->{refusal}, 'unresolved', 'closure: a module the index does not hold is `unresolved`');
is_deeply([$c->{culprits}, $c->{blame}], [['No::Such (required by the candidate)'], ['No::Such']], 'closure: ... named, and blamed on itself');
$c = clos('Cc::Mod' => 0, 'Aa::Mod' => 0);
is($c->{refusal}, 'xs-dep', 'closure: an XS distribution two levels down refuses the closure (`xs-dep`)');
is_deeply([$c->{culprits}, $c->{blame}], [['Xs'], ['Cc::Mod']], 'closure: ... the culprit Xs, blamed on the direct requirement Cc::Mod that pulls it in');
is_deeply([map { $c->{names}{$_} } @{ $c->{order} }], ['Aa', 'Cc', 'Bb', 'Xs'],
          'closure: THE ORDER of the @INC rule: breadth-first, a level by name (Aa Cc, then Bb Xs)');
$c = clos('Cc::Mod' => 0, 'No::Such' => 0);
is($c->{refusal}, 'unresolved', 'closure: the FIRST reason that applies: unresolved before xs-dep');
$c = clos('Dd::Mod' => 0);
is_deeply([[map { $c->{names}{$_} } @{ $c->{order} }], $c->{refusal}], [['Dd'], undef], 'closure: a requirement on the candidate\'s own distribution adds nothing');
$c = clos('Ee::Mod' => 0);
is($c->{refusal}, 'no-meta', 'closure: a distribution whose META cannot be read is `no-meta`');
$c = clos('Aa::Mod' => 0, 'Carp' => 9, 'Dd::Mod' => 0, 'Cc::Mod' => 0);
is($c->{refusal}, 'xs-dep', 'closure: xs-dep before too-large');
%FACTS = (%FACTS, Xs => { requires => req() });
$c = clos('Aa::Mod' => 0, 'Carp' => 9, 'Dd::Mod' => 0, 'Cc::Mod' => 0);
is_deeply([$c->{refusal}, $c->{culprits}], ['too-large', ['6 distributions, more than 3']], 'closure: more than max (Aa Bb Carp-99 Cc Dd Xs) distributions is `too-large`');
$c = clos('perl' => '5.042', 'Inline::C' => 0);
is_deeply([$c->{refusal}, $c->{blame}], ['unresolved', ['Inline::C']], 'closure: an Inline module the index does not hold is unresolved first');
$INDEX{'Inline::C'} = 'I/IN/INAUTH/Inline-C-1.0.tar.gz';
$FACTS{'Inline-C'} = { requires => req() };
$c = clos('perl' => '5.042', 'Inline::C' => 0);
is_deeply([$c->{refusal}, $c->{blame}], ['xs-dep', ['Inline::C']], 'closure: an Inline requirement is `xs-dep`');
# NOTHING BUILT (s553x): the refusal list without xs-dep.
sub clos_u {
  my ($max, %req) = @_;
  return PCLDistPrereq::closure(requires => req(%req), self => 'S/SE/SAUTH/Self-1.0.tar.gz', core => \%CORE, perl => '5.040003',
    index => sub { $INDEX{ $_[0] } }, name => \&dname, max => $max, refusals => \@PCLDistPrereq::UNBUILT_REFUSALS,
    dist => sub { return { xs => [], %{ $FACTS{ dname($_[0]) } } } });
}
{
  local %FACTS = (%FACTS, Xs => { requires => req('Bb::Mod' => 0), xs => ['Xs.xs'], build => 'no lib/ holding a .pm' },
                  Perl => { requires => req(), xs => ['perl'], perl_source => 1 }, Root => { requires => req(), build => 'no lib/ holding a .pm' });
  local %INDEX = (%INDEX, 'New::Core' => 'P/PE/PAUTH/Perl-9.tar.gz', 'Root::Mod' => 'R/RO/RAUTH/Root-1.0.tar.gz');
  my $u = clos_u(9, 'Cc::Mod' => 0);
  is_deeply([$u->{refusal}, [map { $u->{names}{$_} } @{ $u->{order} }], [map { $u->{names}{$_} } @{ $u->{unbuilt} }]], [undef, [qw(Cc Xs Bb Aa)], ['Xs']],
            'closure, nothing built: an XS distribution without a lib/ is no refusal, its requirements are followed, `unbuilt` names it');
  is_deeply($u->{asked}{ $INDEX{'Xs::Mod'} }, ['Xs::Mod'], 'closure: `asked` holds the modules the closure requires from it');
  $u = clos_u(9, 'Cc::Mod' => 0, 'Root::Mod' => 0);
  is_deeply([$u->{refusal}, $u->{culprits}], ['needs-build', ['Root']], 'closure, nothing built: needs-build still refuses a distribution without C files, and names it alone');
  $u = clos_u(9, 'Cc::Mod' => 0, 'New::Core' => 0);
  is_deeply([$u->{refusal}, $u->{unbuilt} && scalar @{ $u->{unbuilt} }], ['perl-source', 1], 'closure, nothing built: a module of perl itself above the core is `perl-source`');
  $u = clos_u(9, 'Inline::C' => 0, 'New::Core' => 0);
  is_deeply([$u->{refusal}, $u->{blame}], ['inline', ['Inline::C']], 'closure, nothing built: an Inline requirement is `inline`');
}
$c = clos('perl' => '5.042');
is_deeply([$c->{refusal}, $c->{blame}], ['perl-version', ['perl']], 'closure: a perl above the build\'s is `perl-version`');
$c = clos('perl' => '5.008');
is($c->{refusal}, undef, 'closure: a perl the build\'s satisfies is fine');

# meta_prereqs: the phases by name; a META.json without prereqs reads its 1.x keys.
wfile("$build/V1json/META.json", '{"name":"V1json","requires":{"Fake::A":"1"},"build_requires":{"Fake::B":"0"}}');
my ($mp, $mf) = PCLDistPrereq::meta_prereqs("$build/V1json");
is_deeply([$mp, $mf], [{ runtime => { 'Fake::A' => 1 }, build => { 'Fake::B' => 0 }, test => {} }, 'META.json'], 'meta_prereqs: a META.json in the 1.x keys');
wfile("$build/Badjson/META.json", '{ not json');
wfile("$build/Badjson/META.yml", "---\nname: Badjson\ntest_requires:\n  Fake::T: 3\n");
($mp, $mf) = PCLDistPrereq::meta_prereqs("$build/Badjson");
is_deeply([$mp->{test}, $mf], [{ 'Fake::T' => 3 }, 'META.yml'], 'meta_prereqs: a META.json that does not decode falls to META.yml (its test_requires read)');
my ($rq, undef, $nt) = PCLDistPrereq::phase_requirements("$dist", qw(runtime test));
is_deeply([sort $rq->required_modules], [qw(Fake::Gone Fake::Ok Fake::Xs perl)], 'phase_requirements: the phases asked for, merged (configure never)');

done_testing;
