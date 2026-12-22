# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCLDistPrereq -- the environment `make test` has under the CPAN shell, for a
# dist's own t/ run (task #3520).
#
# A dist test that runs a CHILD with `$^X` runs the box perl (under PCL `$^X`
# is the box perl by design, #2689), with that perl's own core modules.  When
# the dist requires a NEWER version of a module than the box perl ships
# (IO-Compress 2.214 wants Compress::Raw::Zlib 2.214; perl 5.40.3 ships
# 2.212), the CPAN shell has BUILT that prerequisite and `make test` runs with
# its blib on PERL5LIB -- so the child loads.  Without it every child dies at
# load and its rows say nothing about PCL (IO-Compress t/011-streamzip.t: 84
# rows).
#
# built_prereq_blibs() reproduces exactly that: for each requirement in the
# dist's META (runtime, build and test phases) that the box perl does NOT
# satisfy, the newest BUILT copy under the build root whose version does
# satisfy it.  A requirement the box perl satisfies adds nothing (the CPAN
# shell would not have built it either); one that is built nowhere is
# REPORTED, never fetched or built here.

package PCLDistPrereq;
use strict;
use warnings;
use JSON::PP ();
use Module::Metadata ();
use version ();
use File::Basename qw(basename);
use TAP::Parser::Source ();
use TAP::Parser::SourceHandler::Perl ();

# THE @INC RULE of a dist's own t/ run (s547a moved it here; rule 11): the
# directories a test file of the dist at DIST gets as -I, in this order --
# DIST/t/lib, then DIST/lib (unless no_dist_lib), then any extra directories
# (a dependency's lib/, the board's --inc) -- each only when it exists.  ONE
# rule for every runner that runs a dist's test file: tools/run-dist-t.pl (the
# board and its perl oracle), tools/board-timing.pl, and the corpus runner's
# dist layout (tools/everyday-smoke.pl --layout dist, through
# PCLEveryday::dist_command: the CPAN-R sample, tools/rosetta-corpus --corpus cpanr;
# since s551f the CPAN-D sample, whose `extra` is the dependency closure's lib/
# directories in closure order).
#   dist_inc_dirs(DIST, no_dist_lib => 0|1, extra => [DIR...]) -> (DIR...)
sub dist_inc_dirs {
  my ($dist, %a) = @_;
  my @inc = ("$dist/t/lib");
  push @inc, "$dist/lib" if !$a{no_dist_lib};
  push @inc, @{ $a{extra} || [] };
  return grep { -d } @inc;
}

# THE PERL SWITCHES of a dist's test file FILE (the CPAN-R rule's AMENDMENT 1,
# s547a; docs/rosetta-plan.md 9): what `make test` passes.  The standard
# harness reads the file's first line and passes the taint switch core
# TAP::Parser::SourceHandler::Perl->get_taint finds there (`-T` or `-t`);
# every other switch of a #! line perl applies by itself when it reads the
# script.  Without it perl dies at once on a `#!perl -T` file ("-T" is on the
# #! line, it must also be used on the command line).  Under taint perl
# ignores PERL5LIB and PERL5OPT, so the harness passes PERL5LIB's directories
# as -I switches AFTER the others, and PERL5OPT's words after those
# (TAP::Parser::SourceHandler::Perl::_mangle_switches); the same here.
#   dist_perl_switches(FILE, inc => [DIR...], perl5lib => P, perl5opt => O)
#     -> ('-T' | '-t', -I each inc DIR, -I each PERL5LIB DIR, PERL5OPT words)
#        or, with no taint switch, (-I each inc DIR) alone
# The inc DIRs are the rule's (dist_inc_dirs); the caller names them where
# the test runs (a copy).  ONE function for every runner of a dist's test
# file, perl's side and PCL's alike (PCL accepts -T / -t and says on STDERR
# that it applies no taint checks: docs/not-supported.md).
sub dist_perl_switches {
  my ($file, %a) = @_;
  my @inc = map { "-I$_" } @{ $a{inc} || [] };
  my $t = TAP::Parser::SourceHandler::Perl->get_taint(_first_line($file));
  return @inc if !defined $t;
  require Config;
  require Text::ParseWords;
  my $sep = $Config::Config{path_sep};
  return ("-$t", @inc, (map { "-I$_" } grep { length } split /\Q$sep\E/, $a{perl5lib} // ''),
          (defined $a{perl5opt} && length $a{perl5opt} ? Text::ParseWords::shellwords($a{perl5opt}) : ()));
}

# A script's first line as the harness reads it (TAP::Parser::Source's
# shebang: the first BLK_SIZE bytes, up to the first newline), without its
# process-wide cache: a corpus tool may judge two files at one path.
sub _first_line {
  my ($file) = @_;
  open my $fh, '<:raw', $file or die "PCLDistPrereq: cannot read $file: $!\n";
  defined(read $fh, my $buf, TAP::Parser::Source::BLK_SIZE()) or die "PCLDistPrereq: cannot read $file: $!\n";
  close $fh;
  return $buf =~ /(.*)/ ? $1 : undef;
}

# THE META READING (ONE reader for the requirements below and for the closure
# of the fifth corpus, s551f): a distribution's `requires` by phase, from
# META.json (core JSON::PP; its meta-spec 2 `prereqs`, or the 1.x keys a few
# META.json files carry), else META.yml (core CPAN::Meta::YAML; the 1.x keys
# `requires`, `build_requires`, and Module::Install's `test_requires`).  A
# META.json that does not decode falls to META.yml (kind 3's reading of
# "META.json, else META.yml").  Only `requires`: recommends, suggests,
# configure and develop are never read.
#   meta_prereqs(DIST) -> ({ runtime => {MOD => VERSION}, build => {...}, test => {...} }, FILE)
#                         or (undef, why)
my %V1_KEY = (runtime => 'requires', build => 'build_requires', test => 'test_requires');
sub meta_prereqs {
  my ($dist) = @_;
  my $from_v1 = sub {
    my ($meta) = @_;
    return { map { my $r = $meta->{ $V1_KEY{$_} }; ($_ => (ref $r eq 'HASH' ? { %$r } : {})) } keys %V1_KEY };
  };
  if (-f "$dist/META.json" && open my $fh, '<:raw', "$dist/META.json") {
    my $meta = eval { JSON::PP->new->utf8->decode(do { local $/; <$fh> }) };
    if (ref $meta eq 'HASH') {
      return ($from_v1->($meta), 'META.json') if ref $meta->{prereqs} ne 'HASH';
      my %p;
      for my $phase (keys %V1_KEY) {
        my $r = ref $meta->{prereqs}{$phase} eq 'HASH' ? $meta->{prereqs}{$phase}{requires} : undef;
        $p{$phase} = ref $r eq 'HASH' ? { %$r } : {};
      }
      return (\%p, 'META.json');
    }
  }
  if (-f "$dist/META.yml") {
    require CPAN::Meta::YAML;
    my $y = eval { CPAN::Meta::YAML->read("$dist/META.yml") };
    return ($from_v1->($y->[0]), 'META.yml') if $y && ref $y->[0] eq 'HASH';
  }
  return (undef, 'no META.json or META.yml that loads');
}

# The dist's requirements: { module => minimum version string ('0' = any) }.
sub requirements {
  my ($dist) = @_;
  my %req;
  my ($p) = meta_prereqs($dist);
  return \%req if !$p;
  for my $phase (qw(runtime build test)) {
    my $r = $p->{$phase};
    for my $m (keys %$r) {
      next if $m eq 'perl';
      my $v = $r->{$m};
      $v = '0' if !defined $v || $v eq '';
      $req{$m} = $v if !exists $req{$m} || _vcmp($v, $req{$m}) > 0;
    }
  }
  return \%req;
}

# The requirements of the PHASES asked for, merged as one
# CPAN::Meta::Requirements (core; it reads a range like ">= 1.2, < 2"):
#   phase_requirements(DIST, PHASE...) -> (REQ, FILE, \@notes) or (undef, why)
# A version string the module cannot read is taken as "any version" and noted.
sub phase_requirements {
  my ($dist, @phases) = @_;
  my ($p, $file) = meta_prereqs($dist);
  return (undef, $file) if !$p;
  require CPAN::Meta::Requirements;
  my $req = CPAN::Meta::Requirements->new;
  my @notes;
  for my $phase (@phases) {
    my $r = $p->{$phase} or die "phase_requirements: '$phase' is not runtime, build or test\n";
    for my $m (sort keys %$r) {
      my $v = $r->{$m};
      $v = '0' if !defined $v || $v eq '' || ref $v;
      next if eval { $req->add_string_requirement($m, $v); 1 };
      push @notes, "$phase requires $m '$v': not a version this reader takes; read as any version";
      $req->add_minimum($m, 0);
    }
  }
  return ($req, $file, \@notes);
}

# ── THE CLOSURE of the fifth corpus (s551f; the rule of the draw in
# briefs-and-rules-for-claude-subagents/s551/s551f-prompt.md, clauses 2-3 and
# 6; docs/rosetta-plan.md section 10) ────────────────────────────────────────
# A candidate's requirements (its runtime, build and test `requires`) are
# followed: a module the build's perl ships in a version that satisfies the
# requirement is CORE and adds nothing; any other module is resolved to its
# distribution through the pinned index, and that distribution's own RUNTIME
# requirements are followed in turn, to the fixed point.  The closure is the
# set of distributions reached (the candidate itself not counted), in the
# order of THE ONE @INC RULE: breadth-first from the candidate, a level's
# distributions by name.
#
#   closure(requires => REQ (the candidate's), self => PATH (the candidate's
#           index path: a requirement resolving to it is the candidate's own),
#           core => { MODULE => VERSION } (Module::CoreList of the perl),
#           perl => VERSION (that perl, for a `perl` requirement),
#           index => CODE(MODULE) -> PATH | undef,
#           name => CODE(PATH) -> the distribution's name (the order's ties),
#           dist => CODE(PATH) -> FACTS, max => N (too-large above it))
#   FACTS = { requires => REQ (its runtime) | undef, fail => 'dep-fetch' |
#             'dep-unpack' | undef, why => text, no_meta => 0|1,
#             xs => [FILE...], build => WHY | undef }
#   -> { order => [PATH...], depth => {PATH => N}, names => {PATH => NAME},
#        edges => {PATH => [PATH...]}, facts => {PATH => FACTS},
#        direct => {MODULE => PATH | undef}, unresolved => [[MODULE, WHO]],
#        inline => [[WHO, MODULE]], perl_above => [[WHO, RANGE]],
#        refusal => REASON | undef, culprits => [TEXT...], blame => [MODULE...] }
#
# THE REFUSAL is the first reason that applies, in clause 3's order with the
# two the clause is silent on placed where a closure cannot be known
# (@CLOSURE_REFUSALS).  BLAME names the candidate's DIRECT requirements whose
# own part of the closure holds a culprit: the module a user `use`s that
# makes the closure unfit (the build's road-map table).
our @CLOSURE_REFUSALS = qw(unresolved dep-fetch dep-unpack xs-dep needs-build no-meta too-large perl-version);
# THE SAME WITH NOTHING BUILT (s553x, the CPAN-X corpus): closure(refusals =>
# \@UNBUILT_REFUSALS).  A distribution with C files is no refusal: it is in the
# closure unpacked and UNBUILT (`unbuilt` in the result names it), so needs-build
# does not ask about it either (it puts on @INC what it has).  Of what xs-dep
# covered two reasons stay, in its place: `inline` (the closure requires an
# Inline module) and `perl-source` (a module the index gives to perl itself,
# above the core: facts perl_source).
our @UNBUILT_REFUSALS = map { $_ eq 'xs-dep' ? qw(inline perl-source) : $_ } @CLOSURE_REFUSALS;
sub closure {
  my (%a) = @_;
  for my $k (qw(requires core perl index name dist max)) { die "closure: no $k\n" if !defined $a{$k} }
  my $refusals = $a{refusals} || \@CLOSURE_REFUSALS;
  my $unbuilt = !grep { $_ eq 'xs-dep' } @$refusals;
  my (%depth, %names, %edges, %facts, %direct, %seen, @order, @unresolved, @inline, @perl_above, %asked);
  # The modules of REQ (required by WHO) that are not core, noting perl and Inline.
  my $need = sub {
    my ($req, $who) = @_;
    my @n;
    for my $m (sort $req->required_modules) {
      if ($m eq 'perl') {
        push @perl_above, [$who, $req->requirements_for_module('perl')] if !$req->accepts_module('perl', $a{perl});
        next;
      }
      push @inline, [$who, $m] if $m =~ /^Inline(?:::|\z)/;
      next if exists $a{core}{$m} && $req->accepts_module($m, $a{core}{$m} // 0);
      push @n, $m;
    }
    return @n;
  };
  my @front;
  for my $m ($need->($a{requires}, 'the candidate')) {
    my $p = $a{index}->($m);
    $direct{$m} = $p;
    if (!defined $p) { push @unresolved, [$m, 'the candidate']; next }
    next if defined $a{self} && $p eq $a{self};
    $asked{$p}{$m} = 1;
    push @front, $p if !$seen{$p}++;
  }
  for (my $d = 1; @front; $d++) {
    $names{$_} //= $a{name}->($_) for @front;
    my @level = sort { $names{$a} cmp $names{$b} || $a cmp $b } @front;
    @front = ();
    for my $p (@level) {
      $depth{$p} = $d;
      push @order, $p;
      my $f = $facts{$p} = $a{dist}->($p);
      next if !$f->{requires};    # its own requirements cannot be read: refused below
      my %e;
      for my $m ($need->($f->{requires}, $names{$p})) {
        my $q = $a{index}->($m);
        if (!defined $q) { push @unresolved, [$m, $names{$p}]; next }
        next if defined $a{self} && $q eq $a{self};
        $asked{$q}{$m} = 1;
        $e{$q} = 1 if $q ne $p;
        push @front, $q if !$seen{$q}++;
      }
      $edges{$p} = [sort keys %e];
    }
  }
  my %r = (order => \@order, depth => \%depth, names => \%names, edges => \%edges, facts => \%facts,
           direct => \%direct, unresolved => \@unresolved, inline => \@inline, perl_above => \@perl_above,
           # the modules the closure requires from each distribution, and (nothing built) the ones with C files
           asked => { map { ($_ => [sort keys %{ $asked{$_} }]) } keys %asked },
           unbuilt => [$unbuilt ? grep { @{ $facts{$_}{xs} || [] } && !$facts{$_}{perl_source} } @order : ()]);
  # The culprit DISTRIBUTIONS (paths) of each reason, and the culprit texts.
  my @by = (
    [unresolved     => [], [map { "$_->[0] (required by $_->[1])" } @unresolved]],
    ['dep-fetch'    => [grep { ($facts{$_}{fail} // '') eq 'dep-fetch' } @order]],
    ['dep-unpack'   => [grep { ($facts{$_}{fail} // '') eq 'dep-unpack' } @order]],
    ['xs-dep'       => [grep { @{ $facts{$_}{xs} || [] } } @order], [map { "$_->[1] (required by $_->[0])" } @inline]],
    ['inline'       => [], [map { "$_->[1] (required by $_->[0])" } @inline]],
    ['perl-source'  => [grep { $facts{$_}{perl_source} } @order]],
    ['needs-build'  => [grep { !$facts{$_}{fail} && defined $facts{$_}{build} && !($unbuilt && @{ $facts{$_}{xs} || [] }) } @order]],
    ['no-meta'      => [grep { !$facts{$_}{fail} && $facts{$_}{no_meta} } @order]],
    ['too-large'    => [], @order > $a{max} ? [scalar(@order) . " distributions, more than $a{max}"] : []],
    ['perl-version' => [], [map { "$_->[0] requires perl $_->[1]" } @perl_above]],
  );
  my %by = map { ($_->[0] => $_) } @by;
  for my $b (map { $by{$_} || die "closure: '$_' is not a refusal\n" } @$refusals) {
    my ($why, $paths, $texts) = @$b;
    next if !@$paths && !@{ $texts || [] };
    $r{refusal}  = $why;
    $r{culprits} = [(map { $names{$_} } @$paths), @{ $texts || [] }];
    $r{blame}    = _blame(\%r, $why, $paths, $a{max});
    last;
  }
  return \%r;
}

# The DIRECT requirements whose own part of the closure holds a culprit of WHY.
sub _blame {
  my ($r, $why, $paths, $max) = @_;
  my %reach;
  my $reach = sub {    # every path reachable from P, P included (a cycle is fine)
    my ($p) = @_;
    return $reach{$p} if $reach{$p};
    my %s = ($p => 1);
    my @todo = ($p);
    while (defined(my $x = shift @todo)) { for my $y (@{ $r->{edges}{$x} || [] }) { push @todo, $y if !$s{$y}++ } }
    return $reach{$p} = \%s;
  };
  my %who = map { ($_ => 1) } @$paths;    # culprit distributions
  my %name_of = reverse %{ $r->{names} };
  my @who_names = $why eq 'unresolved' ? map { $_->[1] } @{ $r->{unresolved} }
                : $why eq 'xs-dep' || $why eq 'inline' ? map { $_->[0] } @{ $r->{inline} }
                : $why eq 'perl-version' ? map { $_->[0] } @{ $r->{perl_above} }
                : ();
  $who{ $name_of{$_} } = 1 for grep { defined $name_of{$_} } @who_names;
  my @b;
  for my $m (sort keys %{ $r->{direct} }) {
    my $p = $r->{direct}{$m};
    if (!defined $p) { push @b, $m if $why eq 'unresolved'; next }
    if ($why eq 'too-large') { push @b, $m if keys %{ $reach->($p) } > $max; next }
    push @b, $m if grep { $who{$_} } keys %{ $reach->($p) };
  }
  # the candidate's own requirement (an Inline module, a perl above this one) blames nothing beyond itself
  push @b, map { $_->[1] } grep { $_->[0] eq 'the candidate' } @{ $r->{inline} } if $why eq 'xs-dep' || $why eq 'inline';
  push @b, 'perl' if $why eq 'perl-version' && grep { $_->[0] eq 'the candidate' } @{ $r->{perl_above} };
  my %u;
  return [grep { !$u{$_}++ } @b];
}

sub _vcmp {
  my ($a, $b) = @_;
  my ($va, $vb) = map { my $x = eval { version->parse($_) }; $x // version->parse('0') } $a, $b;
  return $va <=> $vb;
}

sub _file_version {
  my ($file) = @_;
  my $md = eval { Module::Metadata->new_from_file($file) } or return undef;
  my $v = $md->version;
  return defined $v ? "$v" : undef;
}

# Returns (\@added, \@notes): each added entry { module, required, built,
# installed, dir, lib, arch }; each note a one-line string for a requirement
# the box perl does not satisfy and no build satisfies.
#   dist       => the dist directory
#   build_root => where the CPAN shell builds (default ~/.cpan/build)
#   installed  => CODE(module) -> the box perl's version or undef (default:
#                 Module::Metadata over this perl's @INC; a test injects one)
sub built_prereq_blibs {
  my (%a) = @_;
  my $dist = $a{dist} // die "built_prereq_blibs: dist\n";
  my $root = $a{build_root} // "$ENV{HOME}/.cpan/build";
  my $inst = $a{installed} // sub {
    my $md = eval { Module::Metadata->new_from_module($_[0], collect_pod => 0) } or return undef;
    my $v = $md->version; return defined $v ? "$v" : undef;
  };
  my $self_name = basename($dist);
  my $req = requirements($dist);
  my (@added, @notes);
  for my $m (sort keys %$req) {
    my $want = $req->{$m};
    my $have = $inst->($m);
    next if defined $have && _vcmp($have, $want) >= 0;
    (my $rel = "$m.pm") =~ s{::}{/}g;
    my $best;
    for my $f (sort glob("$root/*/blib/lib/$rel")) {
      my $dir = substr($f, 0, length($f) - length("/blib/lib/$rel"));
      next if basename($dir) eq $self_name;
      my $v = _file_version($f) // '0';
      next if _vcmp($v, $want) < 0;
      $best = { dir => $dir, built => $v }
        if !$best || _vcmp($v, $best->{built}) >= 0;
    }
    if (!$best) {
      push @notes, sprintf "%s %s: the box perl has %s and no build under %s satisfies it",
        $m, $want, $have // 'none', $root;
      next;
    }
    push @added, { module => $m, required => $want, built => $best->{built},
                   installed => $have, dir => $best->{dir},
                   lib => "$best->{dir}/blib/lib",
                   (-d "$best->{dir}/blib/arch" ? (arch => "$best->{dir}/blib/arch") : ()) };
  }
  return (\@added, \@notes);
}

# The PERL5LIB entries for the added builds, each build dir once, in order.
sub perl5lib_dirs {
  my ($added) = @_;
  my (%seen, @d);
  for my $e (@$added) {
    for my $d (grep { defined } $e->{lib}, $e->{arch}) { push @d, $d if !$seen{$d}++ }
  }
  return @d;
}

1;
