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
# PCLEveryday::dist_command: the CPAN-R sample, tools/rosetta-corpus --corpus cpanr).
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

# The dist's requirements: { module => minimum version string ('0' = any) }.
sub requirements {
  my ($dist) = @_;
  my %req;
  my $add = sub {
    my ($m, $v) = @_;
    return if $m eq 'perl';
    $v = '0' if !defined $v || $v eq '';
    $req{$m} = $v if !exists $req{$m} || _vcmp($v, $req{$m}) > 0;
  };
  if (open my $fh, '<:raw', "$dist/META.json") {
    my $meta = JSON::PP->new->utf8->decode(do { local $/; <$fh> });
    my $pr = $meta->{prereqs} || {};
    for my $phase (qw(runtime build test)) {
      my $r = ($pr->{$phase} || {})->{requires} || {};
      $add->($_, $r->{$_}) for keys %$r;
    }
  } elsif (-f "$dist/META.yml") {
    require CPAN::Meta::YAML;
    my $y = CPAN::Meta::YAML->read("$dist/META.yml") or return {};
    my $meta = $y->[0] || {};
    for my $key (qw(requires build_requires test_requires)) {
      my $r = $meta->{$key} || {};
      $add->($_, $r->{$_}) for keys %$r;
    }
  }
  return \%req;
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
