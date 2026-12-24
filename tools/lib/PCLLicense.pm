package PCLLicense;
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# The ONE definition of "a PCL code file" and of the license tag it carries
# (USER, s401: "License — same as Perl.  Tag all code files."  And: "Don't
# tag code files straight from the Perl distro!").  Two consumers, so the
# rules live here and nowhere else:
#   tools/tag-license          — inserts / normalises the tag (idempotent)
#   Pl/t/license-tag-01.t      — the gate row: every code file carries it,
#                                every named exclusion still exists.
#
# WHAT IS A CODE FILE: under the roots below, a file whose extension is
# .pm/.pl/.t/.lisp/.sh, or an extensionless file whose first line is a
# shebang; plus the named extras.  Data (.json/.md/.tsv/xs-pin) is not code.
#
# WHAT IS EXCLUDED, BY NAME AND WITH A REASON: whole trees that are not ours
# (perl's own t/ under perl-tests/, the CPAN dists under cpan-tests/) and the
# lib/ files that are perl-core / CPAN code carried with local edits — their
# authors' notices stay, and they are under the same terms already.

use strict;
use warnings;
use File::Find ();

our $HOLDER = 'the PCL authors';
our $YEARS  = '2025-2026';
our @TAG_LINES = (
  "Copyright (c) $YEARS $HOLDER",
  "This is free software; you can redistribute it and/or modify it under the",
  "same terms as the Perl 5 programming language system itself.",
  "SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later",
);
our $SPDX = $TAG_LINES[3];

# Roots scanned (relative to the checkout), and root-level extras.
# ir-conform/ holds the IR conformance corpus (s470bt): the `.pl` cases are
# OURS — small programs written here to pin one semantic each — so they carry
# the tag like any other code file.  Their `.expected` oracles, `.ir`
# snapshots and `.rules` files are DATA and have no code extension, so the
# scan below never reaches them.
# everyday/ holds the everyday-smoke corpus (s495e, task #2099): ordinary
# programs written HERE, one per file, so each is a code file like any other.
# Their `.expect` / `.rc` / `.stdin` oracles are DATA and have no code
# extension, so the scan below never reaches them.
our @ROOTS  = qw(Pl cl lib tools examples ir-conform everyday .claude/hooks);
our @EXTRAS = qw(docs/ppi-bug-report.t);

# Whole TREES never scanned under a scanned root, => reason.  Like %EXCLUDE
# every one must EXIST (the gate checks), so a pruned tree cannot outlive
# what it excuses.  cl/vendor/ is third-party source carried verbatim
# (s481a): upstream files are never tagged, the same rule perl-tests/ and
# cpan-tests/ get -- those are simply not in @ROOTS, but this one sits
# INSIDE a scanned root, so it needs a prune.
our %EXCLUDE_TREES = (
  "cl/vendor" => "third-party source carried verbatim (cl/vendor/README.md); upstream files are never tagged",
);

# Named exclusions => reason.  Every one must EXIST (the gate checks) so an
# exclusion cannot outlive the file it excuses.
our %EXCLUDE = (
  'lib/Data/Dumper.pm'      => 'perl core Data/Dumper.pm with its XS half added in Perl (see its header); perl\'s notice, same terms',
  'lib/IO/Handle.pm'        => 'perl core IO/Handle.pm with two subs changed (see its header); perl\'s notice, same terms',
  'lib/Math/BigInt/Calc.pm' => 'CPAN Math::BigInt::Calc 2.003002 carried verbatim; its authors\' notice, same terms',
);
# Whole trees never scanned (not ours): perl-tests/ (perl\'s own t/ files and
# test.pl), cpan-tests/ (CPAN distributions), vendor/ (PCL's PPI, s527a:
# upstream PPI's files under its own notice, same terms as Perl -- its
# LICENSE sits beside it), docs/ (prose; the one .t is an EXTRA), .suitelog*/.  (An empty untracked memory/ used to sit at the root
# and was named here too; it was removed in s481a.)

# A path (relative to the checkout) inside one of the pruned trees.
sub in_excluded_tree {
  my ($rel) = @_;
  for my $t (sort keys %EXCLUDE_TREES) {
    return 1 if $rel eq $t || index($rel, "$t/") == 0;
  }
  return 0;
}

sub _has_shebang {
  my ($path) = @_;
  open my $fh, '<:raw', $path or return 0;
  my $l = <$fh> // '';
  return $l =~ /^#!/ ? 1 : 0;
}

# THE ONE "is this a code file the license rule covers" predicate (#2958):
# a .pm/.pl/.t/.lisp/.sh, or an extensionless file with a shebang.  Both
# code_files (what --check requires) and tools/tag-license's explicit-FILE
# path ask it, so the two cannot disagree (a .md was stamped, s516).
sub is_code_path {
  my ($path) = @_;
  return 1 if $path =~ /\.(?:pm|pl|t|lisp|sh)$/;
  return ($path !~ m{[^/]*\.[^/]*$} && _has_shebang($path)) ? 1 : 0;
}

# Returns (\@code_files, \%excluded_seen) with paths relative to $root.
sub code_files {
  my ($root) = @_;
  my (@files, %seen_excl);
  # root-level scripts: extensionless with a shebang, or *.pl
  opendir my $dh, $root or die "opendir $root: $!";
  for my $e (sort readdir $dh) {
    next if $e =~ /^\./;
    my $p = "$root/$e";
    next unless -f $p;
    push @files, $e if $e =~ /\.pl$/ || ($e !~ /\./ && _has_shebang($p));
  }
  closedir $dh;
  for my $r (@ROOTS) {
    next unless -d "$root/$r";
    File::Find::find({ no_chdir => 1, wanted => sub {
      return unless -f $_;
      my $rel = substr($_, length($root) + 1);
      return if $rel =~ /~$/;
      return if in_excluded_tree($rel);
      return unless is_code_path($_);
      if ($EXCLUDE{$rel}) { $seen_excl{$rel} = 1; return }
      push @files, $rel;
    } }, "$root/$r");
  }
  push @files, grep { -f "$root/$_" } @EXTRAS;
  my %u; @files = sort grep { !$u{$_}++ } @files;
  return (\@files, \%seen_excl);
}

# Comment prefix for a file: Lisp gets ";;;; ", everything else "# ".
sub prefix_for {
  my ($path) = @_;
  return $path =~ /\.lisp$/ ? ';;;; ' : '# ';
}

# Where the tag block starts: after a shebang, an emacs mode line, or a
# transpiled-artifact gen stamp (";;; pcl: pipeline=… gen=…", line 1 by
# contract — Pl/t/artifact-staleness-01.t keys on it); else line 0.
sub insert_index {
  my ($lines) = @_;
  return 0 unless @$lines;
  my $l0 = $lines->[0];
  return 1 if $l0 =~ /^#!/;
  return 1 if $l0 =~ /^\s*(?:#|;+)\s*-\*-.*-\*-/;
  return 1 if $l0 =~ /^;;; pcl: pipeline=/;
  return 0;
}

# True when the file carries the exact current tag block within its first
# 8 lines.
sub has_tag {
  my ($path) = @_;
  open my $fh, '<:raw', $path or return 0;
  my @head; while (defined(my $l = <$fh>)) { push @head, $l; last if @head >= 8 }
  close $fh;
  my $pfx = prefix_for($path);
  my $want = join '', map { "$pfx$_\n" } @TAG_LINES;
  my $text = join '', @head;
  return index($text, $want) >= 0 ? 1 : 0;
}

1;
