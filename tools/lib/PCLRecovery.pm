package PCLRecovery;
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCLRecovery -- the ONE reading of a RECOVERY load's own lines, for the
# measurement runners that load the emitted CL with `pcl::p-load-with-recovery`
# (cl/pcl-test.lisp): tools/run-perl-suite.pl (the companion, since s434 #467)
# and tools/run-dist-t.pl (the CPAN board, since s550d #6371).  The sweep loads
# with recovery too and counts rows only; it reads no recovery line.
#
# The loader evaluates the file one top-level form at a time and prints, on the
# program's *error-output*:
#   ; PCL recovery: top-level form aborted (recovered): <condition>
#       -- one per form an uncaught error aborted; the load goes on;
#   ; PCL recovery: unreadable form, stopping: <condition>
#       -- the READER gave up: nothing after that point was even read;
#   ; PCL recovery: N top-level form(s) aborted in <path>
#       -- the closing count (not read here: the per-form lines are counted).
# A recovered die leaves no "Unhandled" / "debugger invoked" text, so without
# reading these lines a file that aborted a form would read as if it had not
# (DECIDED ## s434, the first trap); the reader's give-up returns quietly, so
# without the second it would read as a file that simply ended (the second).
#
# read_recovery($text) -> {
#     aborted    => N,        # the per-form "aborted (recovered)" lines
#     first      => TEXT,     # the FIRST one's condition, CLEANED, '' when N == 0
#     unreadable => TEXT|undef,  # the reader's give-up condition, CLEANED
#   }
# abort_text($r)      -> "aborted-forms:N: FIRST" ('' when N == 0)
# unreadable_text($r) -> "unreadable-form: WHY"   ('' when the reader did not give up)
#
# Both texts are what the companion has written into its signature column
# since s434 (and the board writes into its `*ABORT*` row's got column and the
# `*PLAN*` / `*FILE*` row's), so one condition reads the same in both
# populations.  CLEANED = stable between runs of the same tree: up to three
# lines of the condition (SBCL wraps "The function\nX\nis undefined." over
# three), cut where the run printed its next TAP or recovery line, a hex
# address (`HASH(0x55d4f3a2b1c8)`) to `0xN`, every digit run to `N`, white
# space to one space, a DEEP absolute path (two or more directory components)
# to its basename, then the companion's 90-character budget.
use strict;
use warnings;
use Exporter 'import';
our @EXPORT_OK = qw(read_recovery abort_text unreadable_text);

# The companion's signature budget (tools/run-perl-suite.pl): a condition is
# there to be NAMED, and a path or a backtrace can eat any length.
our $BUDGET = 90;

my $ABORT_RX = qr/; PCL recovery: top-level form aborted \(recovered\): /;

sub _clean {
  my ($t) = @_;
  # A hex address before the digit rule: digits alone would leave its letters
  # (`NxNdNfNaN...`), which differ between runs.  Measured s550d: no condition
  # in baselines/perl-suite-run.tsv's 132 aborted-forms signatures holds a hex
  # letter, so the companion's blessed text does not move.
  $t =~ s/\b0x[0-9a-fA-F]+/0xN/g;
  $t =~ s/[0-9]+/N/g;
  $t =~ s/\s+/ /g;
  # Collapse a DEEP absolute path to its basename.  Since the s435 flip the
  # commonest condition starts "PCL: statement not supported at <build-dir>/perl-N.N.N/t/op/substr.t
  # line N: ..." and the directory prefix alone overran the budget.  Two or
  # more directory components, and only where a path can START (whitespace or
  # an opening quote/paren), so a substitution in the quoted SOURCE TEXT
  # (`s/a/b/`) and a shallow "/dev/tty" are left alone.
  $t =~ s{(?<=[\s"'(])/(?:[^\s/"']+/){2,}}{}g;
  return substr($t, 0, $BUDGET);
}

sub read_recovery {
  my ($text) = @_;
  $text //= '';
  my %r = (aborted => 0, first => '', unreadable => undef);
  $r{aborted} = () = $text =~ /; PCL recovery: top-level form aborted/g;
  if ($r{aborted}) {
    # Up to three lines; stop at whatever the run printed next (TAP, a
    # diagnostic, or the next recovery line), or the text swallows a row.
    my ($first) = $text =~ /$ABORT_RX([^\n]*(?:\n[^\n]*){0,2})/;
    $first //= '';
    $first =~ s/\n(?:ok |not ok |1\.\.|#|;).*//s;
    $r{first} = _clean($first);
  }
  if ($text =~ /; PCL recovery: unreadable form, stopping: ([^\n]*)/) {
    $r{unreadable} = _clean($1);
  }
  return \%r;
}

sub abort_text {
  my ($r) = @_;
  return '' unless $r && $r->{aborted};
  return sprintf 'aborted-forms:%d%s', $r->{aborted},
                 length $r->{first} ? ": $r->{first}" : '';
}

sub unreadable_text {
  my ($r) = @_;
  return '' unless $r && defined $r->{unreadable};
  return "unreadable-form: $r->{unreadable}";
}

1;
