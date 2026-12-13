package PCLFaces;
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCLFaces -- THE FACES OF A FILE THAT DOES NOT TRANSPILE, read ONE way by
# every runner (s550c, task #6372 step 1).  Perl compiles the file and PCL
# does not produce runnable code for all of it, in one of three faces:
#
#   TRANSPILE-FAIL  pl2cl exited non-zero (the board: tools/run-dist-t.pl's
#                   own rc; a program run through `pcl`: the PCL_FACE_LOG
#                   record pl2cl writes, see pl2cl `_note_transpile_fail`)
#   EXHAUSTED       the generated code exhausted SBCL (the heap abort text on
#                   STDERR, the sample classes' EXHAUSTED test -- ONE regex)
#   a DROP          a statement the compiler could not lower: the transpile
#                   announces `PCL: statement dropped at F line N: ...` on
#                   STDERR (Pl/Parser.pm _announce_dropped_statement, a FIXED
#                   prefix); counted per file, as distinct sites
#
# and, for a file that ran NO rows and is none of the first two, DIED: the
# program died at load (a perl-shaped die, an unresolved module, ...).  Under
# the RECOVERY load (the board since s550d) a die at load exits 0, so DIED is
# read from the recovery's lines through PCLRecovery: aborted forms and no row.
# Such a file also has s550d's `*ABORT*` row; summary_line does not count DIED
# (the board's not-ok split counts the abort, once).
#
# The board carries the face in a zero-row file's `*FILE*` row's got column
# (tools/cpan-scoreboard.pl); every runner prints summary_line() once per run.
# A verdict never changes: a FAIL stays a FAIL -- this is what the FAIL is.
use strict;
use warnings;
use PCLRecovery ();   # the ONE reader of the recovery load's lines (#6371)

# THE heap / stack abort text (PCLRosetta::class_of's EXHAUSTED test and PCLReduce's
# runaway test read it here).  `stack is exhausted` is PCL's own one line for a
# stack that ran out (s551d, #2556: "PCL: recursion too deep (the control stack
# is exhausted) at F line N."); the binding stack's also matches `Binding stack`.
our $EXHAUSTED_RE = qr/Heap exhausted|Control stack exhausted|Binding stack|stack is exhausted/i;

# The fixed prefix of the transpile-time drop announcement.
our $DROP_RE = qr/^PCL: statement dropped at (.+?) line (\d+):/m;

# drop_count($text, ...) -> the number of DISTINCT drop sites announced in the
# texts (a statement is announced once per process; two texts -- a transpile's
# and a run's -- may both carry it).
sub drop_count {
  my %site;
  for my $t (@_) {
    next if !defined $t;
    $site{"$1 line $2"} = 1 while $t =~ /$DROP_RE/g;
  }
  return scalar keys %site;
}

# exhausted_line($text) -> the first line that carries the abort text, or undef.
sub exhausted_line {
  my ($t) = @_;
  return undef if !defined $t;
  for my $l (split /\n/, $t) { return $l if $l =~ $EXHAUSTED_RE }
  return undef;
}

# first_line($text) -> the first non-blank line, trimmed, or ''.  SBCL's load
# context (`While evaluating the form starting at line N, column 0` and the
# `  of #P"x.lisp":` that the message is glued to) is not a line of its own.
sub first_line {
  my ($t) = @_;
  return '' if !defined $t;
  for my $l (split /\n/, $t) {
    next if $l !~ /\S/ || $l =~ /^While evaluating the form /;
    $l =~ s/^\s*of #P"[^"]*":\s*//;
    $l =~ s/^\s+|\s+$//g;
    return $l if length $l;
  }
  return '';
}

# face(transpile_failed => BOOL, transpile_err => TEXT, stderr => TEXT,
#      rows => N, rc => N) -> (CLASS, DETAIL): CLASS is TRANSPILE-FAIL,
# EXHAUSTED, DIED or '' (DIED only for a file that ran no rows and either
# aborted a form under recovery or exited non-zero; '' = none of the faces).
# DETAIL is the line that says so.
sub face {
  my (%a) = @_;
  return ('TRANSPILE-FAIL', first_line($a{transpile_err})) if $a{transpile_failed};
  my $ex = exhausted_line($a{stderr});
  return ('EXHAUSTED', $ex) if defined $ex;
  return ('', '') if $a{rows} // 0;
  # Under the RECOVERY load (the board since s550d) a die at load exits 0: an
  # aborted form with no row printed IS the death; its detail is the abort's
  # FIRST condition as PCLRecovery cleans it (stable between runs).
  my $rec = PCLRecovery::read_recovery($a{stderr});
  if ($rec->{aborted}) {
    (my $why = $rec->{first}) =~ s/^\s+|\s+$//g;
    return ('DIED', $why);
  }
  return ('', '') if ($a{rc} // 0) == 0;
  # A recovery line never reaches a row: the reader's give-up is the
  # `*PLAN*` / `*FILE*` row's own suffix (tools/cpan-scoreboard.pl).
  return ('DIED', first_line(join "\n", grep { !/^; PCL recovery:/ } split /\n/, $a{stderr} // ''));
}

# summary_line(\%n) -> the ONE line every runner prints per run, from the counts
# { 'TRANSPILE-FAIL' => N, EXHAUSTED => N, drops => FILES-WITH-DROPS }.
sub summary_line {
  my ($n) = @_;
  return sprintf "FACES: transpile-fail %d, exhausted %d, files with drops %d",
    $n->{'TRANSPILE-FAIL'} // 0, $n->{EXHAUSTED} // 0, $n->{drops} // 0;
}

1;
