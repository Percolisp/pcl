#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# interp-punct.pl -- CLOSED SET (batch s557u, #7650): every punctuation character
# behind a `$' and behind a `@' x the places it can stand in a text, perl
# against PCL.
#
#   interp-punct.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: toke.c S_scan_const (which `$' and `@' interrupt a text or a
# pattern) and S_scan_ident (which characters are a name).  PCL's answer is ONE
# table, Pl::InterpScan's %PUNCT_NAME (docs/interp-scan.md "The punctuation
# variables").
#
# ROWS: the two sigils x the 31 graphic ASCII characters that are no word
# character.  COLUMNS: mid `[$c]', word `[$cxy]', blank, end, idx `$c[1]', key
# `$c{k}', arrow `$c->[0]', here (a here-doc, before its line end), repl (a
# replacement) in text; rx* the same in a pattern, before `|' and `)', and
# rxsq in qr'...'.  What perl refuses is no cell.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my $PRE = <<'EOP';
no strict; no warnings;
my $pid = $$; my $o; my $s = 'q'; $_ = 'T';
sub show { my $t = shift; $t =~ s/\b$pid\b/PID/g; print "$t\n" }
EOP

# A delimiter that the text does not hold.
sub delim {
  my ($t) = @_;
  for my $d (qw(~ | ! : ; % = + / ^), ',') { return $d if index($t, $d) < 0 }
  die "no delimiter for $t";
}

sub cells {
  my @c;
  for my $sigil ('$', '@') {
    for my $c (grep { !/\w/ } map { chr } 0x21 .. 0x7E) {
      my $v   = "$sigil$c";
      my $add = sub {
        my ($shape, $body) = @_;
        push @c, ClosedSet::cell(id => sprintf('%s%02x-%s', $sigil eq '$' ? 's' : 'a', ord $c, $shape), set => 'interp-punct',
                                 name => $v, shape => $shape, flags => 'rc01', pre => $PRE, body => $body);
      };
      my %text = (mid => "[$v]", word => "[${v}xy]", blank => "a$v b", end => "a$v", idx => "a$v" . '[1]b',
                  key => "a$v" . '{k}b', arrow => "a$v" . '->[0]b');
      for my $n (sort keys %text) { my $d = delim($text{$n}); $add->($n, "show(qq$d$text{$n}$d);") }
      $add->('here', "show(<<E1);\nx$v\ny$v z\nE1");
      my $d = delim($v);
      $add->('repl', "\$s =~ s${d}q${d}[$v]$d; show(\$s);");
      my %rx = (rxmid => "a${v}b", rxend => "a$v", rxblank => "a$v b", rxidx => "a$v" . '[1]', rxkey => "a$v" . '{k}',
                rxbar => "a$v|b", rxgrp => "(a$v)");
      for my $n (sort keys %rx) { my $q = delim($rx{$n}); $add->($n, "show(qr$q$rx{$n}$q);") }
      $add->('rxsq', "show(qr'a$v');") if $c ne "'";
    }
  }
  return \@c;
}

ClosedSet::cli('interp-punct', \&cells);
