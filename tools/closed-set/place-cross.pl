#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# place-cross.pl -- the cross-product grammar of ONE cluster, place-lowering
# (study s556p5, task #8509): every place FORM in every place POSITION, perl
# against PCL.  places.pl holds ATOMS x writers; here a form is an atom OR an
# atom under a WRAPPER (a construct that hands a place on), because the bugs
# the table missed are a place handed on by one construct to another.
#
#   place-cross.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT | lists
#
# Not in run-all (a study instrument: docs/details-plan-s556.md section 6; a run is about 0.15 CPU-hours).
#
# THE TWO LISTS WERE WRITTEN BEFORE THE FIRST RUN and are not edited after it.
# perl is the filter: a cell `perl -c' rejects is PERL-REFUSES, never compared.
use strict;
use warnings;
use FindBin;
my $ROOT;
BEGIN { $ROOT = $ENV{PLACE_CROSS_ROOT} // "$FindBin::Bin/../.." }
use lib "$ROOT/tools/closed-set", "$ROOT/tools/lib";
use ClosedSet;

my $PRE = <<'EOP';
use strict; no warnings; use List::Util ();
our ($os, @oa, %oh);
sub d { my $v = shift; return 'U' if !defined $v; my $t = ref $v; return "'$v'" if !$t; return '[' . join(',', map { d($_) } @$v) . ']' if $t eq 'ARRAY'; return '{' . join(',', map { "$_=" . d($v->{$_}) } sort keys %$v) . '}' if $t eq 'HASH'; return "REF:$t" }
sub dl { return '(' . join(',', map { d($_) } @_) . ')' }
sub dh { my %c = @_; return d(\%c) }
sub aw { $_[0] = 7; return }
sub aw2 { $_[1] = 7; return }
sub mw { $_[1] = 7; return }
sub pw($) { $_[0] = 7; return }
EOP

# ------------------------------------------------------------ LIST 1: the FORMS
# atoms: id => setup, place, reader [, SUB = the cell runs in a sub called with $v]
my @ATOM = (
  [my      => 'my $x = 12;',                              '$x',             'd($x)'],
  [our     => '$os = 12;',                                '$os',            'd($os)'],
  [capt    => 'my $x = 12; my $get = sub { $x };',        '$x',             'd($get->())'],
  [topic   => 'local $_ = 12;',                           '$_',             'd($_)'],
  [arg     => 'my $v = 12;',                              '$_[0]',          'd($v)', 'SUB'],
  [aelem   => 'my @a = (1, 12, 3);',                      '$a[1]',          'dl(@a)'],
  [aneg    => 'my @a = (1, 12, 3);',                      '$a[-2]',         'dl(@a)'],
  [avar    => 'my @a = (1, 12, 3); my $i = 1;',           '$a[$i]',         'dl(@a)'],
  [amiss   => 'my @a = (1);',                             '$a[2]',          'dl(@a)'],
  [helem   => 'my %h = (k => 12, j => 3);',               '$h{k}',          'dh(%h)'],
  [hvar    => 'my %h = (k => 12, j => 3); my $k = "k";',  '$h{$k}',         'dh(%h)'],
  [hmiss   => 'my %h = (j => 3);',                        '$h{zz}',         'dh(%h)'],
  [ohelem  => '%oh = (k => 12);',                         '$oh{k}',         'dh(%oh)'],
  [nested  => 'my %n;',                                   '$n{a}[1]{b}',    'dh(%n)'],
  [deref   => 'my $x = 12; my $sr = \$x;',                '$$sr',           'd($x)'],
  [derefb  => 'my $x = 12; my $sr = \$x;',                '${$sr}',         'd($x)'],
  [arrow   => 'my $ar = [1, 12];',                        '$ar->[1]',       'd($ar)'],
  [ddelem  => 'my $ar = [1, 12];',                        '$$ar[1]',        'd($ar)'],
  [harrow  => 'my $hr = {k => 12};',                      '$hr->{k}',       'd($hr)'],
  [hblock  => 'my $hr = {k => 12};',                      '${$hr}{k}',      'd($hr)'],
  [chain   => 'my $hr = {l => [12, 5]};',                 '$hr->{l}[0]',    'd($hr)'],
  [chmiss  => 'my $hr = {j => 3};',                       '$hr->{q}{w}',    'd($hr)'],
  [callel  => 'my $hr = {k => 12}; my $g = sub { $hr };', '$g->()->{k}',    'd($hr)'],
  [arylen  => 'my @a = (1, 12, 3);',                      '$#a',            'dl(@a)'],
  [substr  => 'my $x = "1234";',                          'substr($x, 0, 2)', 'd($x)'],
  [mysite  => '',                                         'my $m',          'd($m)'],
);
# wrappers: id => extra setup, text over P (the inner place), extra reader
my @WRAPPED = qw(my helem hmiss chain);           # the atoms every wrapper is put on
my @WRAP = (
  [paren   => '',                              '(P)'],
  [ternt   => 'my $c = 1; my $y = 34;',        '($c ? P : $y)',        'd($y)'],
  [ternf   => 'my $c = 0; my $y = 34;',        '($c ? $y : P)',        'd($y)'],
  [ternel  => 'my $c = 1; my %g = (e => 34);', '($c ? P : $g{f})',     'dh(%g)'],
  [asg     => '',                              '(P = 5)'],
  [ternasg => 'my $c = 1; my $y = 34;',        '($c ? P = 5 : $y)',    'd($y)'],
  [asgasg  => '',                              '((P = 5) = 6)'],
  [opasg   => '',                              '(P .= 5)'],
  [orasg   => '',                              '(P ||= 5)'],
  [incr    => '',                              '(++P)'],
  [do      => '',                              'do { P }'],
  [or      => 'my $y = 34;',                   '(P || $y)',            'd($y)'],
  [and     => 'my $c = 1;',                    '($c && P)'],
  [dor     => 'my $y = 34;',                   '(P // $y)',            'd($y)'],
  [local   => '',                              '(local P)'],
  [locasg  => '',                              '(local P = 5)'],
  [list    => 'my $y = 34;',                   '(P, $y)',              'd($y)'],
  [list2   => 'my $y = 34;',                   '($y, (P))',            'd($y)'],
  [lslice  => 'my $y = 34;',                   '(P, $y)[0]',           'd($y)'],
  [rep     => '',                              '((P) x 2)'],
  [scalar  => '',                              'scalar(P)'],
);
# aggregates, slices and lists as places, alone and under the same wrappers
my @AGG = (
  [arr      => 'my @a = (1, 12);',                         '@a',              'dl(@a)'],
  [hash     => 'my %h = (k => 12);',                       '%h',              'dh(%h)'],
  [arrd     => 'my $ar = [1, 12];',                        '@$ar',            'd($ar)'],
  [arrdb    => 'my $hr = {l => [12, 5]};',                 '@{ $hr->{l} }',   'd($hr)'],
  [arrpost  => 'my $ar = [1, 12];',                        '$ar->@*',         'd($ar)'],
  [hashd    => 'my $hr = {k => 12};',                      '%$hr',            'd($hr)'],
  [aslice   => 'my @a = (1, 12, 3);',                      '@a[0, 1]',        'dl(@a)'],
  [aslice1  => 'my @a = (1, 12, 3);',                      '@a[1]',           'dl(@a)'],
  [hslice   => 'my %h = (k => 12, j => 3);',               '@h{"k", "j"}',    'dh(%h)'],
  [hslicem  => 'my %h = (k => 12);',                       '@h{"k", "zz"}',   'dh(%h)'],
  [aslicer  => 'my $ar = [1, 12, 3];',                     '@$ar[0, 1]',      'd($ar)'],
  [hslicer  => 'my $hr = {k => 12, j => 3};',              '@{$hr}{"k", "j"}', 'd($hr)'],
  [hslicep  => 'my $hr = {k => 12, j => 3};',              '$hr->@{"k", "j"}', 'd($hr)'],
  [values   => 'my %h = (k => 12);',                       'values(%h)',      'dh(%h)'],
  [mylist   => '',                                         'my ($m, $o)',     'd($m) . d($o)'],
  [myarr    => '',                                         'my @m',           'dl(@m)'],
  [ternarr  => 'my @a = (1, 12); my @b = (3); my $c = 1;', '($c ? @a : @b)',  'dl(@a) . dl(@b)'],
  [ternsl   => 'my @a = (1, 12); my %h = (k => 3); my $c = 1;', '($c ? @a[0, 1] : @h{"k"})', 'dl(@a) . dh(%h)'],
  [asgarr   => 'my @a = (1, 12);',                         '(@a = (5, 6))',   'dl(@a)'],
  [asghash  => 'my %h = (k => 12);',                       '(%h = (k => 5))', 'dh(%h)'],
  [asgslice => 'my %h = (k => 12);',                       '(@h{"k", "j"} = (5, 6))', 'dh(%h)'],
  [asglist  => 'my ($x, %h) = (12);',                      '(($x, $h{k}) = (5, 6))',  'd($x) . dh(%h)'],
  [asgmyarr => 'my @a = (1, 12);',                         '(my @m = @a)',    'dl(@a) . dl(@m)'],
  [asgmy    => 'my $x = 12;',                              '(my $m = $x)',    'd($x) . d($m)'],
  [asgmyl   => 'my @a = (1, 12);',                         '(my ($m, $o) = @a)', 'dl(@a) . d($m) . d($o)'],
  [doarr    => 'my @a = (1, 12);',                         'do { @a }',       'dl(@a)'],
  [arrlist  => 'my @a = (1, 12); my %h = (k => 3);',       '(@a, $h{k})',     'dl(@a) . dh(%h)'],
  [locarr   => '@oa = (1, 12);',                           '(local @oa = (5, 6))', 'dl(@oa)'],
);

sub forms {
  my %atom = map { $_->[0] => $_ } @ATOM;
  my @f = @ATOM;
  for my $w (@WRAP) {
    my ($wid, $ws, $text, $wr) = @$w;
    for my $a (map { $atom{$_} // die "no atom $_\n" } @WRAPPED) {
      my ($as, $ap, $ar) = @$a[1 .. 3];
      ($ap, $as, $ar) = ('$os', '$os = 12;', 'd($os)') if $a->[0] eq 'my' && $wid =~ /^loc/;   # `local' takes no lexical
      (my $p = $text) =~ s/\bP\b/$ap/;
      push @f, ["$wid.$a->[0]", join(' ', grep { length } $as, $ws), $p, $wr ? "$ar . $wr" : $ar];
    }
  }
  return (@f, @AGG);
}

# -------------------------------------------------------- LIST 2: the POSITIONS
# id => code over PLACE; $R is the value; READ = the form's reader; $w a neighbour
my @POS = (
  [rscalar   => '$R = d(scalar(PLACE));'],
  [rlist     => 'my @l = PLACE; $R = dl(@l);'],
  [rsub      => '$R = dl(sub { PLACE }->());'],
  [assign    => 'PLACE = 7;'],
  [chained   => '$R = dl(PLACE = 7);'],
  [ascat     => 'PLACE .= 7;'],
  [asadd     => 'PLACE += 7;'],
  [asor      => 'PLACE ||= 7;'],
  [asdor     => 'PLACE //= 7;'],
  [lone      => '(PLACE) = (7, 8);'],
  [lfirst    => '(PLACE, $w) = (7, 8);'],
  [llast     => '($w, PLACE) = (7, 8);'],
  [lswap     => '(PLACE, $w) = ($w, PLACE);'],
  [ternpos   => '($w ? PLACE : $R) = 7;'],
  [local     => '{ local PLACE = 7; $R = READ; }'],
  [undef     => 'undef PLACE;'],
  [formy     => 'for my $e (PLACE) { $e = 7 }'],
  [fortopic  => 'for (PLACE) { s/^/z/ }'],
  [forpost   => '$_ .= 7 for PLACE;'],
  [formixed  => 'for my $e ($w, PLACE) { $e .= 7 }'],
  [forparen  => 'for my $e ((PLACE), $w) { $e .= 7 }'],
  [forvar    => 'for PLACE (7, 8) { $R .= READ }'],
  [forgrep   => '$_ .= 7 for grep { 1 } PLACE;'],
  [formap    => '$_ .= 7 for map { $_ } PLACE;'],
  [forsort   => '$_ .= 7 for sort { $a cmp $b } PLACE, $w;'],
  [map       => 'my @j = map { $_ .= 7 } PLACE; $R = dl(@j);'],
  [mapexpr   => 'my @j = map($_ .= 7, PLACE); $R = dl(@j);'],
  [mapparen  => 'my @j = map { $_ .= 7 } (PLACE, $w); $R = dl(@j);'],
  [mapref    => '$$_ .= 7 for map { \$_ } PLACE;'],
  [grep      => 'my @j = grep { $_ .= 7 } PLACE; $R = dl(@j);'],
  [grepparen => 'my @j = grep { $_ .= 7 } (PLACE, $w); $R = dl(@j);'],
  [first     => 'List::Util::first { $_ .= 7; 0 } PLACE;'],
  [arg       => 'aw(PLACE);'],
  [argsecond => 'aw2($w, PLACE);'],
  [argparen  => 'aw((PLACE));'],
  [argamp    => '&aw(PLACE);'],
  [argcode   => '$cr->(PLACE);'],
  [argmeth   => 'main->mw(PLACE);'],
  [argproto  => 'pw(PLACE);'],
  [postinc   => '$R = d(PLACE++);'],
  [preinc    => '$R = d(++PLACE);'],
  [subst     => '$R = d(PLACE =~ s/1/a/);'],
  [trans     => '$R = d(PLACE =~ tr/1/z/);'],
  [chomp     => '$R = chomp(PLACE);'],
  [chomplist => 'chomp(PLACE, $w);'],
  [chop      => '$R = chop(PLACE);'],
  [push      => 'push PLACE, 7;'],
  [pushd     => 'push @{ PLACE }, 7;'],
  [splice    => 'splice(PLACE, 0, 1, 7);'],
  [vivelem   => 'PLACE->{x} = 7;'],
  [ref       => 'my $ref = \PLACE; $$ref = 7;'],
  [refparen  => 'my @r = \(PLACE); $$_ = 7 for @r;'],
  [substr4   => 'substr(PLACE, 0, 1, "z");'],
  [substrl   => 'substr(PLACE, 0, 1) = "z";'],
);

sub cells {
  my @c;
  my @f = forms();
  for my $w (@POS) {
    my ($wid, $code) = @$w;
    for my $p (@f) {
      my ($pid, $setup, $place, $reader, $sub) = @$p;
      my $op = $code;
      $op =~ s/\bREAD\b/$reader/g;
      $op =~ s/\bPLACE\b/$place/g;
      $op = "(sub { $op })->(\$v);" if $sub;
      my $uses = ($code =~ /\$w\b/ ? "my \$w = 9; " : '') . ($code =~ /\$cr\b/ ? 'my $cr = sub { $_[0] = 7; return }; ' : '');
      my $body = "my \$R; $uses$setup\n$op\n"
               . "print 'R=', d(\$R), ' P=', $reader, " . ($code =~ /\$w\b/ ? "' w=', d(\$w), " : '') . "\"\\n\";\n";
      $body = "sub cell%N% {\n${body}return }\ncell%N%();\n";
      push @c, ClosedSet::cell(id => "x-$pid-$wid", set => 'placex', name => $pid, shape => $wid,
                               flags => 'rc01', pre => $PRE, body => $body);
    }
  }
  return \@c;
}

sub lists {
  my @f = forms();
  print "FORM\t$_->[0]\t$_->[2]\t$_->[1]\t$_->[3]\n" for @f;
  print "POSITION\t$_->[0]\t$_->[1]\t\t\n" for @POS;
  printf STDERR "%d forms (%d atoms, %d wrappers x %d atoms, %d aggregates) x %d positions = %d cells\n",
    scalar(@f), scalar(@ATOM), scalar(@WRAP), scalar(@WRAPPED), scalar(@AGG), scalar(@POS), @f * @POS;
  return;
}

ClosedSet::cli('placex', \&cells, lists => \&lists);
