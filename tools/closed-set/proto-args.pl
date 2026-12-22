#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# proto-args.pl -- closed set H (batch s553t): every PROTOTYPE x every KIND OF
# ARGUMENT x the call forms, perl against PCL.
#
#   proto-args.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: op.c Perl_ck_entersub_args_proto walks the prototype's
# characters against the argument OPS (perldoc perlsub "Prototypes"): `$' and
# `_' give scalar context, `\X' and `\[..]' a reference to the variable (an
# element and a dereference are one), `&' a sub, `*' a bareword as a string,
# `+' an array or a hash by reference; toke.c reads a call without parens as a
# named unary for one scalar slot, a list operator otherwise.  `&f(...)', a
# code reference and a method call bypass all of it.
#
# ROWS: the prototypes.  COLUMNS: FORM-ARG: paren `f(ARG)', bare `f ARG, 9'
# (what the 9 joins is the operand's extent), amp `&f(ARG)', cref
# `$c->(ARG)', meth `main->f(ARG)'.  The sub answers what it was handed: the
# count, each value, a reference's kind and content.  What perl refuses
# (`perl -c') is no cell.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;

my @PROTO = ('$', '@', '%', '&', '*', '\$', '\@', '\%', '\&', '\[$@%]', '_', '$;$', '$$', '$@', '&@', '\@\@', '+', '');

my $PRE = <<'EOP';
use strict; no strict 'refs'; no warnings;
our $gx = 'G'; my $x = 'X'; my @a = ('A', 'B'); my %h = (k => 'V');
my $s = \$x; my $r = \@a; my $hr = \%h; $_ = 'T';
open FH0, '<', '/dev/null';
sub two { return wantarray ? (1, 2) : 's' }
sub w { my $v = shift; return 'U' if !defined $v; my $t = ref $v;
  return $v if !$t; return 'REF(' . w($$v) . ')' if $t eq 'SCALAR' || $t eq 'REF';
  return '[' . join(',', map { w($_) } @$v) . ']' if $t eq 'ARRAY';
  return '{' . join(',', map { "$_=" . w($v->{$_}) } sort keys %$v) . '}' if $t eq 'HASH';
  return 'CODE(' . join(',', map { w($_) } $v->()) . ')' if $t eq 'CODE'; return $t }
sub ds { return @_ . ':' . join(',', map { w($_) } @_) }
EOP
$PRE .= "sub f$_($PROTO[$_]) { return ds(\@_) }\n" for 0 .. $#PROTO;

my @ARG = (
  [scalar  => '$x'],          [elem   => '$a[0]'],     [helem  => '$h{k}'],   [refelem => '$r->[1]'],
  [deref   => '$$s'],         [symref => '${"gx"}'],   [array  => '@a'],      [arrref  => '@$r'],
  [hash    => '%h'],          [hashref => '%$hr'],     [slice  => '@a[0, 1]'], [hslice => '@h{"k"}'],
  [call    => 'two()'],       [block  => '{ 5 }'],     [anon   => 'sub { 5 }'], [subref => '\&two'],
  [ampcall => '&two'],        [handle => 'FH0'],       [glob   => '*FH0'],    [myscalar => 'my $m'],
  [myarray => 'my @m'],       [list   => '7, 8'],      [none   => ''],        [const   => '7'],
  [refarr  => '\@a'],         [expr   => '$x . "y"'],
);
my %FORM = (
  bare => { map { $_ => 1 } qw(scalar elem refelem array hash call block anon handle myscalar list none const expr) },
  amp  => { map { $_ => 1 } qw(scalar array call none) },
  cref => { map { $_ => 1 } qw(scalar array call none) },
  meth => { map { $_ => 1 } qw(scalar array call none) },
);

sub cells {
  my @c;
  for my $i (0 .. $#PROTO) {
    my $f = "f$i";
    my %call = (
      paren => sub { "$f($_[0])" },
      bare  => sub { length $_[0] ? $_[0] =~ /^\{/ ? "$f $_[0] 9" : "$f $_[0], 9" : $f },
      amp   => sub { "&$f($_[0])" },
      cref  => sub { "\$c->($_[0])" },
      meth  => sub { "main->$f($_[0])" },
    );
    for my $form (qw(paren bare amp cref meth)) {
      for my $arg (@ARG) {
        next if $form ne 'paren' && !$FORM{$form}{ $arg->[0] };
        push @c, ClosedSet::cell(id => "a-$f-$form-$arg->[0]", set => 'proto-args', name => "($PROTO[$i])",
                                 shape => "$form-$arg->[0]", flags => 'rc01', pre => $PRE,
                                 body => "my \$c = \\&$f; my \@o = (" . $call{$form}->($arg->[1]) . ");\nprint join('|', map { w(\$_) } \@o), \"\\n\";");
      }
    }
  }
  return \@c;
}

ClosedSet::cli('proto-args', \&cells);
