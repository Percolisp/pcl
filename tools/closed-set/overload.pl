#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# overload.pl -- closed set B of batch s543ad (task #5740): EVERY overload key
# of the running perl's %overload::ops, by handler / fallback / nomethod /
# operand side / copy constructor, perl against PCL, one program per cell.
#
#   overload.pl static [OUT]       which keys PCL's runtime dispatches at all (a
#                                  read of cl/pcl-runtime.lisp's dispatch sites);
#                                  default OUT results/overload-static.tsv
#   overload.pl gen DIR            write the cells into DIR
#   overload.pl run DIR [--jobs N] [--out F] [--only ID,...]
#   overload.pl report RUN CAUSES OUT
#
# THE SET is %overload::ops (read at run time; every key of every category).
# The axes, from `perldoc overload` ("Magic Autogeneration", "Minimal Set of
# Overloaded Operations", "nomethod", "fallback", "Copy Constructor", "How
# Perl Chooses an Operator Implementation"):
#   own-L / own-R / own-RR     the key's own handler, the object on the left /
#                              on the right (swapped) / two classes, the RIGHT
#                              one holding the handler
#   own-LR                     two classes, both holding it (the left wins)
#   src-U / src-0 / src-1      the key absent, the operator(s) perl's table
#                              autogenerates it from present, fallback undef / 0 / 1
#   conv-U / conv-0 / conv-1   the key absent, only the conversions ("" 0+ bool)
#   none-U / none-1            the key absent and nothing it could come from
#   nm                         the key absent, `nomethod` present
#   copy / nocopy              a mutator on a SHARED object, with / without `=`
#   list                       the operator in list context (for `<>`)
# The WIDENED axes (s543af, the port of Perl_amagic_call decides them; the
# committed s543ad cells are unchanged, byte for byte):
#   inh-own                    the key's handler in a PARENT class (the object's
#                              class has no `use overload` of its own)
#   inh-fb0 / inh-fb1          `fallback => 0' / `=> 1' in the PARENT, the
#                              conversions in the child (no fallback key there)
#   inh-ovr0 / inh-ovr1        the child OVERRIDES the parent's fallback (child
#                              0 over parent 1 / child 1 over parent 0); the
#                              conversions in the parent
#   inh-nm                     `nomethod' in the PARENT; the child overloads
#                              something unrelated
#   fb-LR / fb-RL              two unrelated classes, both with the conversions,
#                              fallback 1 on the left and undef on the right /
#                              the reverse (perl's use_default_op reads BOTH)
#   chain                      the key's handler RETURNS an object of a second
#                              overloading class; the result is then stringified
#   noov                       `no overload KEY' after `use overload KEY => ...,
#                              '""' => ...'; then overload::Method / Overloaded
# The PLAIN-SCALAR object kind (s544a, #1006's open face; every other cell
# builds a hash or an array object): `bless \$v', its state IN the scalar, the
# mutator's handler changing the scalar in place.  Per mutator key (`++' `--'
# and the assignment variants):
#   sc-own1 / sc-own2          the key's own handler, no `=', the object held by
#                              ONE variable / by TWO (`my $c = $o; $c OP= 3')
#   sc-copy1 / sc-copy2        the same with a `=' copy constructor
#   sc-fb0 / sc-fb1            no `=', fallback 0 / 1, held by two
#   sc-nm                      `nomethod' only, held by two
#   sc-via                     `++' / `--' through `+=' / `-=', held by two
# Each handler logs (its key, the second argument, the swapped flag,
# nomethod's fourth argument, its call context) and returns a tag, so a cell
# prints WHICH handler ran, WITH WHAT, and whether its result was used as is.
# `~~` is OUT (docs/not-supported.md, given/when / smart match): listed, not run.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin";
use lib "$FindBin::Bin/../lib";
use ClosedSet;
use overload ();

my $HERE = $FindBin::Bin;

# ---------------------------------------------------------------- the keys
sub keys_by_cat {
  my %cat;
  for my $c (sort keys %overload::ops) {
    $cat{$_} = $c for split ' ', $overload::ops{$c};
  }
  return \%cat;
}

# The autogeneration SOURCE of a key (perldoc overload, "Magic
# Autogeneration": the priority-1 entry of each table row; abs needs one of
# each pair).  A key without a row has none.
my %SRC = (
  '0+' => ['""'], '""' => ['0+'], 'bool' => ['0+'],
  (map { $_ => ['""'] } 'int', '!', 'qr', '.', 'x', '<>', '-X'),
  '.=' => ['.'], 'x=' => ['x'],
  'neg' => ['-'], '-=' => ['-'], '--' => ['-'], 'abs' => ['<', 'neg'],
  (map { $_ => ['<=>'] } '<', '<=', '>', '>=', '==', '!='),
  (map { $_ => ['cmp'] } qw(lt le gt ge eq ne)),
  '+=' => ['+'], '++' => ['+'],
  (map { my $b = $_; ("$b=" => [$b]) } qw(* / % ** << >> & ^ | &. ^. |.)),
);

# What each handler returns (perl code over ($x, $y, $sw, $op)).
sub ret_of {
  my ($k) = @_;
  return '($sw ? -1 : 1)' if $k eq '<=>' || $k eq 'cmp';
  return '"S5"'   if $k eq '""';
  return '5'      if $k eq '0+';
  return '1'      if $k eq 'bool';
  return 'qr/b/'  if $k eq 'qr';
  return '\ "DS"' if $k eq '${}';
  return '[1, 2]' if $k eq '@{}';
  return '{ z => 1 }' if $k eq '%{}';
  return 'sub { "DC(@_)" }' if $k eq '&{}';
  return '\*STDOUT' if $k eq '*{}';
  return 'do { $x->[0]++; $x }' if $k eq '++';
  return 'do { $x->[0]--; $x }' if $k eq '--';
  return 'bless [ $x->[0] ], ref $x' if $k eq '=';
  return '"NM($op)"' if $k eq 'nomethod';
  (my $t = $k) =~ s/(["\\\$\@])/\\$1/g;
  return "\"R$t\"";
}

# The expression a cell evaluates for KEY with the object on SIDE.
sub expr_of {
  my ($k, $cat, $side) = @_;
  my $l = $side eq 'R' ? '3' : '$o';
  my $r = $side eq 'R' ? '$o' : $side =~ /^(LR|RR)$/ ? '$p' : '3';
  $l = '$o' if $side =~ /^(LR|RR)$/;
  return "atan2($l, $r)" if $k eq 'atan2';
  if ($cat eq 'with_assign' || $cat eq 'num_comparison' || $cat eq 'str_comparison'
      || $cat eq '3way_comparison' || ($cat eq 'binary' && $k !~ /=$/)) {
    return "$l $k $r";
  }
  if ($cat eq 'assign' || ($cat eq 'binary' && $k =~ /=$/)) {
    my $rhs = $side eq 'LR' || $side eq 'RR' ? '$p' : '3';
    return "my \$c = \$o; \$c $k $rhs; \$c";
  }
  return "-\$o" if $k eq 'neg';
  return "$k\$o" if $k eq '!' || $k eq '~' || $k eq '~.';
  return "$k(\$o)" if $cat eq 'func';
  return '$o ? "T" : "F"' if $k eq 'bool';
  return '"x$o"' if $k eq '""';
  return 'my @x = (0 .. 9); $x[$o]' if $k eq '0+';
  return '"abc" =~ $o ? "M" : "N"' if $k eq 'qr';
  return '$$o' if $k eq '${}';
  return 'join(",", @$o)' if $k eq '@{}';
  return 'join(",", sort keys %$o)' if $k eq '%{}';
  return '$o->(1)' if $k eq '&{}';
  return '*{$o}{NAME}' if $k eq '*{}';
  return $side eq 'list' ? 'my @l = <$o>; scalar(@l) . ":" . join(",", @l)' : '<$o>' if $k eq '<>';
  return '-e $o' if $k eq '-X';
  return 'my $c = $o; $c++; $c' if $k eq '++' && $side ne 'pre';
  return 'my $c = $o; ++$c; $c' if $k eq '++';
  return 'my $c = $o; $c--; $c' if $k eq '--' && $side ne 'pre';
  return 'my $c = $o; --$c; $c' if $k eq '--';
  die "no expression for key $k ($cat)\n";
}

my $HEAD = <<'EOP';
no warnings;
use Scalar::Util ();
our @LOG;
sub d {
  my $v = shift;
  return "U" if !defined $v;
  if (Scalar::Util::blessed($v)) {
    my $t = Scalar::Util::reftype($v);
    return "OBJ:" . ref($v) . ":" . ($t eq 'HASH' ? $v->{v} : $t eq 'ARRAY' ? $v->[0] : $t);
  }
  return "REF:" . ref($v) if ref $v;
  return "BIG" if $v =~ /^-?\d{7,}(\.\d+)?$/;
  return "'$v'";
}
sub H {
  my ($k, $ret) = @_;
  return sub {
    my ($x, $y, $sw, $op) = @_;
    push @LOG, "$k(" . d($y) . "," . d($sw) . (defined $op ? ",$op" : "") . ")"
             . (wantarray ? "L" : defined(wantarray) ? "S" : "V");
    return $ret->(@_);
  };
}
EOP

# The plain-scalar kind's HEAD: d() also shows a SCALAR object's value (the
# other cells keep $HEAD byte for byte).
(my $HEAD_SC = $HEAD) =~ s/\$t eq 'ARRAY' \? \$v->\[0\] : \$t\)/\$t eq 'ARRAY' ? \$v->[0] : \$t eq 'SCALAR' ? \$\$v : \$t)/
  or die "overload.pl: the HEAD's d() changed; update \$HEAD_SC\n";

my $TAIL = <<'EOP';
my $r = eval { EXPR };
if ($@) { print "DIED\n"; print STDERR "EVAL-ERR: $@" } else { print "R=", d($r), "\n" }
EXTRAprint "LOG=", join(" ", @LOG), "\n";
print "O=", d($o), "\n";
EOP

sub _q { my $k = shift; $k =~ s/([\\'])/\\$1/g; return $k }

# The `use overload` list of a class: handler keys + fallback.  %x (the
# widened axes only): isa => [PARENTS], ret => { KEY => perl code }, no => [KEYS]
# (a `no overload' after the use).  Without %x the text is the s543ad text.
sub _class {
  my ($pkg, $keys, $fb, $hashobj, %x) = @_;
  my $s = "package $pkg;\n";
  $s .= "our \@ISA = (" . join(", ", map { "'$_'" } @{ $x{isa} }) . ");\n" if $x{isa};
  my @pairs;
  for my $k (@$keys) {
    my $kq = _q($k);
    my $ret = ($x{ret} && exists $x{ret}{$k}) ? $x{ret}{$k} : ret_of($k);
    push @pairs, "'$kq' => main::H('$kq', sub { my (\$x, \$y, \$sw, \$op) = \@_; " . $ret . " })";
  }
  push @pairs, "fallback => $fb" if defined $fb;
  $s .= "use overload " . join(",\n  ", @pairs) . ";\n" if @pairs;
  $s .= "no overload " . join(", ", map { "'" . _q($_) . "'" } @{ $x{no} }) . ";\n" if $x{no};
  $s .= $x{scalar}  ? "sub new { my (\$c, \$v) = \@_; bless \\\$v, \$c }\n"
      : $hashobj    ? "sub new { my (\$c, \$v) = \@_; bless { v => \$v }, \$c }\n"
                    : "sub new { my (\$c, \$v) = \@_; bless [ \$v ], \$c }\n";
  return $s;
}

sub _cell {
  my (%o) = @_;   # key cat axis keys fb keys2 fb2 side [pkeys pfb ret no extra]
  my $k = $o{key};
  my $hashobj = $k eq '@{}' ? 1 : 0;
  my $src = "# closed-set cell: overload $k $o{axis}\n";
  $src .= "use feature 'bitwise';\n" if $k =~ /\.$|\.=$/ || $k eq '~.';
  $src .= $o{scalar} ? $HEAD_SC : $HEAD;
  my %lx;
  if ($o{pkeys}) {        # a PARENT class OP, which OL inherits from
    $src .= _class('OP', $o{pkeys}, $o{pfb}, $hashobj);
    $lx{isa} = ['OP'];
  }
  $lx{ret} = $o{ret} if $o{ret};
  $lx{no}  = $o{no}  if $o{no};
  $lx{scalar} = 1 if $o{scalar};
  $src .= _class('OL', $o{keys}, $o{fb}, $hashobj, %lx);
  $src .= _class('OM', $o{keys2} // ['neg'], $o{fb2}, $hashobj);
  $src .= "package main;\nmy \$o = OL->new(5);\nmy \$p = OM->new(7);\n";
  my $e = $o{held} ? held_expr($k, $o{held}) : expr_of($k, $o{cat}, $o{side});
  (my $t = $TAIL) =~ s/EXPR/$e/;
  my $extra = $o{extra} // '';
  $t =~ s/EXTRA/$extra/;
  $src .= $t;
  return $src;
}

# The widened axes (s543af): the cells perl's Perl_amagic_call decides and
# the s543ad read did not measure.  BIN / ASG as in cells().
my @CONV = ('""', '0+', 'bool');
my %DEREF = map { $_ => 1 } ('${}', '@{}', '%{}', '&{}', '*{}');
sub wide_axes {
  my ($k, $bin, $asg) = @_;
  my @conv = grep { $_ ne $k } @CONV;           # the conversions, minus the key itself
  my $unused = $k eq 'neg' ? 'abs' : 'neg';
  my %ax;
  $ax{'inh-own'}  = { keys => [], pkeys => [$k], side => 'L' };
  $ax{'inh-fb0'}  = { keys => [@conv], pkeys => [], pfb => 0, side => 'L' };
  $ax{'inh-fb1'}  = { keys => [@conv], pkeys => [], pfb => 1, side => 'L' };
  $ax{'inh-ovr0'} = { keys => [], fb => 0, pkeys => [@conv], pfb => 1, side => 'L' };
  $ax{'inh-ovr1'} = { keys => [], fb => 1, pkeys => [@conv], pfb => 0, side => 'L' };
  $ax{'inh-nm'}   = { keys => [$unused], pkeys => ['nomethod'], side => 'L' };
  if ($bin || $asg) {
    $ax{'fb-LR'} = { keys => [@CONV], fb => 1, keys2 => [@CONV], side => 'LR' };
    $ax{'fb-RL'} = { keys => [@CONV], keys2 => [@CONV], fb2 => 1, side => 'LR' };
  }
  if (!$DEREF{$k} && $k ne 'qr') {
    $ax{'chain'} = { keys => [$k], ret => { $k => 'OM->new(9)' }, keys2 => [@CONV], side => 'L',
                     extra => 'my $s = eval { defined $r ? "$r" : "U" }; print "S=", (defined $s ? $s : "DIED"), "\n";' . "\n" };
  }
  my $keep = $k eq '""' ? '0+' : '""';
  my $kq = _q($k);
  $ax{'noov'} = { keys => [$k, $keep], no => [$k], side => 'L',
                  extra => "print \"MO=\", (defined(overload::Method(\$o, '$kq')) ? \"M\" : \"U\"), (overload::Overloaded(\$o) ? 1 : 0), \"\\n\";\n" };
  return \%ax;
}

# The plain-scalar object kind (s544a): the axes of a MUTATOR key K (`++',
# `--', an assignment variant), each handler changing the scalar IN PLACE, so a
# cell shows whether the mutator ran on the object both variables hold or on
# a copy (perl copies a plain scalar ITSELF when there is no `=': gv.c's
# copy_amg case).  held = 1 / 2: the object held by one variable / by two.
sub scalar_axes {
  my ($k) = @_;
  my %ret = (
    '++' => 'do { ${$x}++; $x }',
    '--' => 'do { ${$x}--; $x }',
    '='  => 'do { my $c = ${$x}; bless \$c, ref $x }',
    'nomethod' => 'do { ${$x} = ${$x} + 100; "NM($op)" }',
  );
  my $mut = 'do { ${$x} = ${$x} + 10; $x }';      # every assignment variant
  my $own = $ret{$k} // $mut;
  my %ax = (
    'sc-own1'  => { keys => [$k],      held => 1, ret => { $k => $own } },
    'sc-own2'  => { keys => [$k],      held => 2, ret => { $k => $own } },
    'sc-copy1' => { keys => [$k, '='], held => 1, ret => { $k => $own, '=' => $ret{'='} } },
    'sc-copy2' => { keys => [$k, '='], held => 2, ret => { $k => $own, '=' => $ret{'='} } },
    'sc-fb0'   => { keys => [$k], fb => 0, held => 2, ret => { $k => $own } },
    'sc-fb1'   => { keys => [$k], fb => 1, held => 2, ret => { $k => $own } },
    'sc-nm'    => { keys => ['nomethod'], held => 2, ret => { nomethod => $ret{nomethod} } },
  );
  if ($k eq '++' || $k eq '--') {
    my $via = $k eq '++' ? '+=' : '-=';
    $ax{'sc-via'} = { keys => [$via], held => 2, ret => { $via => $mut } };
  }
  return \%ax;
}

# The expression of a plain-scalar cell: the mutator on $o itself (held by
# one variable) or on a second variable holding the same object.
sub held_expr {
  my ($k, $held) = @_;
  my $op = ($k eq '++' || $k eq '--') ? "$k" : " $k 3";
  return $held == 1 ? "\$o$op; \$o" : "my \$c = \$o; \$c$op; \$c";
}

sub _slug {
  my $k = shift;
  my %n = ('+' => 'plus', '-' => 'minus', '*' => 'mul', '/' => 'div', '%' => 'mod', '**' => 'pow',
           '<<' => 'shl', '>>' => 'shr', 'x' => 'x', '.' => 'dot', '&' => 'band', '|' => 'bor',
           '^' => 'bxor', '~' => 'bnot', '!' => 'not', '<' => 'lt_n', '<=' => 'le_n', '>' => 'gt_n',
           '>=' => 'ge_n', '==' => 'eq_n', '!=' => 'ne_n', '<=>' => 'ncmp', '""' => 'str', '0+' => 'num',
           '${}' => 'sderef', '@{}' => 'aderef', '%{}' => 'hderef', '&{}' => 'cderef', '*{}' => 'gderef',
           '<>' => 'iter', '-X' => 'ftest', '++' => 'inc', '--' => 'dec', '~~' => 'smart', '=' => 'copy',
           '&.' => 'sband', '|.' => 'sbor', '^.' => 'sbxor', '~.' => 'sbnot');
  my $s = $k;
  my $suffix = '';
  if (!exists $n{$s} && $s =~ /^(.+)=$/ && exists $n{$1}) { $s = $1; $suffix = '_as' }
  return ($n{$s} // ($s =~ s/\W/_/gr)) . $suffix;
}

sub cells {
  my $cat = keys_by_cat();
  my @c;
  for my $k (sort keys %$cat) {
    my $ct = $cat->{$k};
    next if $ct eq 'special';            # nomethod fallback = : the axes, not keys
    next if $k eq '~~';                  # OUT (given/when / smart match)
    my $bin = ($ct =~ /^(with_assign|num_comparison|str_comparison|3way_comparison)$/
               || ($ct eq 'binary' && $k !~ /=$/) || $k eq 'atan2') ? 1 : 0;
    my $asg = ($ct eq 'assign' || ($ct eq 'binary' && $k =~ /=$/)) ? 1 : 0;
    my %ax;
    $ax{'own-L'} = { keys => [$k], side => 'L' };
    if ($bin) {
      $ax{'own-R'}  = { keys => [$k], side => 'R' };
      $ax{'own-LR'} = { keys => [$k], keys2 => [$k], side => 'LR' };
      $ax{'own-RR'} = { keys => ['neg'], keys2 => [$k], side => 'RR' };
    }
    if ($asg) { $ax{'own-RR'} = { keys => ['neg'], keys2 => [$k], side => 'RR' } }
    if ($SRC{$k}) {
      for my $fb (['U', undef], ['0', 0], ['1', 1]) {
        $ax{"src-$fb->[0]"} = { keys => [@{ $SRC{$k} }], fb => $fb->[1], side => 'L', fbset => 1 };
      }
    }
    if ($k ne '""' && $k ne '0+' && $k ne 'bool') {
      for my $fb (['U', undef], ['0', 0], ['1', 1]) {
        $ax{"conv-$fb->[0]"} = { keys => ['""', '0+', 'bool'], fb => $fb->[1], side => 'L', fbset => 1 };
      }
    }
    $ax{'none-U'} = { keys => ['nomethod_unused_marker'], side => 'L' };
    $ax{'none-1'} = { keys => ['nomethod_unused_marker'], fb => 1, side => 'L', fbset => 1 };
    $ax{'nm'} = { keys => ['nomethod'], side => 'L' };
    $ax{'nm-R'} = { keys => ['nomethod'], side => 'R' } if $bin;
    if ($k eq '++' || $k eq '--') {
      $ax{'copy'}   = { keys => [$k, '='], side => 'L' };
      $ax{'nocopy'} = { keys => [$k], side => 'L' };
      $ax{'pre'}    = { keys => [$k, '='], side => 'pre' };
    }
    if ($asg) {
      $ax{'copy'} = { keys => [$k, '='], side => 'L' };
    }
    $ax{'list'} = { keys => [$k], side => 'list' } if $k eq '<>';
    for my $a (sort keys %ax) {
      my $x = $ax{$a};
      # the "nothing" class must still be overloaded (a use overload with a key
      # the operator never asks): `neg` unless the cell is about neg itself
      my @keys = map { $_ eq 'nomethod_unused_marker' ? ($k eq 'neg' ? 'abs' : 'neg') : $_ } @{ $x->{keys} };
      push @c, { id => 'o-' . _slug($k) . "-$a", set => 'overload', name => $k, shape => $a,
                 src => _cell(key => $k, cat => $ct, axis => $a, keys => \@keys, fb => $x->{fb},
                              keys2 => $x->{keys2}, side => $x->{side}) };
    }
    # the widened axes (s543af), after the committed ones: an `--only` /
    # `--set wide` run can take them alone
    my $w = wide_axes($k, $bin, $asg);
    for my $a (sort keys %$w) {
      my $x = $w->{$a};
      push @c, { id => 'o-' . _slug($k) . "-$a", set => 'overload', name => $k, shape => $a,
                 src => _cell(key => $k, cat => $ct, axis => $a, keys => $x->{keys}, fb => $x->{fb},
                              keys2 => $x->{keys2}, fb2 => $x->{fb2}, side => $x->{side},
                              pkeys => $x->{pkeys}, pfb => $x->{pfb}, ret => $x->{ret},
                              no => $x->{no}, extra => $x->{extra}) };
    }
    # the plain-scalar object kind (s544a), after the widened axes
    if ($asg || $k eq '++' || $k eq '--') {
      my $s = scalar_axes($k);
      for my $a (sort keys %$s) {
        my $x = $s->{$a};
        push @c, { id => 'o-' . _slug($k) . "-$a", set => 'overload', name => $k, shape => $a,
                   src => _cell(key => $k, cat => $ct, axis => $a, keys => $x->{keys}, fb => $x->{fb},
                                side => 'L', ret => $x->{ret}, scalar => 1, held => $x->{held}) };
      }
    }
  }
  return \@c;
}

sub cmd_gen {
  my ($dir) = @_;
  die "usage: overload.pl gen DIR\n" if !defined $dir;
  my $n = ClosedSet::write_cells($dir, cells());
  print "wrote $n cells into $dir\n";
}

# The static read: a key is DISPATCHED when its literal name is the operator
# argument of one of the runtime's dispatch entry points (a call of
# p-find-overload, a %with-*-overload / %def-overloaded-* form, the deref,
# assign, incdec, shift and conversion helpers).  Read, not run.
sub cmd_static {
  my ($out) = @_;
  $out //= "$HERE/results/overload-static.tsv";
  my $rt = ClosedSet::pcl_root() . "/cl/pcl-runtime.lisp";
  open my $fh, '<', $rt or die "$rt: $!";
  my $text = do { local $/; <$fh> };
  my %site;
  my $entry = qr/%with-binary-overload|%with-unary-overload|%def-overloaded-arith|%def-overloaded-cmp|%def-overloaded-str-cmp|%p-deref-overload-1|%p-deref-overload|p-find-overload|%p-assign-op|%compound-key-form|%p-incdec-overload|%p-shift|%p-conversion-handler|%p-conversion-value|%p-amagic-call/;
  while ($text =~ /\(($entry)\s+\(?\s*(?:[^\s"()]+\s+){0,3}"((?:[^"\\]|\\.)*)"/g) {
    my ($fn, $k) = ($1, $2);
    $k =~ s/\\(.)/$1/g;
    $site{$k}{$fn}++;
  }
  # the conversion fall-through list (%p-conversion-handler's derivation table)
  $site{$_}{'conversion-table'}++ for $text =~ /\(\(string= key "((?:[^"\\]|\\.)*)"\)/g;
  my $cat = keys_by_cat();
  my ($head, $code, $gen) = ClosedSet::tree_ids();
  open my $o, '>', $out or die "$out: $!";
  print $o "# closed-set B static read: tree $head, code $code, generation $gen, perl $^V, ", scalar(localtime), "\n";
  print $o "# a key is dispatched when its literal name is the operator argument of a dispatch entry point of cl/pcl-runtime.lisp\n";
  print $o "# key\tcategory\tdispatched\tsites\n";
  my $never = 0;
  for my $k (sort { $cat->{$a} cmp $cat->{$b} || $a cmp $b } keys %$cat) {
    my $kk = $k eq '""' ? '""' : $k;
    my $s = $site{$kk} // {};
    my $d = %$s ? 'yes' : ($k eq '~~' ? 'OUT' : 'NEVER');
    $never++ if $d eq 'NEVER';
    print $o join("\t", $k, $cat->{$k}, $d, join(',', map { "${_}x$s->{$_}" } sort keys %$s) || '-'), "\n";
  }
  print $o "# never dispatched: $never\n";
  close $o;
  print "wrote $out (never dispatched: $never)\n";
}

sub cmd_run {
  my ($dir, @rest) = @_;
  die "usage: overload.pl run DIR [--jobs N] [--out F] [--only ID,...]\n" if !defined $dir;
  my %o = (jobs => 1, out => "$HERE/results/overload-run.tsv");
  while (@rest) {
    my $k = shift @rest;
    if    ($k eq '--jobs') { $o{jobs} = shift @rest }
    elsif ($k eq '--out')  { $o{out} = shift @rest }
    elsif ($k eq '--only') { $o{only} = { map { $_ => 1 } split /,/, shift @rest } }
    else { die "unknown option $k\n" }
  }
  my $n = ClosedSet::run_cells(dir => $dir, jobs => $o{jobs}, out => $o{out}, only => $o{only});
  print "ran $n cells -> $o{out}\n";
}

sub cmd_report {
  my ($run, $causes, $out) = @_;
  die "usage: overload.pl report RUN CAUSES OUT\n" if !defined $out;
  my ($n, $rows) = ClosedSet::apply_causes(run => $run, causes => $causes, out => $out);
  my $cc = ClosedSet::class_counts($rows);
  print "classes: ", join(' ', map { "$_=$cc->{$_}" } sort keys %$cc), "\n";
  print "causes: ", join(' ', map { "$_=$n->{$_}" } sort { $n->{$b} <=> $n->{$a} } keys %$n), "\n";
}

my $cmd = shift @ARGV // '';
if    ($cmd eq 'static') { cmd_static(@ARGV) }
elsif ($cmd eq 'gen')    { cmd_gen(@ARGV) }
elsif ($cmd eq 'run')    { cmd_run(@ARGV) }
elsif ($cmd eq 'report') { cmd_report(@ARGV) }
else { die "usage: overload.pl static [OUT] | gen DIR | run DIR [--jobs N] | report RUN CAUSES OUT\n" }
