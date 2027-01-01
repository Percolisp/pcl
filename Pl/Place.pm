# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later
package Pl::Place;

# WHAT PLACE IS THIS EXPRESSION?  The compiler's ONE answerer (task #7072;
# docs/place-lowering-design-s557.md, docs/ir-spec.md "The place record").
#
#   my $p = Pl::Place::of($xo, $node_id);      # $xo: the Pl::PExpr with the tree
#
# perl's ops answer an SV, and some of them answer one that stands somewhere: a
# variable, an element, the operand a `||' chose.  The record says WHICH place an
# expression is; it emits nothing and decides nothing for a consumer.  How a
# place is read, aliased, ... is the emitter's table (ExprToCL::place_form, a
# kind x a need).  A node type or an operator this file does not know DIES:
# `value' is a written list, never what is left over.
#
# THE RECORD
#   kind    scalar    `$x', `$_', `$1' (special 1: a punctuation variable)
#           elem      `$a[0]' `$h{k}' (ref 0), `$r->[0]' `$$r{k}' `$a[0][1]' (ref 1)
#           deref     `$$r' `@$r' `%$r' `*$r' (sigil)
#           slice     `@a[..]' `@h{..}' `@$r[..]'; kv 1: `%a[..]' `%h{..}'
#           agg       `@a' `%h'
#           glob      `*g' `*g{ARRAY}'
#           magic     substr / pos / vec / keys (fn, args)
#           arylen    `$#a' `$#$r'
#           ternary   `C ? A : B' (cond; arms: A, B)
#           either    `A || B' `&&' `//' `or' `and' (op; arms: A, B)
#           list      a comma list (items)
#           lslice    `(LIST)[I]'
#           rep       `X x N' (arms: X; count; many 1 when X is parenthesised)
#           assign    `T = V' `T OP= V' (op, target, value)
#           incdec    `++T' `--T' (target)
#           decl      `my' `our' `state' `local' as an operator (target)
#           do        `do { }'
#           call      a sub, method or code call, and every builtin not above (fn, args)
#           const     a literal (plain 0: a number with a point, a radix, an exponent)
#           value     an operator that answers a temporary
#   top     the node asked about
#   id      the node the kind is read from: TOP, or what stands under ...
#   via     ... the NO-OPS peeled on the way, outermost first: `paren' (X),
#           `comma' (a comma list of one), `plus' +X, `scalar' scalar(X).
#           (scalar(X) of more than one scalar is a count: a `value'.)
#   many    1: it is a list of any number; 0: one scalar.  A call is 1.
#
# Children are node ids, not records: a caller asks again where it needs to.
use v5.20;
use strict;
use warnings;
use Scalar::Util ();
use Pl::PExpr::Config ();
use Pl::PExpr::TokenUtils ();

my %ELEM  = (a_acc => ['@', 0], h_acc => ['%', 0], a_ref_acc => ['@', 1], h_ref_acc => ['%', 1]);
my %SLICE = (slice_a_acc => ['@', 0], slice_h_acc => ['%', 0], kv_slice_a_acc => ['@', 1], kv_slice_h_acc => ['%', 1]);
# node types and leaf classes that answer a temporary
my %VALUE_TYPE = map { $_ => 1 } qw(
  string_concat array_str_interp func_ref arr_init hash_init inline_lambda
  backtick readline filehandle anon_sub postfix_op
);
my %VALUE_LIST = map { $_ => 1 } qw(glob backtick readline);      # ... or a list of them
my %VALUE_LEAF = map { $_ => 1 } qw(
  PPI::Token::Word PPI::Token::HereDoc PPI::Token::Operator PPI::Token::Cast
  PPI::Token::QuoteLike::Regexp PPI::Token::Regexp::Match
  PPI::Token::Regexp::Substitute PPI::Token::Regexp::Transliterate
);
my %MAGIC   = map { $_ => 1 } qw(substr vec pos keys);
my %DECL    = map { $_ => 1 } qw(my our state local);
my %EITHER  = map { $_ => 1 } ('||', '&&', '//', 'or', 'and');
my %VALUE_PREFIX = map { $_ => 1 } qw(! - ~ ~. not \\ defined ref);
my $BINARY;      # the operators of the precedence table

sub of {
  my ($xo, $top) = @_;
  my ($id, @via) = ($top);
  while (1) {
    my $p = _one($xo, $id);
    if ($p->{noop}) {
      push @via, $p->{noop};
      $id = $p->{sub};
      next;
    }
    # scalar(X) hands X on where X is one scalar; of a list it is a count
    if ($p->{many} && $p->{kind} ne 'lslice' && grep { $_ eq 'scalar' } @via) {
      $p = { kind => 'value' };
      $id = $top;
      @via = ();
    }
    return { many => 0, %$p, id => $id, top => $top, via => \@via };
  }
}

# One node, nothing peeled: its fields, or { noop => NAME, sub => ID }.
sub _one {
  my ($xo, $id) = @_;
  my $n = $xo->get_a_node($id);
  my $k = $xo->get_node_children($id) || [];
  return @$k ? _operator($xo, $n->content, $k) : _leaf($n) if !$xo->is_internal_node_type($n);
  my $t = $n->{type};
  if (my $e = $ELEM{$t}) {
    return { kind => 'lslice', many => 1, base => $k->[0], subs => $k->[1] }
      if $t eq 'a_ref_acc' && _is_list_node($xo, $k->[0]);
    return { kind => 'elem', agg => $e->[0], ref => $e->[1], base => $k->[0], subs => $k->[1] };
  }
  if (my $s = $SLICE{$t}) {
    return { kind => 'slice', many => 1, agg => $s->[0], kv => $s->[1], base => $k->[0], subs => [@$k[1 .. $#$k]] };
  }
  if ($t eq 'tree_val' || $t eq 'progn') {
    return { noop => $t eq 'tree_val' ? 'paren' : 'comma', sub => $k->[0] } if @$k == 1;
    return { kind => 'list', many => 1, items => [@$k] };
  }
  return { kind => 'ternary', many => _many($xo, $k->[1]) || _many($xo, $k->[2]), cond => $k->[0], arms => [@$k[1, 2]] }
    if $t eq 'ternary';
  return _prefix($xo, $k)  if $t eq 'prefix_op';
  return _funcall($xo, $n, $k) if $t eq 'funcall';
  return { kind => 'call', many => 1 } if $t eq 'methodcall' || $t eq 'ref_funcall';
  return { kind => 'glob' } if $t eq 'glob_slot';
  return { kind => 'value', many => $VALUE_LIST{$t} ? 1 : 0 } if $VALUE_TYPE{$t} || $VALUE_LIST{$t};
  return _operator($xo, $t, $k);
}

sub _prefix {
  my ($xo, $k) = @_;
  my $op = $xo->get_a_node($k->[0]);
  my $c  = Scalar::Util::blessed($op) ? $op->content : '';
  if (ref($op) eq 'PPI::Token::Cast') {
    return { kind => 'deref', sigil => $c, base => $k->[1], many => $c =~ /[\@%]/ ? 1 : 0 } if $c =~ /\A[\$\@%*]\z/;
    return { kind => 'arylen', base => $k->[1] } if $c eq '$#';
    return { kind => 'call', many => 1 } if $c eq '&';
  }
  return { noop => 'plus', sub => $k->[1] } if $c eq '+' && @$k == 2;
  return { kind => 'incdec', op => $c, target => $k->[1] } if $c eq '++' || $c eq '--';
  return { kind => 'value', many => $c eq '\\' ? 1 : 0 } if $VALUE_PREFIX{$c} || $c =~ /\A-[A-Za-z]\z/;
  return _unknown("prefix operator '$c'");
}

sub _funcall {
  my ($xo, $n, $k) = @_;
  my $w  = $xo->get_a_node($k->[0]);
  my $nm = ref($w) eq 'PPI::Token::Word' && !$n->{force_user_sub} ? $w->content =~ s/\ACORE:://r : '';
  return { noop => 'scalar', sub => $k->[1] } if $nm eq 'scalar' && @$k == 2;
  return { kind => 'magic', fn => $nm, args => [@$k[1 .. $#$k]], many => $nm eq 'keys' ? 1 : 0 } if $MAGIC{$nm};
  return { kind => 'decl', fn => $nm, target => $k->[1], many => @$k > 2 || _many($xo, $k->[1]) } if $DECL{$nm} && @$k > 1;
  if ($nm eq 'do' && @$k == 2) {
    my $b = $xo->get_a_node($k->[1]);
    return { kind => 'do', many => 1, block => $k->[1] } if $xo->is_internal_node_type($b) && $b->{block_arg};
  }
  return { kind => 'call', fn => $nm, many => 1, args => [@$k[1 .. $#$k]] };
}

sub _operator {
  my ($xo, $op, $k) = @_;
  return { kind => 'either', op => $op, arms => [@$k], many => _many($xo, $k->[1]) } if $EITHER{$op} && @$k == 2;
  return { kind => 'assign', op => $op, target => $k->[0], value => $k->[1],
           many => $op eq '=' && (_many($xo, $k->[0]) || _is_list_node($xo, $k->[0])) ? 1 : 0 }
    if Pl::PExpr::TokenUtils::is_assign_op($op);
  return { kind => 'rep', arms => [$k->[0]], count => $k->[1], many => _is_list_node($xo, $k->[0]) } if $op eq 'x';
  $BINARY //= Pl::PExpr::Config->new->precedences;
  return { kind => 'value', many => $op =~ /\A(?:\.\.\.?|[=!]~)\z/ ? 1 : 0 } if exists $BINARY->{$op};
  return _unknown("operator or node type '$op'");
}

sub _leaf {
  my ($n) = @_;
  my $r = ref $n;
  if ($r eq 'PPI::Token::Symbol' || $r eq 'PPI::Token::Magic') {
    my $s = substr $n->content, 0, 1;
    return { kind => 'scalar', sigil => $s, special => $r eq 'PPI::Token::Magic' ? 1 : 0 } if $s eq '$';
    return { kind => 'agg', sigil => $s, many => 1 } if $s eq '@' || $s eq '%';
    return { kind => 'glob', sigil => $s } if $s eq '*';
    return { kind => 'call', many => 1 } if $s eq '&';
    return _unknown("variable '" . $n->content . "'");
  }
  return { kind => 'arylen' } if $r eq 'PPI::Token::ArrayIndex';
  return { kind => 'const', plain => $r =~ /\APPI::Token::(?:Number\z|Quote::)/ ? 1 : 0 }
    if $r =~ /\APPI::Token::(?:Number|Quote)\b/;
  return { kind => 'value' } if $VALUE_LEAF{$r};
  return _unknown("node type '$r'");
}

# Is a no-op OPERATOR (`+X', `scalar(X)') among what was peeled?  Parentheses
# are none: they make a list where a list is read.
sub noop { my ($p) = @_; return grep({ $_ eq 'plus' || $_ eq 'scalar' } @{ $p->{via} }) ? 1 : 0 }


# The places a node hands on through the operators that hand on an operand
# itself: a list, `||', `?:', `X x N', `(LIST)[I]'.  A `do' block is one record.
sub handed_on {
  my ($xo, $id) = @_;
  my $p = of($xo, $id);
  my @in = $p->{kind} eq 'list'                                    ? @{ $p->{items} }
         : $p->{kind} eq 'either' || $p->{kind} eq 'ternary'       ? @{ $p->{arms} }
         : $p->{kind} eq 'rep' && $p->{many}                      ? $p->{arms}[0]
         : $p->{kind} eq 'lslice'                                  ? $p->{base}
         :                                                           return $p;
  return map { handed_on($xo, $_) } @in;
}

sub _unknown { die "PCL internal: Pl::Place: no kind for $_[0]\n" }

sub _many { my ($xo, $id) = @_; return of($xo, $id)->{many} }

sub _is_list_node {
  my ($xo, $id) = @_;
  my $n = $xo->get_a_node($id);
  return $xo->is_internal_node_type($n) && ($n->{type} eq 'tree_val' || $n->{type} eq 'progn') ? 1 : 0;
}

1;
