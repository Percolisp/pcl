# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::IncDirs;

use v5.20;
use strict;
use warnings;

use Cwd ();
use File::Basename ();
use Pl::PExpr::TokenUtils ();

=head1 NAME

Pl::IncDirs - the directories a unit's own text puts on @INC, read at transpile time (#3201)

=head1 DESCRIPTION

perl runs C<use lib LIST> before it reads the next line, so a module found
there decides how the rest of the file parses.  The compiler runs no user
code; it computes the LIST when it is made of text only it needs to read:

  literals, qw, `.`, `,`, parentheses    "lib"  ('a', 'b')  $x . '/lib'
  __FILE__ and $0                        the unit's file, the program's
  a variable, plain or interpolated,     $FindBin::Bin  "$Bin/../lib"
    with a :pcl_script_dir fact
  a call of a sub or class method with   dirname(__FILE__)
    a :pcl_compile_time fact             File::Spec->catdir('t', 'lib')

The facts are DATA of the module's overlay (docs/shipped-modules.md "The
compile-time facts"): no module is named here.  Anything else makes the whole
statement unread, as every computed path was before.  A module's own unit
knows no script directory: its text is compiled once for every program.

=cut

# The @INC changes the unit's statements spell, in source order, up to the
# element AT when it is given: [ 'unshift' | 'push', DIR... ] each.  `use lib
# LIST', and `unshift @INC, LIST' / `push @INC, LIST' as a statement directly
# in a BEGIN block's body.
sub changes {
  my ($parser, $doc, $at) = @_;
  my @st = map { [$_, 'unshift', undef] }
           grep { ($_->type // '') eq 'use' && ($_->module // '') eq 'lib' }
           @{ $doc->find('PPI::Statement::Include') || [] };
  for my $pair (Pl::Parser::begin_body_statements($doc)) {
    my ($op, $args) = _inc_call($pair->[1]) or next;
    push @st, [$pair->[1], $op, $args];
  }
  @st = map { $_->[1] } sort { $a->[0] <=> $b->[0] }
        map { [_place($_->[0]), $_] } @st if @st > 1;
  my @out;
  for my $s (@st) {
    my ($stmt, $op, $args) = @$s;
    last if $at && _place($stmt) >= _place($at);
    my @dirs = $args ? dirs_of($parser, $stmt, @$args) : use_lib_dirs($parser, $stmt);
    push @out, [$op, @dirs] if @dirs;
  }
  return @out;
}

# The directories of one `use lib' statement; () when its list is not readable.
sub use_lib_dirs {
  my ($parser, $stmt) = @_;
  return dirs_of($parser, $stmt, $parser->_use_import_arg_tokens($stmt));
}

sub dirs_of {
  my ($parser, $stmt, @tokens) = @_;
  my $r = { parser => $parser, stmt => $stmt };
  my $v = @tokens ? _list($r, \@tokens) : undef;
  return grep { defined $_ && length $_ } @{ $v || [] };
}

sub _place {
  my ($el) = @_;
  my $loc = $el->location || [0, 0];
  return $loc->[0] * 1e6 + $loc->[1];
}

# (`unshift' | `push', [the tokens of LIST]) of `OP @INC, LIST' / `OP(@INC,
# LIST)' as a whole statement, or ().
sub _inc_call {
  my ($stmt) = @_;
  return if ref $stmt ne 'PPI::Statement';
  my ($op, @t) = $stmt->schildren;
  return if !$op->isa('PPI::Token::Word') || $op->content !~ /\A(?:unshift|push)\z/;
  pop @t if @t && $t[-1]->isa('PPI::Token::Structure');
  @t = map { $_->schildren } $t[0]->schildren
    if @t == 1 && $t[0]->isa('PPI::Structure::List');
  return if @t < 3 || $t[0]->content ne '@INC' || !_is_comma($t[1]);
  return ($op->content, [@t[2 .. $#t]]);
}

sub _is_op { my ($t, $op) = @_; return $t && $t->isa('PPI::Token::Operator') && $t->content eq $op }
sub _is_comma { my ($t) = @_; return _is_op($t, ',') || _is_op($t, '=>') }

# --- the reading: each answers a list of values, undef = not readable -------

sub _list {
  my ($r, $t) = @_;
  my @out;
  while (@$t) {
    my $v = _concat($r, $t) or return undef;
    push @out, @$v;
    last if !@$t;
    return undef if !_is_comma($t->[0]);
    shift @$t while _is_comma($t->[0]);
  }
  return \@out;
}

sub _concat {
  my ($r, $t) = @_;
  my $v = _term($r, $t) or return undef;
  while (_is_op($t->[0], '.')) {
    shift @$t;
    my $w = @$t ? _term($r, $t) : undef;
    return undef if !$w || @$v != 1 || @$w != 1;
    $v = [$v->[0] . $w->[0]];
  }
  return $v;
}

sub _term {
  my ($r, $t) = @_;
  my $x = shift @$t;
  return _in_parens($r, $x) if $x->isa('PPI::Structure::List');
  return [Pl::PExpr::TokenUtils::literal_value($x)] if Pl::PExpr::TokenUtils::is_literal_text($x);
  return _interpolated($r, $x) if $x->isa('PPI::Token::Quote');
  return _one(_variable($r, $x->content))
    if $x->isa('PPI::Token::Symbol') && !($t->[0] && $t->[0]->isa('PPI::Structure'));
  return undef if !$x->isa('PPI::Token::Word');
  return _one($r->{parser}->unit_file) if $x->content eq '__FILE__';
  my $class;
  if (_is_op($t->[0], '->')) {
    $class = $x->content;
    shift @$t;
    $x = shift @$t;
    return undef if !$x || !$x->isa('PPI::Token::Word');
  }
  my $code = _code($r, $class, $x->content) or return undef;
  # The arguments: a parenthesised list, or for a sub the rest of the list.
  my $args = $t->[0] && $t->[0]->isa('PPI::Structure::List') ? _in_parens($r, shift @$t)
           : defined $class ? [] : _list($r, $t);
  return undef if !$args;
  my @v = eval { $code->(defined $class ? $class : (), @$args) };
  return $@ || grep({ !defined $_ || ref $_ } @v) ? undef : \@v;
}

sub _one { my ($v) = @_; return defined $v ? [$v] : undef }

sub _in_parens {
  my ($r, $list) = @_;
  return _list($r, [ map { $_->isa('PPI::Statement') ? $_->schildren : $_ } $list->schildren ]);
}

# "$Bin/../lib": every interpolation a plain scalar with a value.
sub _interpolated {
  my ($r, $quote) = @_;
  my $src = $quote->content;
  my $evs = eval { Pl::InterpScan::scan($src, in_regex => 0, x => 0, postderef_qq => 1) }
    or return undef;
  my @values;
  for my $ev (reverse @$evs) {
    return undef if ($ev->{sigil} // '') ne '$' || !defined $ev->{name}
                 || $ev->{form} !~ /\A(?:plain|braced)\z/ || @{ $ev->{chain} || [] };
    my $v = _variable($r, '$' . $ev->{name}) // return undef;
    push @values, $v;
    my ($from, $to) = @{ $ev->{span} };
    substr($src, $from, $to - $from) = "\x{1}$#values\x{1}";
  }
  my $text = Pl::ExprToCL::quote_text($src) // return undef;
  $text =~ s/\x{1}(\d+)\x{1}/$values[$1]/g;
  return [$text];
}

# The value of a scalar: `$0', or a variable whose module states a script-
# directory fact -- by its full name, or imported by a `use' line above and
# declared by nothing else.
sub _variable {
  my ($r, $name) = @_;
  my $script = $r->{parser}->script_file;
  return undef if !defined $script || !-f $script;
  return $script if $name eq '$0';
  my ($module, $bare) = $name =~ /\A\$(.+)::(\w+)\z/;
  my $kind;
  if (defined $module) {
    $kind = _facts($r, $module)->{var}{$bare};
  } else {
    ($bare) = $name =~ /\A\$(\w+)\z/ or return undef;
    return undef if _declares($r, $name);
    for my $u (_uses_above($r)) {
      next if !grep { $_ eq $name } $r->{parser}->_parse_use_import_list($u, bare_quote => 1);
      $kind = _facts($r, $u->module)->{var}{$bare};
    }
  }
  return undef if !$kind;
  $script = Cwd::abs_path($script) if $kind eq 'pcl_script_real_dir';
  return Cwd::abs_path(File::Basename::dirname($script));
}

# Does the unit declare the scalar NAME itself (`my $Bin')?
sub _declares {
  my ($r, $name) = @_;
  return scalar grep { my $st = $_; grep { $_ eq $name } $st->variables }
                @{ $r->{stmt}->top->find('PPI::Statement::Variable') || [] };
}

# The `use MODULE' statements above the statement in hand, in source order.
sub _uses_above {
  my ($r) = @_;
  return @{ $r->{uses} //= do {
    my $doc = $r->{stmt}->top;
    my $here = _place($r->{stmt});
    [ grep { ($_->type // '') eq 'use' && $_->module && _place($_) < $here }
        @{ $doc->isa('PPI::Document') && $doc->find('PPI::Statement::Include') || [] } ];
  } };
}

# The host perl's code for a call, when the module's overlay says the compiler
# may run it: CLASS->NAME, a full name, or a name a `use' line above imports.
sub _code {
  my ($r, $class, $name) = @_;
  my $module = $class;
  ($module, $name) = ($1, $2) if !defined $class && $name =~ /\A(.+)::(\w+)\z/;
  if (!defined $module) {
    return undef if grep { ($_->name // '') eq $name }
                         @{ $r->{stmt}->top->find('PPI::Statement::Sub') || [] };
    for my $u (_uses_above($r)) {
      my $facts = _facts($r, $u->module);
      next if !$facts->{sub}{$name};
      my @list = $r->{parser}->_parse_use_import_list($u, bare_quote => 1);
      $module = $u->module
        if @list ? grep { $_ eq $name } @list
                 : $facts->{export}{$name} && !Pl::Parser::use_imports_nothing($u);
    }
  }
  return undef if !defined $module || !_facts($r, $module)->{sub}{$name};
  (my $file = "$module.pm") =~ s{::}{/}g;
  return eval { require $file; $module->can($name) };
}

# The facts MODULE's overlay states: { var => {NAME => KIND}, sub => {NAME =>
# 1}, export => {NAME => 1} }.  A sub the COMPILER runs is taken only from an
# overlay PCL ships: a program's own overlay never makes it run code.
my %FACTS;
sub _facts {
  my ($r, $module) = @_;
  my $path = $r->{parser}->_facts_overlay_path($module) // return {};
  return $FACTS{$path} //= do {
    my $env = $r->{parser}->_facts_overlay_env($module, $path);   # validated here
    my %f;
    for my $st (PPI::Document->new($path)->schildren) {
      my ($attr) = map { $_->content } grep { $_->isa('PPI::Token::Attribute') } $st->schildren;
      if ($st->isa('PPI::Statement::Variable') && $attr) {
        $f{var}{ s/\A\$//r } = $attr for $st->variables;
      } elsif ($st->isa('PPI::Statement::Sub') && ($attr // '') eq 'pcl_compile_time') {
        $f{sub}{ $st->name } = 1 if $r->{parser}->is_shipped_file($path);
      }
    }
    $f{export}{$_} = 1 for @{ ($env->import_sets || {})->{''} || [] };
    \%f;
  };
}

1;
