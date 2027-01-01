#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# WHAT PLACE IS THIS EXPRESSION? has ONE answerer, Pl::Place::of (#7072,
# s557d; docs/place-lowering-design-s557.md 4b).  Part 1: its answers, one row
# for each node type.  Part 2: nobody else in Pl/ finds it out again, from a
# node's type or from a generated form's head -- the counts below are what the
# steps of the design have not moved yet: A STEP LOWERS THEM, NOTHING RAISES
# THEM.  Part 3: what PCL still copies where perl hands on the place is a `gap'
# row of ExprToCL's %PLACE_FORM, and every gap names an open task.
use v5.20;
use strict;
use warnings;
use Test::More;
use FindBin;
use lib "$FindBin::Bin/../..", "$FindBin::Bin/../../tools/lib";
use Pl::Parser2;
use Pl::ExprToCL;
use Pl::Place;
use PCLCauses qw(task_state);

# ---- PART 1: the answers ----------------------------------------------------
# The trees are the compiler's own: every `probe(EXPR)' of one document is
# caught as its call is generated.
my @want = (
  [ '$x'               => 'scalar' ],
  [ '$_'               => 'scalar', special => 1 ],
  [ '$a[1]'            => 'elem', agg => '@', ref => 0 ],
  [ '$h{k}'            => 'elem', agg => '%', ref => 0 ],
  [ '$r->[1]'          => 'elem', agg => '@', ref => 1 ],
  [ '$$r{k}'           => 'elem', agg => '%', ref => 1 ],
  [ '$h{k}[2]'         => 'elem', agg => '@' ],
  [ '$$r'              => 'deref', sigil => '$', many => 0 ],
  [ '@$r'              => 'deref', sigil => '@', many => 1 ],
  [ '$r->%*'           => 'deref', sigil => '%', many => 1 ],
  [ '*{$r}'            => 'deref', sigil => '*' ],
  [ '@a[1, 2]'         => 'slice', agg => '@', kv => 0, many => 1 ],
  [ '@$r{"a"}'         => 'slice', agg => '%', kv => 0 ],
  [ '%h{"a"}'          => 'slice', agg => '%', kv => 1 ],
  [ '%a[1]'            => 'slice', agg => '@', kv => 1 ],
  [ '@a'               => 'agg', sigil => '@', many => 1 ],
  [ '%h'               => 'agg', sigil => '%' ],
  [ '*g'               => 'glob' ],
  [ '*g{ARRAY}'        => 'glob' ],
  [ 'substr($x, 0, 1)' => 'magic', fn => 'substr', many => 0 ],
  [ 'keys %h'          => 'magic', fn => 'keys', many => 1 ],
  [ '$#a'              => 'arylen' ],
  [ '$#$r'             => 'arylen' ],
  [ '$c ? $x : $y'     => 'ternary', many => 0 ],
  [ '$c ? $x : @a'     => 'ternary', many => 1 ],
  [ '$x || $y'         => 'either', op => '||', many => 0 ],
  [ '($x and @a)'      => 'either', op => 'and', many => 1 ],
  [ '(1, ($x, $y))[0]' => 'lslice', many => 1 ],
  [ '(f())[0]'         => 'lslice' ],
  [ '1, ($x, $y)'      => 'const' ],
  [ '$c && ($x, $y)'   => 'either', many => 1 ],
  [ '$x x 3'           => 'rep', many => 0 ],
  [ '($x) x 3'         => 'rep', many => 1 ],
  [ '$x = 5'           => 'assign', op => '=', many => 0 ],
  [ '$x .= 5'          => 'assign', op => '.=', many => 0 ],
  [ '($x) = 5'         => 'assign', op => '=', many => 1 ],
  [ '@a = 5'           => 'assign', many => 1 ],
  [ '++$x'             => 'incdec', op => '++' ],
  [ '$x++'             => 'value' ],
  [ 'do { $x }'        => 'do' ],
  [ 'do "file"'        => 'call', fn => 'do' ],
  [ 'f2($x)'           => 'call', many => 1 ],
  [ '&f2'              => 'call' ],
  [ '&$r'              => 'call' ],
  [ '&substr($x, 1)'   => 'call' ],
  [ '$r->($x)'         => 'call' ],
  [ '$o->m'            => 'call' ],
  [ '12'               => 'const', plain => 1 ],
  [ '1.5'              => 'const', plain => 0 ],
  [ '"s"'              => 'const', plain => 1 ],
  # a temporary: a written list, one row for each
  ( map { [ $_ => 'value' ] }
      '"a$x"', '"a@$r"', 'sub { 1 }', '[1]', '{ a => 1 }', '`ls`', '<$x>', '<*.c>', '\$x', '!$x', '-$x', '-e $x',
      '$x + 1', '$x =~ /a/', '$x =~ s/a/b/', '1 .. 3', '$x lt 2', 'qr/a/', '$x isa Foo', 'not $x' ),
  # the no-ops: peeled, and named in `via'
  [ 'scalar($x)'       => 'scalar', via => ['scalar'] ],
  [ '+($h{a})'         => 'elem',   via => ['plus', 'paren'] ],
  [ '+$h{a}'           => 'elem',   via => ['plus'] ],
  [ 'scalar($x || $y)' => 'either', via => ['scalar'] ],
  [ 'scalar(@a)'       => 'value',  via => [] ],
  [ 'scalar($c ? @a : 1)' => 'value' ],
  [ '$c ? ($x) : $y'   => 'ternary', many => 0 ],
);
my (%got, %types);
{
  no warnings 'redefine';
  my $call = \&Pl::ExprToCL::gen_funcall_form;
  my $build = Pl::ExprToCL->can('_build_form_handlers');
  my $walk;
  $walk = sub {
    my ($xo, $id) = @_;
    my $n = $xo->get_a_node($id);
    $types{ $n->{type} }++ if $xo->is_internal_node_type($n);
    my $p = eval { Pl::Place::of($xo, $id) };
    push @{ $got{DIED} }, "$@" if !$p;
    $walk->($xo, $_) for @{ $xo->get_node_children($id) || [] };
    return $p;
  };
  local *Pl::ExprToCL::gen_funcall_form = sub {
    my ($self, $node, $id, $kids) = @_;
    my $w = $self->expr_o->get_a_node($kids->[0]);
    if (ref($w) eq 'PPI::Token::Word' && $w->content eq 'probe') {
      my ($no) = $self->expr_o->get_a_node($kids->[1])->content;
      $got{$no} = $walk->($self->expr_o, $kids->[2]);
    }
    return $call->(@_);
  };
  my $i = 0;
  my $src = "sub f {} sub f2 {} my (\$x, \$y, \$c, \$r, \$o, \@a, \%h);\n"
          . join('', map { "probe(" . $i++ . ", $_->[0]);\n" } @want)
          . "probe($i, map { 1 } \@a); print {\$o} 1;\n";
  Pl::Parser2->parse_code($src);
}
for my $i (0 .. $#want) {
  my ($text, $kind, %f) = @{ $want[$i] };
  my $p = $got{$i} || {};
  is_deeply({ kind => $p->{kind}, map { $_ => $p->{$_} } keys %f }, { kind => $kind, %f }, "place of $text");
}
is_deeply($got{DIED} || [], [], 'no node of those trees is unknown');
# one row for each node type: what the emitter has a handler for is met above
# (`progn' `tree_val' the lists; `filehandle' stands only behind print).
is(join(' ', sort grep { !$types{$_} && $_ ne 'filehandle' } keys %{ Pl::ExprToCL->_build_form_handlers }), '',
   'every node type the emitter handles has an answer above');

{
  package T::Xo;      # a tree of one made-up node
  sub new { my ($c, $n) = @_; return bless { n => $n }, $c }
  sub get_a_node { return $_[0]{n} }
  sub get_node_children { return [] }
  sub is_internal_node_type { return ref($_[1]) eq 'HASH' }
}
ok(!eval { Pl::Place::of(T::Xo->new({ type => 'made_up' }), 1); 1 }, 'a made-up node type dies');
like($@, qr/no kind for .*'made_up'/, '... and names itself');
ok(!eval { Pl::Place::of(T::Xo->new(bless {}, 'PPI::Token::MadeUp'), 1); 1 }, 'so does a made-up leaf');
like($@, qr/PPI::Token::MadeUp/, '... by its class');
ok(!eval { Pl::ExprToCL->place_form({ kind => 'scalar', id => 1, top => 1, via => [] }, 'nosuch'); 1 },
   'a need the table does not hold dies');
like($@, qr/'scalar' and the need 'nosuch'/, '... and names kind and need');

# ---- PART 2, THE GUARD ------------------------------------------------------
my $BY_TYPE = qr/_acc\b/;
my $BY_HEAD = qr/p-(?:\((?:\?:)?)?(?:aref|gethash|aslice|hslice|cast-)/;
# file => [ lines that compare or write an access type, lines with an element head ]
# (Pl/PExpr.pm builds the nodes; Pl/Place.pm is the answerer.)
my %ALLOWED = (
  'Pl/ExprToCL.pm'                  => [39, 31],
  'Pl/Manifest.pm'                  => [6, 1],
  'Pl/PExpr/StringInterpolation.pm' => [2, 0],
  'Pl/Parser.pm'                    => [0, 2],
  'Pl/Parser2.pm'                   => [0, 10],
  'Pl/VarAnnotator.pm'              => [8, 0],
);
sub code_lines {
  my ($text, $re) = @_;
  $text =~ s{^=\w.*?(?:^=cut\b|\z)}{ $& =~ tr!\n!!cdr }gemsx;      # POD
  my $n = 0;
  return grep { $_->[1] !~ m{^\s*\#} && $_->[1] =~ $re } map { [ ++$n, $_ ] } split m{\n}, $text;
}
sub slurp { open my $fh, '<', $_[0] or die "$_[0]: $!"; local $/; return <$fh> }

my $root = "$FindBin::Bin/../..";
my @files;
require File::Find;
File::Find::find({ no_chdir => 1, wanted => sub { push @files, $_ if m{\.pm\z} } }, "$root/Pl");
cmp_ok(scalar @files, '>', 20, 'the guard reads the whole of Pl/');
for my $file (sort @files) {
  (my $rel = $file) =~ s{\A\Q$root\E/}{};
  next if $rel eq 'Pl/Place.pm' || $rel eq 'Pl/PExpr.pm';
  my $text = slurp($file);
  my $may  = $ALLOWED{$rel} || [0, 0];
  for my $w ([0, $BY_TYPE, 'by its node type'], [1, $BY_HEAD, "by a form's head"]) {
    my ($i, $re, $how) = @$w;
    my @l = code_lines($text, $re);
    next if !@l && !$may->[$i];
    is(scalar(@l), $may->[$i], "$rel: a place found out $how (ask Pl::Place::of; fewer than allowed: lower the number)")
      or diag(map { "  $rel:$_->[0]: $_->[1]\n" } @l);
  }
}
# The guard sees an asker that comes back: the lines are the base's own.
is(scalar(code_lines($_->[0], $_->[1])), 1, "an asker restored is found: $_->[0]")
  for ['      && ($an->{type} eq \'a_acc\' || $an->{type} eq \'h_acc\');', $BY_TYPE],
      ['  return ["$head-box", @rest] if $head =~ /^p-(?:aref|gethash)(?:-deref)?\z/;', $BY_HEAD];
is(scalar(code_lines("# an a_acc node\n\n=head2 slice_a_acc\n\n=cut\n", $BY_TYPE)), 0, 'a comment or POD is no asker');

# ---- PART 3: the gaps -------------------------------------------------------
my $store = $ENV{PCL_TASK_STORE} // "$root/dot-claude-in-home-dir/tasks/pcl";
# a worktree's store is a stale checkout (.git is a FILE there): a missing task is no finding
my $strict = $ENV{PCL_VERDICT_STRICT} || !-f "$root/.git";
my ($gaps, @bad) = (0);
for my $kind (sort keys %Pl::ExprToCL::PLACE_FORM) {
  my $row = $Pl::ExprToCL::PLACE_FORM{$kind};
  for my $need (sort keys %$row) {
    my $cell = $row->{$need};
    if (ref $cell ne 'HASH') {
      push @bad, "$kind x $need: neither a sub nor `copy'" if ref $cell ne 'CODE' && $cell ne 'copy';
      next;
    }
    push @bad, "$kind x $need: a cell without a gap is a sub" if !@{ $cell->{gap} || [] };
    for my $g (@{ $cell->{gap} || [] }) {
      $gaps++;
      my ($n) = $g =~ /\A#(\d+)(?: \S|\z)/ or do { push @bad, "$kind x $need: a gap names its task first: $g"; next };
      my ($state) = task_state($store, $n);
      push @bad, "$kind x $need: task #$n is $state" if $state eq 'closed' || $strict && $state ne 'open';
    }
  }
}
is_deeply(\@bad, [], "every gap of %PLACE_FORM names an open task ($gaps gaps)");

done_testing;
