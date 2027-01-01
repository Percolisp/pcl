#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A FINISHED FORM IS WRITTEN ANEW IN PLACE BY ONE FUNCTION, Pl::CLForm::rewrite
# (#9181, s557v).  ExprToCL::_holds_match_op remembers an answer about a form; an
# edit anywhere below that form makes the answer stale, and a stale answer picks
# an emission: a silent wrong.  Part 1: the function makes the memory drop it.
# Part 2: no other line under Pl/ writes into an array it holds by reference,
# except the ones listed here, each with the reason it cannot matter.
use v5.20;
use strict;
use warnings;
use Test::More;
use FindBin;
use lib "$FindBin::Bin/../..";
use File::Find ();
use Pl::CLForm;
use Pl::ExprToCL;

# ── 1. the function ─────────────────────────────────────────────────────────
{
  my $gen   = bless {}, 'Pl::ExprToCL';
  my $inner = ['p-gethash', '%h', '$k'];
  my $outer = ['progn', ['list', ['p-if', $inner, '1']]];
  is($gen->_holds_match_op($outer), 0, 'a form without a match');
  my $same = Pl::CLForm::rewrite($inner, ['p-gethash', '%h', ['p-=~', '$s', 'x']]);
  is($gen->_holds_match_op($outer), 1, 'rewritten three levels down, it holds one');
  is($same, $inner, '... and it is the same array, which the forms around it hold');
  Pl::CLForm::rewrite($inner, ['p-gethash', '%h', '$k']);
  is($gen->_holds_match_op($outer), 0, '... and back');
  ok(!eval { Pl::CLForm::rewrite($inner, 'x'); 1 }, 'an atom is no list form: dies');
}

# ── 2. nobody else ──────────────────────────────────────────────────────────
# Files whose arrays are never forms.
my %NO_FORMS = (
  'Pl/AskPerl.pm'       => 'perl\'s answers about imports',
  'Pl/Binder.pm'        => 'scopes and names',
  'Pl/CaseMods.pm'      => 'the \U \L stack of a string',
  'Pl/Environment.pm'   => 'declarations and scopes',
  'Pl/IncDirs.pm'       => 'PPI tokens and directories',
  'Pl/InterpScan.pm'    => 'the scanner\'s events',
  'Pl/OpcodeTree.pm'    => 'the operand tree, before a form exists',
  'Pl/PExpr.pm'         => 'the token run and the operand tree, before a form exists',
  'Pl/PExpr/StringInterpolation.pm' => 'documents kept alive',
  'Pl/PExpr/TokenUtils.pm'          => 'PPI tokens',
  'Pl/PPIExpect.pm'     => 'the detector\'s states',
  'Pl/ProtoCache.pm'    => 'cache records',
  'Pl/VarAnnotator.pm'  => 'facts about variables, read off PPI',
);
# FILE SUB TARGET => why no remembered answer can be about it.
my %HARMLESS = (
  'Pl/CLForm.pm rewrite $form'                 => 'the function',
  'Pl/ClassicSort.pm _walk $_'                 => 'a pass over the finished program: no expression is generated after it',
  'Pl/ClassicSort.pm _walk $f->[$i]'           => 'the same',
  'Pl/ClassicSort.pm _walk $f->[1][2]'         => 'the same',
  'Pl/ExprToCL.pm gen_funcall_form $call'      => 'the call built a few lines above, not yet handed to anybody',
  'Pl/ExprToCL.pm gen_funcall_form $call->[0]' => 'the same',
  'Pl/ExprToCL.pm _apply_case_escapes $tokens[-1][1]' => 'the text pieces of a string',
  'Pl/Parser2.pm _seam_lex_assign_fix $f'       => 'a raw text, p-scalar-= to p-my-=: neither is a match',
  'Pl/Parser2.pm _seam_lex_assign_fix $f->[0]'  => 'the head p-scalar-= to p-my-=: neither is a match',
  'Pl/Parser2.pm _local_solo_binding $b'        => 'the list of bindings being collected, no form yet',
  'Pl/Parser2.pm _local_binding_opens $opens[-1]' => 'the same',
  # lists of statements, tokens, subs and lines under work
  'Pl/Parser.pm _hoist_ahead_of_sub $at->[2]'   => 'the definitions to put ahead of a sub, a list',
  'Pl/Parser.pm _hoist_ahead_of_sub $defs'      => 'the same',
  'Pl/Parser.pm _process_sub_statement $own_form->[0]' => 'the unit\'s list of definitions, not a form',
  'Pl/Parser.pm _wrap_runtime_labels $merged[-1][1]' => 'line ranges',
  'Pl/Parser.pm _eval_scope_parts $subs'        => 'PPI nodes',
  'Pl/Parser.pm _eval_scope_parts $decls'       => 'PPI nodes',
  'Pl/Parser.pm _eval_scope_parts $refs'        => 'PPI nodes',
  'Pl/Parser.pm _split_trailing_modifier $parts' => 'PPI tokens',
  'Pl/Parser.pm _process_block $arr'            => 'a section\'s lines of text',
  'Pl/Parser.pm _process_statement_at $out'     => 'a section\'s lines of text',
  'Pl/Parser.pm _facts_overlay_stmt_ok $seen_package' => 'a flag',
  'Pl/Parser.pm _parse_expression_form $keep'   => 'the slot for the generator and the node',
  'Pl/Parser2.pm _scan_eval_site_features $regions' => 'source regions',
  'Pl/Parser2.pm _scan_eval_site_features $r'   => 'source regions',
  'Pl/Parser2.pm _goto_nested_path $sk'         => 'PPI nodes',
  'Pl/Parser2.pm _goto_nested_path $br'         => 'PPI nodes',
  'Pl/Parser2.pm _span_rewrite $uses->[$j]'     => 'an index of names',
  'Pl/Parser2.pm _use_index $ix{span}{ $e->[0] }[1]' => 'an index of names',
  'Pl/Parser2.pm _use_spans $span[-1][1]'       => 'statement numbers',
  'Pl/Parser2.pm _split_stmts $forced'          => 'PPI nodes',
  'Pl/Parser2.pm _captured_in_subs $found'      => 'PPI nodes',
  'Pl/Parser2.pm _split_literal_list_decls $_->[0]' => 'Perl source in a string',
  'Pl/Parser2.pm _lower_block $seg[$i]'         => 'the list of a segment\'s forms, not a form',
  'Pl/Parser2.pm _lower_decl_stmt_kinds $our'   => 'a list of forms, not a form',
  'Pl/Parser2.pm _fallback_stmt_capture $defs_target' => 'a list of forms, not a form',
  'Pl/Stmt.pm local_paren_unwrap $nonws'        => 'PPI tokens',
);

my $IDX = qr/(?:->)?\[(?:[^\[\]]|\[[^\[\]]*\])*\]/;
my $FLD = qr/(?:->)?\{(?:[^{}]|\{[^{}]*\})*\}/;
my $TGT = qr/\$\w+(?:$IDX|$FLD|->\w+\b(?:\([^()]*\))?)*/;
my $SET = qr{(?:=(?![=~>])|(?:\.|//|\|\||&&|\+|-|x)=(?!=)|=~\s*(?:s|tr|y)\b(?!\s*=>))};

# The writes into an array (or a text) held by reference: [line, sub, target].
sub writes {
  my ($text) = @_;
  my $blank = sub { $_[0] =~ tr/\n//cdr };
  $text =~ s{^__(?:END|DATA)__\n.*}{}ms;
  $text =~ s{^(=[a-zA-Z].*?(?:^=cut\b|\z))}{ $blank->($1) }gemsx;
  $text =~ s{^[ \t]*#[^\n]*}{}gm;
  $text =~ s{(?<=\s)#\s[^\n]*}{}g;
  my @hit;
  my $note = sub { push @hit, [ @_ ] };
  # @$X = ...   @{ X } = ...   @$X[1, 2] = ...
  $note->($-[0], $1) while $text =~ /\@\{\s*($TGT)\s*\}\s*(?:\[[^\]]*\]\s*)?=(?![=~>])/g;
  $note->($-[0], $1) while $text =~ /\@(\$\w+)\s*(?:\[[^\]]*\]\s*)?=(?![=~>])/g;
  # splice / push / ... @$X; a list that a hash field or an accessor keeps is a collector,
  # unless the field is named for a form
  while ($text =~ /\b(?:splice|push|unshift|pop|shift)\b\s*\(?\s*\@(?:\{\s*($TGT)|(\$\w+))/g) {
    my ($at, $t) = ($-[0], $1 // $2);
    $note->($at, $t) if $t !~ /(?:\}|->\w+|\))\z/ || $t =~ /\b(?:\w*form|body)\b\W*\z/;
  }
  # $X->[N] = ...   $x[I][N] = ...   (not $x[N] = ..., an array of its own)
  while ($text =~ /(?<![\\\$\w\@%])(\$\w+(?:$IDX|$FLD)*$IDX)\s*$SET/g) {
    my ($at, $t) = ($-[0], $1);
    (my $base = $t) =~ s/$IDX\z//;
    $note->($at, $t) if $t =~ /->\[/ || $base =~ /\]\z/;
  }
  # $$X = ...   $$X =~ s/../../   $$X[N] = ...
  $note->($-[0], $1) while $text =~ /(?<![\\\$\w])\$(\$\w+)\s*(?:\[[^\]]*\]\s*)?$SET/g;
  # $_ = ... for @$X
  $note->($-[0], '$_') while $text =~ /\$_\s*$SET[^;\n]*\bfor(?:each)?\b\s*\(?\s*\@(?:\$|\{)/g;
  my (@sub, %seen);
  push @sub, [ $-[0], $1 ] while $text =~ /^\s*sub\s+(\w+)/gm;
  return map {
    my ($at, $t) = @$_;
    my ($in) = map { $_->[1] } reverse grep { $_->[0] <= $at } @sub;
    [ 1 + (substr($text, 0, $at) =~ tr/\n//), $in // '-', $t ];
  } sort { $a->[0] <=> $b->[0] } grep { !$seen{"@$_"}++ } @hit;
}
sub slurp { open my $fh, '<', $_[0] or die "$_[0]: $!"; local $/; return <$fh> }

my $root = "$FindBin::Bin/../..";
my @files;
File::Find::find({ no_chdir => 1, wanted => sub { push @files, $_ if m{\.pm\z} && !m{/Pl/t/\w+\.pm\z} } }, "$root/Pl");
my (@bad, %used);
for my $file (sort @files) {
  (my $rel = $file) =~ s{\A\Q$root\E/}{};
  next if $NO_FORMS{$rel};
  for my $w (writes(slurp($file))) {
    my $key = "$rel $w->[1] $w->[2]";
    $used{$key} = 1;
    push @bad, "$rel:$w->[0]: $w->[2] in $w->[1]" if !$HARMLESS{$key};
  }
}
is(join("\n", @bad), '', 'a form is rewritten in place by Pl::CLForm::rewrite only (#9181)')
  or diag('use Pl::CLForm::rewrite, or list the write in %HARMLESS with the reason it is no finished form');
# A listed write that has gone is no fault of whoever took it out: said, not failed.
note("no longer written, take it off the list: $_") for grep { !$used{$_} } sort keys %HARMLESS;
is(join("\n", grep { !-e "$root/$_" } sort keys %NO_FORMS), '', '... nor a listed file');
cmp_ok(scalar @files, '>', 20, '... over the whole of Pl/');

# The guard sees a write that forgets: the first is the base's own, without its count.
is(scalar(my @w = writes($_)), 1, "found: $_")
  for '      @$form = @$new;',
      '  @{ $kept->{form} } = @$new;',
      '  @$form[1, 2] = ($x, $y);',
      '  splice(@$form, 1, 1, $new);',
      '  push @{ $tail->{form} }, $arg;',
      '  $form->[1] = $gen->place_form($p);',
      '  $form->[1][2] //= $x;',
      '  $forms[0][1] = $x;',
      '  $$raw =~ s/a/(p-=~ b)/;',
      '  $_ = anew($_) for @{ $f->{body} };',
      "  \@\$form\n    = \@\$new;";
is(scalar(my @n = writes($_)), 0, "no write: $_")
  for '  my @new = @$form;', '  return if $form->[1] == 2;', '  if ($f->[0] =~ /x/) { }', '  $x[1] = 2;',
      '  push @{ $self->{_captured_decls} }, $c;', '  # @$form = @$new', '  $h{a} = 1;', "=pod\n\n  \@\$form = 1;\n\n=cut\n";

done_testing;
