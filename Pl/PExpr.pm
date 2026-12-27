# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::PExpr;

use v5.20;
use strict;
use warnings;

use Moo;
# use strictures 2;

use Scalar::Util qw/looks_like_number/;

use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use PPI::Dumper;
use Pl::CLForm ();
# For fh_bareword_shape — THE shape test for a bareword filehandle name, asked
# by four parse sites here and by the `defined FH` emitter — and for the plain
# `all_caps_shape` it is built on, which is the SAME convention asked without
# looking through a package qualifier (#820).  Pl::Environment has no Pl::
# dependencies of its own, so this cannot be circular.
use Pl::Environment ();

use Data::Dumper ();

# Diagnostic dumper for die() texts and DEBUG traces.  Core Data::Dumper, not
# Data::Dump: the compiler must run on a stock perl where only PPI and Moo were
# installed (the installer, CI, a user machine) -- Data::Dump is not core.
sub _dd {
  local $Data::Dumper::Terse    = 1;
  local $Data::Dumper::Indent   = 0;   # ONE line: a drop announcement keeps only the first line of its reason
  local $Data::Dumper::Sortkeys = 1;
  my $s = Data::Dumper::Dumper(map { _dd_compact($_) } @_);
  chomp $s;
  return $s;
}

# A PPI element dumps as `Class<content>` instead of its whole blessed hash
# (locations, separators ...): the token stream IS the diagnosis, the rest is
# noise in a `;; PARSE ERROR` comment.  One level into arrays and hashes, which
# is the shape every die() here hands over (the operand list being parsed).
sub _dd_compact {
  my ($v) = @_;
  return $v unless ref $v;
  if (Scalar::Util::blessed($v) && $v->isa('PPI::Element')) {
    (my $c = ref $v) =~ s/^PPI:://;
    my $txt = $v->can('content') ? $v->content : '';
    $txt = substr($txt, 0, 60) . '...' if length($txt) > 63;
    return "$c<$txt>";
  }
  return [ map { _dd_compact($_) } @$v ] if ref $v eq 'ARRAY';
  return { map { $_ => _dd_compact($v->{$_}) } keys %$v } if ref $v eq 'HASH';
  return $v;
}

use Pl::OpcodeTree;
use Pl::PExpr::Config;
use Pl::PExpr::TokenUtils;
use Pl::Bareword ();
use Pl::PExpr::StringInterpolation;


# Context constants
use constant {
    SCALAR_CTX  => 0,
    LIST_CTX    => 1,
    VOID_CTX    => 2,
    INHERIT_CTX => 3,  # inherit *wantarray* from dynamic scope; emit no binding
};

# Export for use in tests/other modules
use Exporter 'import';
our @EXPORT_OK = qw(SCALAR_CTX LIST_CTX VOID_CTX INHERIT_CTX);

# XXXX Unary ops have a different prio compared to list ops, se page 106.

# XXXX From 5.36 can do sub foo :lvalue ($x, $y = 1, @z) { .... }
#      https://perldoc.perl.org/perlsub#Signatures
#      Can PPI handle that?
#      Sub specs aren't relevant in expr parsing, of course. But do
#      need to know about L-value subs:
#      https://perldoc.perl.org/perlsub#Lvalue-subroutines
#      foo_lvalue_sub($bar) = some_expr(42);
#      Need to send them in to sub declares? Is it illegal syntax for
#      non L-value subs to do that?


# Debug tracing, as a COMPILE-TIME constant (#303 step 0, ruled s391): the
# ~50 `… if N & DEBUG` guards below are on the hottest paths in the compiler,
# and while DEBUG was a sub reading a file lexical it never inlined — the s386
# call trace measured 4.3M DEBUG calls per corpus transpile, all of them
# returning 0.  As a constant every guard folds away at compile time.
#
# Turning tracing on is therefore an ENV var, read once when this module is
# compiled, not a runtime setter:  PCL_PEXPR_DEBUG=N prove …
# The bits: 1 parse, 2 operator replacement, 4 parse_list, 8 handle_subcalls,
# 16 annotate_contexts, 32 string interpolation (StringInterpolation.pm).
use constant DEBUG => $ENV{PCL_PEXPR_DEBUG} // 0;



# Expression:
has e => (
  is        => 'ro',
  required  => 0,
);

# Parts of PPI get GC:ed, if there are no references to the PPI
# object!  So keep the PPI::Document alive to prevent tokens from
# becoming empty.  (This is probably only a problem when writing
# tests.)
has full_PPI => (
  is        => 'ro',
  required  => 0,
);


has node_tree => (
  is        => 'rw',
  default   => sub {return Pl::OpcodeTree->new(); },
);

has root => (
  is        => 'rw',
  default => sub { 0; },
);

# Declarations found during parsing (my, our, state, local)
# Each entry: { type => 'my'|'our'|'state'|'local', var => '$x' }
has declarations => (
  is        => 'rw',
  default   => sub { [] },
);

# String interpolation handler
has str_interpol => (
  is       => 'ro',
  default  => sub { Pl::PExpr::StringInterpolation->new() },
);


# Configuration object for operator precedence, function parameters, etc.
has config => (
  is       => 'ro',
  default  => sub { Pl::PExpr::Config->new() },
);

# Environment for declared subs, constants, etc.
# Optional - if not provided, only built-in functions are known.
has environment => (
  is        => 'ro',
  predicate => 'has_environment',
);

# Delegate configuration accessors
sub postfix { shift->config->postfix }
sub prefix { shift->config->prefix }
sub precedences { shift->config->precedences }
sub known_no_of_params { shift->config->known_no_of_params }
sub control_flow_ops   { shift->config->control_flow_ops }
sub statement_keywords { shift->config->statement_keywords }

# A NAMED UNARY OPERATOR, in perl's sense (toke.c): an operator whose operand
# is one term, binding LOOSER than the high-precedence binary ops and TIGHTER
# than comparison — so `f $x + 1` is f($x + 1) and `f "a" . "b"` is f("ab").
# A VIEW of the word's class (s543ag): word_class answers UNIOP -- a builtin
# the class table makes one, or a declared sub whose prototype does (#453).
# TOK, the call's head token when the caller has it, decides the gated and
# the overridden keywords (word_class).
sub is_named_unary {
  my ($self, $name, $tok) = @_;
  return $self->word_class($name, $tok) eq 'UNIOP' ? 1 : 0;
}

# True if TOKEN is an operator that acts as a unary PREFIX operator: the prefix
# set (! ~ \ ++ -- the DEREF CASTS $ @ % & * and the file-test ops -e/-f/-d/…)
# — i.e. operators whose operand is to their right.  Used to reduce a run of
# adjacent prefix operators inner-first (`!-e $x` => `!(-e $x)`).
#
# A Cast is one of them (#463 item 2).  op_info already calls every Cast a
# right-associative one-operand operator of precedence 90, and `\` — a Cast
# token too — has always answered YES here through the prefix table.  The
# other casts answered NO, so the ONE prefix op that outranks a cast (`++` /
# `--`, precedence 92) was reduced FIRST and then took the bare `$` cast token
# as its whole operand: `parse([Cast])` has no case for a lone cast, so the
# term walker declined and the STATEMENT WAS DROPPED (`++$$r`, `++${$r}`,
# `++${"name"}` and their `--` twins; every other prefix operator is at 90 and
# ties resolve rightmost, which is why `\$$r` / `!$$r` / `-$$r` always worked).
sub _is_prefix_op_token {
  my ($self, $tok) = @_;
  my $name = $self->is_token_operator($tok);
  return 0 unless defined $name;
  return 1 if ref($tok) eq 'PPI::Token::Cast';  # $ @ % & * \ — a deref cast
  my $info = $self->op_info($tok);
  return 0 unless $info && ($info->{no} // 0) == 1;
  return 1 if exists $self->prefix->{$name};   # ! ~ \ ++ -- -e -f …
  return 1 if $name =~ /^-[A-Za-z]$/;          # any file-test operator
  return 0;
}

# Is $e->[$j] a UNARY operator: a prefix operator, or a `-` / `+` whose left
# neighbour is an operator (the binding loop's positional reading of unary
# minus / plus)?  Asked for the right operand of `**` (s543i).
sub _is_unary_at {
  my ($self, $e, $j) = @_;
  return 0 unless $j >= 1 && $j < @$e;
  return 1 if $self->_is_prefix_op_token($e->[$j]);
  my $name = $self->is_token_operator($e->[$j]) // '';
  return 0 unless $name eq '-' || $name eq '+';
  return $self->is_token_operator($e->[$j - 1]) ? 1 : 0;
}

# Token utilities for type checking
has token_utils => (
  is       => 'ro',
  default  => sub { Pl::PExpr::TokenUtils->new() },
);

# Parser reference for recursive block parsing
has parser => (
  is        => 'ro',
  required  => 0,
  predicate => 'has_parser',
);

# Phase B1 (docs/plan-one-compiler-s411.md): an ANALYSIS parse wants the
# expression's SHAPE — VarAnnotator's tree walk, Parser2's
# _with_analysis_parse callers — never its emission.  Under analysis_only the block
# sites (map/grep/sort/eval/do/&-proto/anon sub) build their lambda nodes
# with NO body: neither the structural route (the parser's `_v2_embed` hook)
# nor v1's text compile of the block runs, so an analysis parse compiles
# nothing and emits nothing — the discarded ~900 block compiles per corpus
# measured s411, and with them the reason those callers had to save/restore
# the parser's emission buckets.  A body-less lambda node reaching an
# emitter DIES there (rule 12): analysis trees never reach emission.
has analysis_only => (
  is      => 'ro',
  default => sub { 0 },
);


# Delegate token utility methods
sub is_atomic { shift->token_utils->is_atomic(@_) }
sub is_regexp { shift->token_utils->is_regexp(@_) }
sub is_string { shift->token_utils->is_string(@_) }
sub is_number { shift->token_utils->is_number(@_) }
sub is_var { shift->token_utils->is_var(@_) }
sub is_arrow_op { shift->token_utils->is_arrow_op(@_) }
# The five brace predicates are stateless one-liners in TokenUtils and never
# read their invocant, so they are called as FUNCTIONS — no accessor, no
# method dispatch — is_hash_braces is the compiler's hottest predicate
# (#387 family 34, s413).  The rest keep the delegating shape: some of them
# call sibling predicates on $self.
sub is_arr_or_hash_braces { Pl::PExpr::TokenUtils::is_arr_or_hash_braces(@_) }
sub is_arr_braces { Pl::PExpr::TokenUtils::is_arr_braces(@_) }
sub is_hash_braces { Pl::PExpr::TokenUtils::is_hash_braces(@_) }
sub is_inline_hash { Pl::PExpr::TokenUtils::is_inline_hash(@_) }
sub is_inline_arr { Pl::PExpr::TokenUtils::is_inline_arr(@_) }
# The word `isa` is the infix operator only where the keyword is in force: a
# USER sub named `isa` where the feature is not (`sub isa {...} (isa 1, 2)`)
# is an ordinary call, by the one answer _gated_sub_here asks (#4703; the
# statement was dropped, "Fell through").
sub is_token_operator {
  my ($self, $tok) = @_;
  my $op = $self->token_utils->is_token_operator($tok);
  return undef if defined $op && $op eq 'isa' && $self->_gated_sub_here('isa', $tok);
  return $op;
}
sub is_list { shift->token_utils->is_list(@_) }
sub is_word { shift->token_utils->is_word(@_) }
sub is_internal_node_type { shift->token_utils->is_internal_node_type(@_) }

# WHAT IS THE WORD TOK, standing in SLOT?  Pl::Bareword::kind, the one answerer
# (#7073), given the site this parse stands at.  NAME: the word's text where it
# is not the token's own (`-WORD`).
sub word_kind {
  my ($self, $tok, $slot, $name) = @_;
  my $site = Pl::Bareword::site($self->has_environment ? $self->environment : undef, $tok,
               in_eval => $self->has_parser && $self->parser->eval_mode ? 1 : 0);
  return Pl::Bareword::kind($name // $tok->content, $slot, $site);
}

# Is NAME a zero-argument function — `use constant NAME => …`, `sub NAME () {…}`,
# a `*NAME = sub () {…}` glob install?  Perl calls such a word a TERM, and that
# one fact decides two things in this file: the word lowers to a call with no
# arguments (the bareword branch of parse()), and it is NOT a print filehandle
# (`print FOO . "b"` is a concatenation, `print STDOUT -1` is a handle plus an
# argument).  ONE copy, because the two readings must never disagree — a word
# that is a term for one of them and a handle for the other is how
# `print FOO x 3` came to be dropped whole (task #361).
sub _is_zero_arg_func {
  my ($self, $name) = @_;
  return 0 unless $self->has_environment && $self->environment->has_prototype($name);
  # ONE reading of the record shape (Pl::Environment::proto_is_zero_arg): the
  # same question decides whether a module's prototype crosses a `use`
  # (Parser::_merge_module_prototypes), and the two tests had drifted apart
  # into a bug — see #365.
  return $self->environment->proto_is_zero_arg(
           $self->environment->get_prototype($name));
}

# The maximal run of DEREF Cast tokens immediately before position $p in @$e.
# Returns the index of the FIRST (outermost) cast, or $p itself when the
# token before $p is not a deref cast.  The caller takes @$e[$start .. $p-1]
# as the casts and splices that same span.  See the "THE CAST RUN (#305)"
# comment at the Case 0-3 dispatch for what the run means; both
# cast-consuming sites read it through this ONE helper.
#
# `\` STOPS THE RUN (#861).  PPI tags it PPI::Token::Cast like the sigils,
# but it is not a deref: the term grammar is `cast* primary postfix*` with
# `cast := $ @ % & *` (docs/pexpr-term-parsing-review.md), and `\` is a
# prefix OPERATOR that takes the whole reduced term — `\$$h{k}` is
# `\( ${$h}{k} )`, the same thing `\$h->{k}` is.  Walking over it made the
# run two casts long, which sent the subscript down the #305 widened path
# and then SPLICED THE `\` AWAY with the rest of the run: `\$$h{k}`,
# `\${$h}{k}`, `\$$a[0]` and `\${$a}[0]` all emitted the element's VALUE
# with no p-backslash at all, so the "reference" was not one and the write
# through it went nowhere — silent wrong twice over.
sub _cast_run_start {
  my ($self, $e, $p) = @_;
  my $s = $p;
  $s-- while $s >= 1
          && ref($e->[$s-1]) eq 'PPI::Token::Cast'
          && $e->[$s-1]->content ne '\\';
  return $s;
}

# THE METHOD-NAME OPERAND at index $k, right after an arrow, when it is a
# SCALAR: perly.y's `scalar` rule, `$` applied to a name, to another such
# scalar or to a block -- `$name`, `$$name`, `$$$name`, `${ EXPR }`.  Returns
# the index of its last element, or undef when no such operand starts there
# (a word, a subscript, `$*`, `@[...]`).  The chain walker and the arrow
# reduction both ask it (#6977).
sub _dynamic_method_end {
  my ($self, $e, $k) = @_;
  my $s = $k;
  $k++ while ref($e->[$k]) eq 'PPI::Token::Cast' && $e->[$k]->content eq '$';
  my $r = ref($e->[$k]);
  return $k if ($r eq 'PPI::Token::Symbol' || $r eq 'PPI::Token::Magic')
            && $e->[$k]->content =~ /^\$/;
  return $k if $r eq 'PPI::Structure::Block' && $k > $s;
  return undef;
}

# Does the element at $k, with the cast run in front of it, stand right after
# an arrow -- a method name `-> m`, `-> $m`, `-> $$m`, `-> ${ EXPR }`?
sub _follows_arrow {
  my ($self, $e, $k) = @_;
  my $s = $self->_cast_run_start($e, $k);
  return $s >= 1 && $self->is_arrow_op($e->[$s - 1]);
}

# True when every cast in @$e[$from .. $to] is a scalar deref '$'.  An inner
# non-'$' cast is not a deref level (there is no slice-of-a-slice), so a run
# that fails this keeps the pre-#305 single-cast handling rather than being
# folded into the base.
# The ARROW twin of _all_scalar_casts (#3340): a glob cast is a deref level
# too before a real arrow -- `*$g->{k}` is `(*$g)->{k}`, the glob's hash
# (probed; IO::Compress::Base::Common writes `*$obj->{Closed}`).  The METHOD
# arms keep _all_scalar_casts: `*$o->m` dies in perl ("without a package
# or object reference"), there is nothing to fold.
sub _all_arrow_deref_casts {
  my ($self, $e, $from, $to) = @_;
  return 0 if $from > $to;
  for my $k ($from .. $to) {
    return 0 if ref($e->[$k]) ne 'PPI::Token::Cast'
             || ($e->[$k]->content ne '$' && $e->[$k]->content ne '*');
  }
  return 1;
}

sub _all_scalar_casts {
  my ($self, $e, $from, $to) = @_;
  return 0 if $from > $to;
  for my $k ($from .. $to) {
    return 0 if ref($e->[$k]) ne 'PPI::Token::Cast'
             || $e->[$k]->content ne '$';
  }
  return 1;
}

# THE INVOCANT of an arrow at index $i (#1620).  It is not simply $e->[$i-1]:
# a leading run of SCALAR-DEREF casts binds WITH the target, because perl's
# sigil deref is part of the TERM and `->` cannot get between them —
# `$$r->who` is `${$r}->who`, `$$$rr->who` is `${${$rr}}->who` (probed).
# `\` is excluded by _cast_run_start: `\` IS an operator, and a lower-precedence
# one, so `\$x->m` is `\($x->m)` (probed: `ref(\$h->self)` is REF).  A run that
# contains a non-`$` cast keeps the single-token reading — there is no deref
# level to fold (`@$r` is already the array).
#
# Returns ($node_id, $start): $start is the index the caller must splice FROM
# — the cast run's start, not $i-1.  This is the one reading of a rule two
# sibling arms already had privately: #305 for `$$r->(...)` and #211 for
# `$$r->{k}` / `$$r->[0]`.  The METHOD arms (and the postfix-deref arms) did
# not, so `$$r->who` parsed as `${ $r->who }` and died on an unblessed ref.
#
# $GLOB_TOO is the CALL arm's and the POSTFIX-DEREF arms' (#7520): there a `*`
# cast is a level of the target too, as before a subscript -- `*{"n"}->(1)` calls
# the glob's CODE, `*$g->@*` is its array -- so they ask the subscript arm's
# predicate, _all_arrow_deref_casts.
sub _arrow_invocant {
  my ($self, $e, $i, $glob_too) = @_;
  my $start = $self->_cast_run_start($e, $i - 1);
  my $all   = $glob_too ? $self->_all_arrow_deref_casts($e, $start, $i - 2)
                        : $self->_all_scalar_casts($e, $start, $i - 2);
  $start = $i - 1 if !$all;
  return ($self->parse([ @$e[$start .. $i - 1] ]), $start);
}


# ----------------------------------------------------------------------
# See PPI tree:

#$ pd -E 'use PPI; use PPI::Dumper;  \
#         $doc = PPI::Document->new(\"(5 + 3) * 10) + \$q[1][3];"); \
#         $dmp = PPI::Dumper->new( $doc ); $dmp->print; $cs=$doc->children();'


# ----------------------------------------------------------------------
# External API:
sub parse_expr_to_tree {
  my $self      = shift;
  my $e         = shift // $self->e;

  # Clear declarations from any previous parse
  $self->declarations([]);

  my @exprs     = @$e;          # Copy

  # Handle declarators (my, our, state, local)
  @exprs = $self->extract_declarations(\@exprs);

  # XXXX Clear any stored temporary stuff??
  # Clear node tree here?
  my $root_id   = $self->parse(\@exprs);
  # say "--------- Root id: $root_id"   if 1 & DEBUG;
  $self->set_top_node_id($root_id);

  # Return declarations too in list context (for proper scope handling)
  # Usage: my ($tree, $decls) = $parser->parse_expr_to_tree($expr);
  return wantarray ? ($root_id, $self->declarations) : $root_id;
}


# WHAT MAY STAND INSIDE `<…>` AND STILL BE A READLINE — the two predicates
# perlop's whitelist names: "a filehandle, or a simple scalar variable
# containing a filehandle name, typeglob, or typeglob reference"; everything
# else is a filename PATTERN to be globbed.
#
# A handle NAME is a perl identifier, and under `use utf8` that means UNICODE
# word characters — `[^\W\d]\w*`, not `[A-Za-z_]\w*`.  An ASCII-only test reads
# `<ＦＨ>` as a filename pattern and silently globs it.  A package QUALIFIER is
# allowed on both: `<main::FH>` is a handle and `<$main::fh>` reads a line
# (both probed vs perl 5.40.3).  So is a LEADING `::` on a handle (task #4844):
# `<::H>` reads main's H in perl; it globbed the pattern "::H" here.
#
# TWO CALLERS, and they must agree: the readline/glob decision in `parse`, and
# `_fix_ppi_glob_after_block`, which REBUILDS the token PPI split into
# `< … >` in term position (PPI bug §14).  They had drifted — the rebuild's
# copies were ASCII-only — so `$a .= <Ạ>` was dropped whole while `my $x = <Ạ>`
# compiled (t/uni/readline.t, two census drops).
sub _readline_bareword_name_p {
  my ($s) = @_;
  return (defined $s && $s =~ /\A(?:::)?[^\W\d]\w*(?:::[^\W\d]\w*)*\z/) ? 1 : 0;
}

sub _readline_scalar_name_p {
  my ($s) = @_;
  return (defined $s && $s =~ /\A\$(?:[^\W\d]\w*::)*[^\W\d]\w*\z/) ? 1 : 0;
}


# A WORD after `->` is a METHOD NAME — the one predicate (tasks #481/#482).
#
# perl allows ANY identifier as a method name, keywords included: `$o->state`,
# `$o->my`, `$o->print`, `$o->length` are all method calls, because after `->`
# the lexer is looking for a method name, not for a term.  Two passes here used
# to read such a word as something else and each one LOST it:
#
#   * extract_declarations stripped `state`/`my`/`our`/`local` as a declarator,
#     so `$one->state` reached the postfix-`->` handler with NOTHING after the
#     arrow and the compiler died on `$nxt->content()` (#482 — the message
#     named PPI's API, not the construct);
#   * the fat-comma pass autoquoted the word on the left of `=>`, so
#     `is $csv->module => 'M'` turned the METHOD NAME into a string and left
#     the arrow with no word at all (#481).
#
# The same fact already lives in the term walker (a word directly before `->`
# is an invocant; a position directly after `->` is never a term start), which
# is why the chain `$o->thing` parses — it is only these two rewrites that read
# the word before anyone asks the walker.  Both now ask HERE, so the two
# spellings cannot drift apart again (CLAUDE.md rule 11).
#
# The scan skips whitespace because extract_declarations sees the raw token
# list (cleanup_for_parsing's array has none).  A NON-arrow previous token
# answers 0 immediately: `my $x`, `local $/`, `state $n` and a fat-comma key
# all reach this with an operator, a comma or nothing before them.
sub _word_is_method_name {
  my ($self, $e, $i) = @_;
  return 0 if !ref($e) || $i <= 0;
  for (my $j = $i - 1; $j >= 0; $j--) {
    my $t = $e->[$j];
    next if ref($t) && ref($t) =~ /::Whitespace$/;
    return $self->is_arrow_op($t) ? 1 : 0;
  }
  return 0;
}

# Does the fat comma after it QUOTE the word at $e->[$i]?  perl's `=>` quotes
# the identifier on its left whatever the identifier spells -- a declarator, a
# statement keyword, a quote-like operator's name (perlop "Comma Operator";
# toke.c checks for `=>` before it looks the word up as a keyword) -- unless
# it is a METHOD NAME after `->` (#481) or a qualified name callable here
# (#4701).  ONE predicate: the fat-comma rewrite in cleanup_for_parsing asks
# it, and so does every pass that would otherwise read the word as a keyword
# first -- extract_declarations stripped `state` / `my` / `our` / `local`
# before `=>` as a declarator, which dropped the key AND moved the fat comma
# onto the word before it: `f 1, state => 5` passed (1, 5), and `f state => 7;`
# quoted `f` itself and the call became a void list -- a statement gone with
# no announcement (#5515).  Whitespace and comments between the word and the
# `=>` are skipped (extract_declarations sees the raw tokens; a newline may
# sit there).
sub _fat_comma_quotes_word {
  my ($self, $e, $i) = @_;
  my $w = $e->[$i];
  return 0 unless ref($w) eq 'PPI::Token::Word';
  my $j = $i + 1;
  $j++ while $j < @$e && ref($e->[$j]) =~ /::(?:Whitespace|Comment)$/;
  return 0 unless $j < @$e && ref($e->[$j]) eq 'PPI::Token::Operator'
               && $e->[$j]->content eq '=>';
  return 0 if $self->_word_is_method_name($e, $i);
  return 0 if $self->_qualified_word_callable($w);
  return 1;
}


# Extract declarations (my, our, state, local) from expression.
# Returns modified expression with declarators stripped.
# Records declarations in $self->declarations for later retrieval.
#
# This implements proper Perl 5.10+ semantics where:
#   my $x = 10 if $condition;
# is equivalent to:
#   my $x;                    # Declaration always happens
#   $x = 10 if $condition;    # Assignment is conditional
sub extract_declarations {
  my $self  = shift;
  my $exprs = shift;
  # WHICH declarators this call may strip.  Default: all four, which is what
  # every statement-level caller wants.  The single-element unwrap in parse()
  # passes only the three LEXICAL ones for a Statement::Expression (#1178):
  # `local`'s dynamic binding is lowered from the token itself on that route —
  # `@{1, local $x[0][0]}` emits `(pl-local …)` — and stripping the word there
  # silently deletes the restore.
  my $kinds = shift || 'my|our|state|local';

  my @result;

  for (my $ix = 0; $ix < scalar(@$exprs); $ix++) {
    my $item = $exprs->[$ix];
    # Check for PPI::Statement::Variable (wraps 'my $x = ...' etc)
    if (ref($item) eq 'PPI::Statement::Variable') {
      my @children = $item->children();
      my $decl_type;
      my @vars;
      my @rest;
      my $in_decl = 1;
      my $decl_list;  # The original Structure::List for list-form declarations

      for my $child (@children) {
        # Skip whitespace
        next if ref($child) =~ /::Whitespace$/;

        if ($in_decl && ref($child) eq 'PPI::Token::Word') {
          my $word = $child->content();
          if ($word =~ /^(?:$kinds)$/) {
            $decl_type = $word;
            next;
          }
        }

        if ($in_decl && ref($child) eq 'PPI::Token::Symbol') {
          push @vars, $child->content();
          next;
        }

        # Handle list declarations: my ($x, $y) = ...
        if ($in_decl && ref($child) eq 'PPI::Structure::List') {
          $decl_list = $child;  # Remember the original list structure
          # Extract all Symbol tokens from inside the list
          my @list_children = $child->children();
          for my $lc (@list_children) {
            # Skip whitespace
            next if ref($lc) =~ /::Whitespace$/;
            # Handle Statement::Expression wrapper
            if (ref($lc) eq 'PPI::Statement::Expression'
                || ref($lc) eq 'PPI::Statement') {
              for my $sc ($lc->children()) {
                if (ref($sc) eq 'PPI::Token::Symbol'
                    || ref($sc) eq 'PPI::Token::Magic') {
                  push @vars, $sc->content();
                }
              }
            }
            # Direct Symbol in list (less common)
            elsif (ref($lc) eq 'PPI::Token::Symbol'
                   || ref($lc) eq 'PPI::Token::Magic') {
              push @vars, $lc->content();
            }
          }
          next;
        }

        # Once we hit an operator or anything else, we're past declarations
        $in_decl = 0;
        push @rest, $child;
      }

      # Record the declarations
      if ($decl_type && @vars) {
        for my $var (@vars) {
          push @{$self->declarations}, { type => $decl_type, var => $var };
          # For 'our' declarations, also register in the environment so that
          # ExprToCL can emit package-qualified names when needed (e.g. in
          # lambdas inside inline package blocks where in-package is not in
          # effect at read time).
          if ($decl_type eq 'our' && $self->environment) {
            my $pkg = $self->environment->current_package // 'main';
            $self->environment->add_our_variable($pkg, $var);
          }
        }
        say "extract_declarations: Found $decl_type for: ", join(", ", @vars)
            if 1 & DEBUG;
      }

      # Add the remaining expression parts (without the declarator)
      # The variable itself stays - just the 'my'/'our'/etc is stripped
      if (@vars) {
        if ($decl_list) {
          # List-form: my ($k,$v) = expr → keep Structure::List intact so
          # the binary-op parser sees ($k,$v) as a single LHS unit.  Tag it so
          # the funcall-paren detector won't mistake a stripped `my(...)` for a
          # call's own argument parens (`f my($y), LIST` → f($y, LIST), not f($y)).
          $decl_list->{_pcl_decl_list} = 1;
          push @result, $decl_list;
        } else {
          # Scalar-form: my $x = expr → single Symbol token
          for my $var (@vars) {
            push @result, PPI::Token::Symbol->new($var);
          }
        }
      }
      push @result, @rest;
    }
    # Check for standalone declarator word at start of expression.
    # Accept an explicit CORE:: prefix (CORE::state $y = ...) — PCL has no
    # overridable builtins, so CORE::<declarator> is the bare declarator.
    elsif (ref($item) eq 'PPI::Token::Word'
           && $item->content() =~ /^(?:CORE::)?($kinds)$/
           && !$self->_word_is_method_name($exprs, $ix)
           && !$self->_fat_comma_quotes_word($exprs, $ix)) {
      my $decl_type = $1;

      # Look ahead for the variable in the next items
      # (This handles cases where expression is a flat array of tokens)
      # Skip this token; next iteration should find the variable
      # We just record that we saw a declarator
      $self->{_pending_decl} = $decl_type;
      say "extract_declarations: Pending declarator: $decl_type"
          if 1 & DEBUG;
    }
    elsif ($self->{_pending_decl}
           && (ref($item) eq 'PPI::Token::Symbol'
               || ref($item) eq 'PPI::Token::Magic')) {
      # Found variable after declarator (Symbol or Magic like $/)
      my $var = $item->content();
      my $decl = $self->{_pending_decl};
      push @{$self->declarations}, { type => $decl, var => $var };
      say "extract_declarations: Found ", $decl, " $var"
          if 1 & DEBUG;
      # Register our vars in environment so gen_leaf can qualify them.
      if ($decl eq 'our' && $self->environment) {
        my $pkg = $self->environment->current_package // 'main';
        $self->environment->add_our_variable($pkg, $var);
      }
      delete $self->{_pending_decl};
      push @result, $item;  # Keep the variable, just stripped the declarator
    }
    # Handle list after declarator: my ($x, $y) = ...
    elsif ($self->{_pending_decl}
           && ref($item) eq 'PPI::Structure::List') {
      my $decl_type = $self->{_pending_decl};
      my @vars;
      # Extract all Symbol tokens from inside the list
      for my $lc ($item->children()) {
        next if ref($lc) =~ /::Whitespace$/;
        if (ref($lc) eq 'PPI::Statement::Expression'
            || ref($lc) eq 'PPI::Statement') {
          for my $sc ($lc->children()) {
            if (ref($sc) eq 'PPI::Token::Symbol'
                || ref($sc) eq 'PPI::Token::Magic') {
              push @vars, $sc->content();
            }
          }
        }
        elsif (ref($lc) eq 'PPI::Token::Symbol'
               || ref($lc) eq 'PPI::Token::Magic') {
          push @vars, $lc->content();
        }
      }
      # Record declarations
      for my $var (@vars) {
        push @{$self->declarations}, { type => $decl_type, var => $var };
      }
      say "extract_declarations: Found $decl_type for list: ", join(", ", @vars)
          if 1 & DEBUG;
      delete $self->{_pending_decl};
      $item->{_pcl_decl_list} = 1;  # see note at the Statement::Variable branch
      push @result, $item;  # Keep the list structure
    }
    elsif (ref($item) =~ /::Whitespace$/) {
      # Keep whitespace, don't reset pending declarator
      push @result, $item;
    }
    else {
      delete $self->{_pending_decl} if exists $self->{_pending_decl};
      push @result, $item;
    }
  }

  return @result;
}


# ----------------------------------------------------------------------

sub parse {
  my $self      = shift;
  my $e         = shift // $self->e;

  if ($self->is_list($e)) {
    # if (ref($e) eq 'PPI::Structure::List') {
    my @list    = $self->children();
    $e          = \@list;
  }

  $e            = $self->cleanup_for_parsing($e);
  $self->_fold_braced_punct_magic($e);
  $self->_retag_magic_array_index($e);
  $self->_default_filetest_operand($e);
  # Collapse dynamic typeglob-slot *{EXPR}{SLOT} into a single glob_slot node
  # BEFORE handle_subcalls, so a preceding named unary grabs the whole glob-slot
  # as its argument (e.g. `defined *{$g}{CODE}` in Sub::Override) instead of just
  # the Cast '*'.  Without parens, handle_subcalls would otherwise orphan the
  # trailing {EXPR}{SLOT} blocks and the parse would fall through.
  $self->_mark_list_slice_runs($e);
  $self->_insert_elided_call_arrows($e);
  $self->_precollapse_dyn_glob_slots($e);
  $self->handle_subcalls($e);
  say "parse: //////  After calling handle_subcalls, in param:"  if 1 & DEBUG;
  say _dd($e)      if 1 & DEBUG;

  # Empty expression: () or empty list — generate an empty progn node.
  # In list context this becomes (vector), in scalar context (progn).
  if (scalar(@$e) == 0) {
    my ($node, $id) = $self->make_node_insert('progn');
    return $id;
  }

  # - - - Handle just one item:
  if (scalar(@$e) == 1) {
    my $e1      = $e->[0];

    if (ref($e1) eq "PPI::Statement::Expression"
        || ref($e1) eq "PPI::Statement"
        || ref($e1) eq "PPI::Statement::Break"
        || ref($e1) eq "PPI::Statement::Variable"
        || (ref($e1) eq "PPI::Statement::Include"
            && ($e1->type // '') eq 'require')) {
      # Usually puts an expression object around the items in expr list.
      # Also handles Statement::Break (return/last/next) and
      # Statement::Variable (`my $x = ...`).  And a `require` run in parens:
      # PPI classes a statement by its FIRST token, so `(require A)` inside a
      # list is a Statement::Include, while `my $v = require A` is two tokens
      # of a plain statement -- the same term once unwrapped (#4364; it used
      # to fall through to "single node of unknown type", a statement drop).
      #
      # STRIPPING THE DECLARATOR IS PART OF UNWRAPPING (#1178).  Which of the
      # two classes PPI hands us is decided by the run's FIRST token, not by
      # whether it contains a declarator: `(my $q = 3)` is a
      # Statement::Variable, `(open my $fh, "<", $p)` — the same declaration,
      # one token later — is a Statement::Expression.  While only the
      # Statement::Variable arm stripped, the second spelling reached the
      # operator loop with a bare `my` Word in it, which became a call to the
      # non-existent op `(p-my $fh "<" $p)` and killed the whole file at load.
      # Every other route into a token run already strips here
      # (parse_expr_to_tree, parse_list), so this is the one that was missing.
      my $kids  = $self->remove_expression_object_around($e1);
      # Extract declarations (strips the declarator, keeps the variable).
      #
      # `local` is in the set for the Statement::Variable spelling ONLY, and
      # that asymmetry is measured, not a guess.  On the Statement::Expression
      # route the `local` WORD has its own lowering — `@{1, local $x[0][0]}`
      # emits `(pl-local …)` — so stripping it there DELETES a working dynamic
      # binding (perl-tests/multideref.t:220 caught it, and it was the ONE
      # corpus diff this change produced).  On the Statement::Variable route
      # there is no such lowering: leaving the word makes `f((local $g = 1))`
      # a call to a sub named `local`.  Stripping it there loses the RESTORE
      # instead — the pre-existing bug #1192, smaller than a crash and not
      # this task's to fix.
      my @stripped = $self->extract_declarations(
        $kids,
        ref($e1) eq 'PPI::Statement::Variable' ? 'my|our|state|local'
                                               : 'my|our|state');
      return $self->parse(\@stripped);
    }

    # A parenthesised expression.  PPI normally labels `(...)` as Structure::List,
    # but in a postfix conditional whose condition STARTS with a parenthesised
    # group followed by an operator — `return X if (A) || (B)` — PPI mislabels the
    # leading `(A)` as a Structure::Condition (the bracket type it uses for
    # `if (...)`).  Both are just a parenthesised expression here, so treat them
    # identically: parse the inner children.  (Found in Math::BigInt via the CPAN
    # test-suite survey.)
    if (ref($e1) eq 'PPI::Structure::List'
        || ref($e1) eq 'PPI::Structure::Condition') {
      my @list    = $e1->children();
      $e          = \@list;
      return $self->parse($e);
    }

    # Handle Block structures (used in braced derefs like ${$ref}, @{$expr})
    if (ref($e1) eq 'PPI::Structure::Block') {
      # Perl: a LONE bareword in a deref block is autoquoted — ${foo}/@{foo}/
      # %{foo} mean the symbolic refs ${"foo"}/@{"foo"}/%{"foo"} (the package
      # variable named foo), NEVER a sub call (you must write {foo()} to call).
      # PPI would otherwise parse the bareword as a function call (pl-foo), which
      # is undefined at runtime.  Replace it with a string literal so the cast
      # (p-cast-@ / p-cast-$ / p-cast-%) does the symbolic deref.
      if (defined(my $bw = _block_sole_bareword($e1))) {
        my $str = PPI::Token::Quote::Single->new("'$bw'");
        return $self->make_node($str);
      }
      # An EMPTY `{}` in term position is an anonymous HASH, never a block —
      # perl's toke.c decides that on the very next character after the brace,
      # with no ambiguity to resolve.  PPI already labels `{}` a Constructor
      # everywhere it can (`my $x = {}`, `return {}`, `[ {} ]`, `f({})`); the
      # one place it still says Block is after a bareword in paren-less
      # list-operator position — `f {}`, `explain {}` — which is exactly this
      # arm.  Falling through to the block-body parse below produced an empty
      # ARRAY there (`ref` said "" and the call lost an argument), task #276.
      #
      # This is NOT folded into _block_is_hash_constructor: that predicate
      # answers the map/grep/(&@) BODY question, where a bare `{}` is not valid
      # perl at all (`map {} (1,2)` is a syntax error), so widening it would be
      # a claim about input principle 9 says we do not have to read.
      # (#2085's brace group OPENING a deref block, `%{{ map … }}`, is PPI's
      # Constructor since PPI §59, group AP: no Block reaches this arm.)
      if (_block_is_hash_constructor($e1) || _block_is_empty($e1)) {
        my @list    = $e1->children();
        if (@list == 1 && ref($list[0]) eq 'PPI::Statement') {
          @list = $list[0]->children();
        }
        my $e_list  = $self->cleanup_for_parsing(\@list);
        $e_list     = $self->remove_expression_object_around($e_list);
        my $x = $self->parse_list($e_list);
        my($top_node, $top_id) = $self->make_node_insert('hash_init');
        for (@$x) { $self->add_child_to_node($top_id, $_) }
        return $top_id;
      }
      my @list    = $e1->children();
      $e          = \@list;
      return $self->parse($e);
    }

    say "parse: ///// Just 1! Ref: ", ref($e1)     if 1 & DEBUG;

    # - - - Trivial cases:
    if ($self->is_atomic($e1)) {
      # Check if it's a string that needs interpolation
      my $str_type = $self->is_string($e1);
      if ($str_type && $str_type == 2) {
        # String needs interpolation
        say "parse(): String needs interpolation"      if 1 & DEBUG;
        return $self->str_interpol->parse_interpolated_string($self, $e1);
      }
      
      # Simple atomic value
      my $id    = $self->make_node($e1);
      say "parse(): Made node $id of atomic."      if 1 & DEBUG;
      return $id;
    }

    # - - - We have already made a tree out of all the Expr!
    return $self->id_of_internal_node($e1)
        if $self->is_internal_node_type($e1);

    # - - - Regular expression?
    if ($self->is_regexp($e1)) {
      my $id    = $self->make_node($e1);
      
      my $node  = $self->get_a_node($id);
      # Does regex have match context (from =~ or !~)
      if ($node->{_has_match_context}) {
        say "parse(): Regexp has match context, no $_ wrapping"  if 1 & DEBUG;
        return $id;
      }

      # Standalone regex. Wrap with '$_ =~'
      say "parse(): Found standalone regexp, add '\$_ =~'"       if 1 & DEBUG;
      # Create =~ operator node
      my ($match_node, $match_id) = $self->make_node_insert('=~');

      # Create $_ as left operand
      my $underscore = PPI::Token::Symbol->new('$_');
      my $underscore_id = $self->make_node($underscore);

      # Create regex as right operand
      my $regex_id = $self->make_node($e1);

      # Build tree: =~($_, /pattern/)
      $self->add_child_to_node($match_id, $underscore_id);
      $self->add_child_to_node($match_id, $regex_id);
      
      say "parse(): Made $match_id of \$_ =~ regexp." if 1 & DEBUG;
      return $match_id;
    }

    # - - - Hash constant?
    if ($self->is_inline_hash($e1) || $self->is_inline_arr($e1)) {
      my @list    = $e1->children();
      # Seems to be different for hash/arr constants??
      if (scalar(@list) == 1 && ref($list[0]) eq 'PPI::Statement')  {
        # XXXX Is this PPI change???
        @list     = $list[0]->children();
      }
      my $e_list  = $self->cleanup_for_parsing(\@list);
      $e_list     = $self->remove_expression_object_around($e_list);
      my $x = $self->parse_list($e_list);

      my $type    =  ($self->is_inline_arr($e1)) ? 'arr_init' : 'hash_init';
      my($top_node, $top_id) = $self->make_node_insert($type);
      for(@$x) {
        $self->add_child_to_node($top_id, $_);
      }
      return $top_id;

    }

    # - - - Quote-like words (qw)?
    if (ref($e1) eq 'PPI::Token::QuoteLike::Words') {
      say "parse(): Found qw() - converting to list"         if 1 & DEBUG;

      # qw(a b c) becomes a list of string literals
      my @words = $e1->literal();  # PPI extracts the words

      # Create a progn node with word children
      my ($progn_node, $progn_id) = $self->make_node_insert('progn');

      for my $word (@words) {
        # Create a string token for each word
        my $str_token = PPI::Token::Quote::Single->new("'$word'");
        my $word_id = $self->make_node($str_token);
        $self->add_child_to_node($progn_id, $word_id);
      }

      say "parse(): Made qw() progn node $progn_id with ",
           scalar(@words), " words"                           if 1 & DEBUG;
      return $progn_id;
    }


    # - - - Readline operator <FH> or <$fh>, or file glob <*.txt>?
    if (ref($e1) eq 'PPI::Token::QuoteLike::Readline') {
      say "parse(): Found readline/glob operator"    if 1 & DEBUG;
      my $content = $e1->content;
      # Extract the content from <...>
      $content =~ /^<(.*)>$/;
      my $inner = $1;

      # Readline or file glob — perlop states the rule as a WHITELIST, and it
      # is the readline side that is narrow: "If what's within the angle
      # brackets is neither a filehandle nor a simple scalar variable
      # containing a filehandle name, typeglob, or typeglob reference, it is
      # interpreted as a filename pattern to be globbed."  So `<>` (ARGV), a
      # bareword handle and `<$fh>` are readline; EVERYTHING else globs.
      #
      # This test used to be the inverse — a blacklist of glob metacharacters
      # — so `<~>` was read as a readline on a filehandle named `~` and
      # emitted `(p-readline ~)`, an unbound CL symbol that killed the whole
      # file at load (task #415, t/op/glob.t:110 `ok <~>, '~ works'`), and so
      # did `<foo.txt>` and every other metacharacter-free pattern.  perl
      # agrees about the whitespace too: probed, `< $fh >` globs the string
      # "GLOB(0x…)" rather than reading a line, so the spellings are compared
      # untrimmed.
      # The spelling tested here is the one in the token by the time PExpr
      # runs, and Parser2's rename passes have already rewritten the symbol
      # INSIDE it: perl-tests/scalar.t's `<$fh>` arrives as
      # `<$main::fh__file__0>` once `$fh` is promoted to a file-level global.
      # A package-QUALIFIED scalar is still a simple scalar to perl — probed,
      # `<$main::fh>` reads a line — so the scalar test allows a qualifier.
      # `<<>>` is perl 5.22's DOUBLE DIAMOND — `<>` without magic open — and
      # PPI hands it over as one Readline token whose inner text is `<>`.  It
      # is a readline, not a pattern: the old blacklist rule crashed on it
      # (an unbound CL symbol `<>`, io/argv.t's first failure note) and a
      # whitelist without this line would silently glob the string "<>".
      # What may stand between the brackets is the two predicates above —
      # _readline_bareword_name_p / _readline_scalar_name_p — which
      # _fix_ppi_glob_after_block's REBUILD also asks, so the decision and the
      # rebuild cannot drift apart (they had; see the note there).
      my $is_glob = defined $inner && $inner ne '' && $inner ne '<>'
                 && !_readline_bareword_name_p($inner)
                 && !_readline_scalar_name_p($inner);

      if ($is_glob) {
        # File glob: <*.txt>, </path/*.log>, etc.
        say "parse(): Treating as file glob"         if 1 & DEBUG;
        # An IMPORTED `glob` overrides `<*.c>` as it does `glob(...)`
        # (perlop: "<*.c> ... is the internal function glob"; `use File::Glob
        # ':bsd_glob'` installs one, #3160): the same registry and the same
        # call shape as the readpipe override of `` `cmd` `` below.
        my $gpkg = $self->has_environment
                 ? ($self->environment->current_package // 'main') : 'main';
        my $gat  = $e1->can('location') ? ($e1->location || undef) : undef;
        my $govr = $self->has_environment
                 ? $self->environment->builtin_override_target($gpkg, 'glob',
                                                               $gat ? @$gat[0,1] : ())
                 : undef;
        my ($node, $node_id) = $self->make_node_insert(defined $govr ? 'funcall' : 'glob');
        $self->add_child_to_node($node_id,
          $self->make_node(PPI::Token::Word->new("${govr}::glob")))
          if defined $govr;

        # Store the pattern - handle interpolation if contains $var
        if ($inner =~ /[\$\@]/) {
          # Contains variable - needs interpolation at runtime
          # Create a fake double-quoted string token for the interpolation parser
          my $fake_str = PPI::Token::Quote::Double->new(qq{"$inner"});
          # $e1 as ORIGIN: the wrapper is synthetic and holds the glob's RAW
          # text, where a `"` carries no backslash — the delimiter question
          # (task #694) and the postderef_qq feature lookup both have to ask
          # the real document token.
          my $interp_id = $self->str_interpol->parse_interpolated_string($self, $fake_str, $e1);
          # The interpolation's string_concat node is the ONE pattern argument,
          # lowered by the string lowering as any "..." is (#1292, s543w): its
          # pieces were flattened into the glob node, and the glob joined them
          # with the BINARY p-. -- `<a${h}b>`, `< $s >` (three pieces) called it
          # with three arguments and the program died at load.
          $self->add_child_to_node($node_id, $interp_id);
        } else {
          # Static pattern - store as literal string
          my $str_token = PPI::Token::Quote::Double->new(qq{"$inner"});
          my $str_id = $self->make_node($str_token);
          $self->add_child_to_node($node_id, $str_id);
        }

        say "parse(): Made glob node $node_id"       if 1 & DEBUG;
        return $node_id;
      }

      # Create a readline node with the filehandle
      my ($node, $node_id) = $self->make_node_insert('readline');

      # `<<>>` (the double diamond) reads ARGV like `<>`; the only difference
      # is that it does not honour a magic-open filename, which PCL's ARGV
      # readline does not do either.  Same node as `<>`: no children.
      if (defined $inner && $inner ne '' && $inner ne '<>') {
        # Has a filehandle - could be bareword (STDIN) or variable ($fh)
        if ($inner =~ /^\$/) {
          # Variable filehandle like $fh
          my $sym_token = PPI::Token::Symbol->new($inner);
          my $fh_id = $self->make_node($sym_token);
          $self->add_child_to_node($node_id, $fh_id);
        } else {
          # Bareword filehandle like STDIN, FH
          my $word_token = PPI::Token::Word->new($inner);
          my $fh_id = $self->make_node($word_token);
          $self->add_child_to_node($node_id, $fh_id);
        }
      }
      # If empty (<>), no children - means read from ARGV/STDIN

      say "parse(): Made readline node $node_id"     if 1 & DEBUG;
      return $node_id;
    }

    # - - - Command execution: `command` or its qx// spellings?
    # PPI gives the backtick form its own token class and EVERY qx spelling a
    # PPI::Token::QuoteLike::Command, so accepting only the first left
    # `my $c = qx{echo hi}` with no primary at all — the statement was dropped
    # whole (task #369: 8 drops over the companion population, and $c silently
    # undef in any program that used the shape).  They are ONE term.
    #
    # The delimiter decides interpolation exactly as it does for q// vs qq//:
    # `qx'…'` does NOT interpolate, every other delimiter does.  PPI records it
    # in the token's section (`type` is the delimiter pair), which is where the
    # body comes from too — no re-lexing of the content string.
    if (ref($e1) eq 'PPI::Token::QuoteLike::Backtick'
     || ref($e1) eq 'PPI::Token::QuoteLike::Command') {
      say "parse(): Found backtick command"         if 1 & DEBUG;
      my ($cmd, $interpolating) = _command_body($e1);
      return $self->_make_command_node($cmd, $interpolating, $e1);
    }

    # - - - Bareword (like filehandle FH, constant, or other bareword)?
    if (ref($e1) eq 'PPI::Token::Word') {
      my $name = $e1->content;

      # Check if this is a known zero-arg function (e.g., constant)
      if ($self->_is_zero_arg_func($name)) {
          # Zero-arg function — a funcall node whose ONLY child is the name.
          # That is the shape the rest of this file reads back ("Zero-param
          # funcall has exactly 1 child (the function name)", the `*`
          # filehandle-prototype post-pass below), and it is built the way
          # every other internal node is: make_node_insert + add_child_to_node.
          # It used to call a nonexistent `$self->add_node({type=>…})` — an
          # OpcodeTree method, never a PExpr one — so this branch ALWAYS died
          # with "Can't locate object method", the caller caught it, and the
          # statement was silently dropped (task #343: `sub FILE1 () { 1 }` +
          # `sub dummy { tell FILE1 }` — t/comp/parser.t).
          my ($node, $call_id) = $self->make_node_insert('funcall');
          my $func_id = $self->make_node($e1);
          $self->add_child_to_node($call_id, $func_id);
          say "parse(): Made funcall node $call_id for zero-arg function $name"
              if 1 & DEBUG;
          return $call_id;
      }

      # Regular bareword (filehandle, etc.)
      my $id = $self->make_node($e1);
      say "parse(): Made node $id of bareword."      if 1 & DEBUG;
      return $id;
    }

    # - - - Compiled regex qr//
    if (ref($e1) eq 'PPI::Token::QuoteLike::Regexp') {
      say "parse(): Found qr// regex"                if 1 & DEBUG;
      my $id = $self->make_node($e1);
      say "parse(): Made qr node $id"                if 1 & DEBUG;
      return $id;
    }

    # - - - Heredoc <<'EOF' or <<"EOF" or <<EOF
    if (ref($e1) eq 'PPI::Token::HereDoc') {
      say "parse(): Found heredoc"                   if 1 & DEBUG;
      # A COMMAND heredoc (<<`TAG`) is `readpipe` with a heredoc body: the
      # text interpolates like <<"TAG" and is then RUN.  It used to fall
      # through to the plain interpolating arm below, so the value was the
      # command LINE, silently (task #702).  Same node as `` `…` ``/qx.
      if (Pl::PExpr::TokenUtils::heredoc_is_command($e1)) {
        return $self->_make_command_node(join('', $e1->heredoc()), 1, $e1);
      }
      # For interpolated heredocs (<<"..." or <<BARE but not any of the raw
      # single-quoted spellings), route through the string interpolation system
      # so $var/@arr are expanded.  heredoc_is_raw is THE shared predicate —
      # this test used to be `/^<<'/` here, which read `<< 'E'` and `<<~'E'` as
      # interpolating and silently ate their variables (#301).
      if (! Pl::PExpr::TokenUtils::heredoc_is_raw($e1)) {
        my $inner = join('', $e1->heredoc());
        # Route through interpolation when there's something to interpolate OR
        # any escape sequence to collapse (\$ \@ \\ \n ...): the raw-literal
        # fallback below keeps backslashes verbatim, which is only correct for
        # escape-free text (closure.t END_MARK_ONE: all-escaped \$SIG heredoc).
        (my $tmp = $inner) =~ s/\\\\/\x00\x00/g;
        if ($tmp =~ /(?<!\\)[\$\@]/ or $inner =~ /\\/) {
          my $fake_str = PPI::Token::Quote::Double->new(qq{"$inner"});
          # Pass the real HereDoc token as origin so lexical feature lookup
          # (postderef_qq) sees the document position.
          return $self->str_interpol->parse_interpolated_string($self, $fake_str, $e1);
        }
      }
      my $id = $self->make_node($e1);
      say "parse(): Made heredoc node $id"           if 1 & DEBUG;
      return $id;
    }

    # - - - What else can it be?? :-)
    # NO `warn` here (task #339, ruled fable-answers-s400.md §6.2): this die is
    # a routine DECLINE — the term walker declines bare words, prefix operators
    # and a few token classes BY DESIGN, and callers catch it and take another
    # route.  An unconditional warn made 25 companion files print an
    # error-shaped line while compiling fine, which is the opposite of the
    # rule-12 discipline.  The EVENT worth announcing is the one place a
    # decline actually costs the program a statement: Pl/Parser.pm's two
    # `PARSE ERROR` emitters (_announce_dropped_statement) say so there, with
    # the file, line and source text this site does not have.
    die "Handle single node of unknown type. Dump:\n" . _dd($e1);
  }


  # - - - Pre-pass: collapse ${name}/@{name}/%{name}/$#{name} (a Cast sigil
  # followed by a Block whose sole content is a bare identifier) into the plain
  # variable token $name/@name/%name/$#name.  In Perl a *bareword* in a deref
  # block is NOT a symbolic ref — `${name}` is exactly `$name` (the lexical, or
  # the package var if no lexical), and `${name}[0]` is `$name[0]`.  Only a
  # quoted string (`${"name"}`) or an expression (`${$ref}`) is a real deref.
  # Rewriting the two tokens into one Symbol/ArrayIndex routes the whole thing
  # through the ordinary variable path, so lexicals resolve correctly and any
  # trailing subscript is handled by the normal element-access machinery (rather
  # than emitting a package-only symbolic `(p-cast-$ "name")`).
  $self->_collapse_braced_bareword_derefs($e);


  # - - - Are there any ","? Make it a (progn ... ) case.
  # XXXXX Bad? Not compatible with what () code do!!
  if (grep { my $tmp = $self->is_token_operator($_) // '';
             $tmp eq ',' ? 1 : undef;
           } @$e) {
    my $parts   = $self->parse_list($e);
    my($fakenode, $node_id) = $self->make_node_insert('progn');

    for my $c_id (@$parts) {
      $self->add_child_to_node($node_id, $c_id);
    }

    return $node_id;
  }


  # - - - #153 FOLD (chunks 1-3): reduce embedded postfix-bearing terms to
  # nodes BEFORE the ()-replacement (the walker's `-> method ( args )` step
  # needs raw Lists) and before the arrow/subscript machinery below — which,
  # after this pass, reduces only WHOLE terms (its own recursive parse of a
  # folded term) plus the by-design word-led / block-led residue.  The
  # PCL_NO_FOLD A/B switch and the PCL_FOLD_PROBE instrument were deleted at
  # the chunk-3 flip (s398) once emission measured byte-identical with the
  # fold on and off over all four populations.
  $self->_fold_terms($e);

  # - - - Find any "()" sets and create a node:
  # (Subcalls has been done at top of sub.)
  # A Structure::Condition here is PPI's label for the `(…)` that opens a
  # statement MODIFIER's condition (`last if ($k) = f();`): in an expression it
  # is a parenthesised group like any List -- the equivalence the single-element
  # arm and the fold already draw (W8) -- and this replacement is what carries
  # the paren's LIST-ness to the operators: without it `($k) = f()` was the
  # SCALAR assignment `$k = f()` (#6152, s548d).
  for(my $i=0; $i < scalar(@$e); $i++) {
    my $e_l     = $e->[$i];
    next
        if !$self->is_list($e_l) && ref($e_l) ne 'PPI::Structure::Condition';
    say "parse: Replaces ()."           if 2 & DEBUG;
    $e_l        = $self->remove_expression_object_around($e_l);
    my @list    = $e_l->children();

    my $parts   = $self->parse_list(\@list);
    # The tree_val is if there are multiple values, so value is just
    # the last.
    my($pars_node, $node_id) = $self->make_node_insert('tree_val');

    for my $c_id (@$parts) {
      $self->add_child_to_node($node_id, $c_id);
    }
    $e->[$i]    = $pars_node;
  }


  # - - - Handle array/hash indexes and method calls:
  # There are 4 types of arrows:
  # Case 0:  []->[]      (same for hashes, It is a noop.)
  # Case 1:  X->foo()    (method call)
  # Case 1B: X->$foo()   (method call, named method.)
  # Case 2:  X->(...)    (^ to fun)
  # Case 3:  X->[], X->{}
  #
  # THE CAST RUN (#305).  PPI hands a prefixed term as a FLAT run of Cast
  # tokens before the Symbol/Block: `@$$arr[0]` is Cast(@) Cast($) Symbol.
  # Perl's rule for such a run, in front of a subscript:
  #
  #   * the OUTERMOST (leftmost) cast decides the ACCESS KIND — `@` slice,
  #     `%` kv-slice, `$` element;
  #   * every INNER cast is one more deref applied to the BASE;
  #   * and with a real `->` arrow, the arrow supplies the access kind, so
  #     ALL the casts are derefs on the base:
  #     `$$$rrr->{k}` == `${${$rrr}}->{k}`.
  #
  # Both cast-consuming sites below used to look at exactly ONE token
  # (`$e->[$i-2]`).  With two or more casts the extra ones were left in the
  # stream, matched no case, and the "Missing case" die dropped the WHOLE
  # statement (`$$$rr{k}`, `$$$rrr->{k}`) or crashed the load (`@$$arr[0]`).

  # Handle Case 0 of "->", just remove syntax sugar:
  for(my $i=0; $i < scalar(@$e); $i++) {
    my $term    = $e->[$i];
    next
        if !$self->is_arrow_op($term);

    # Case 0: A noop, just syntactic sugar?
    if ($i > 0
        && $self->is_arr_or_hash_braces($e->[$i-1])
        && !$e->[$i-1]{_pcl_list_slice}   # (LIST)[0]->{k}: see _mark_list_slice_runs
        && $self->is_arr_or_hash_braces($e->[$i+1])) {
      splice @$e, $i, 1;
      # $i--; Not needed, we know the skipped one is [] or {}.
    }
  }

  for(my $i=0; $i < scalar(@$e); $i++) {
    my $term    = $e->[$i];
    # Check if term is something we need to process in this loop:
    # - arrow operator (->)
    # - array/hash subscript ([] or {})
    # LIST SLICE `(LIST)[i]` / `qw(a b c)[i]` and the arrow-less `[j]` groups
    # after it: _mark_list_slice_runs marked them at parse() entry, while the
    # list they slice was still a raw List / Condition / qw token.
    my $is_list_slice = ref($term) eq 'PPI::Structure::Subscript'
        && $term->{_pcl_list_slice}
        && $i > 0;
    # KV slice: %hash{keys} - Symbol '%h' + Subscript '{keys}'
    my $is_kv_slice_block = ref($term) eq 'PPI::Structure::Subscript'
        && $term->start() eq '{'
        && $i > 0
        && !$self->is_internal_node_type($e->[$i-1])
        && $self->is_var($e->[$i-1])
        && $e->[$i-1]->content() =~ /^%/;
    # KV array slice: %arr[indices] - Symbol '%arr' + Subscript '[indices]'
    my $is_kv_arr_constructor = ref($term) eq 'PPI::Structure::Subscript'
        && $term->start() eq '['
        && $i > 0
        && !$self->is_internal_node_type($e->[$i-1])
        && $self->is_var($e->[$i-1])
        && $e->[$i-1]->content() =~ /^%/;
    # KV array slice via block-deref: %{$ref}[indices] - Cast('%') + Block('{ref}') + Subscript '[indices]'
    my $is_kv_arr_deref_constructor = ref($term) eq 'PPI::Structure::Subscript'
        && $term->start() eq '['
        && $i >= 2
        && ref($e->[$i-1]) eq 'PPI::Structure::Block'
        && $e->[$i-1]->start() eq '{'
        && ref($e->[$i-2]) eq 'PPI::Token::Cast'
        && $e->[$i-2]->content() eq '%';
    # KV hash slice via block-deref: %{$ref}{"keys"} - Cast('%') + Block('{ref}') + Subscript('{"keys"}')
    my $is_kv_hash_deref_block = ref($term) eq 'PPI::Structure::Subscript'
        && $term->start() eq '{'
        && $i >= 2
        && ref($e->[$i-1]) eq 'PPI::Structure::Block'
        && $e->[$i-1]->start() eq '{'
        && ref($e->[$i-2]) eq 'PPI::Token::Cast'
        && $e->[$i-2]->content() eq '%';
    # Typeglob slot access: *name{SLOT} — PPI gives Symbol '*name' + Subscript
    # '{SLOT}' (PCL's PPI branch, docs/ppi-upstream-bugs.md §49: a { after a glob
    # subscripts it).  The glob slot is not a hash element: it is caught before
    # the X{} handler below.
    my $is_typeglob_slot = ref($term) eq 'PPI::Structure::Subscript'
        && $term->start() eq '{'
        && $i > 0
        && !$self->is_internal_node_type($e->[$i-1])
        && $self->is_var($e->[$i-1])
        && $e->[$i-1]->content() =~ /^\*/;
    # Dynamic typeglob slot access: *{EXPR}{SLOT} — Cast('*') + Block('{EXPR}') +
    # Block('{SLOT}').  e.g. *{$glob}{CODE}, used by Moo's _install_coderef.
    # SLOT must be a known glob-slot bareword so we don't misread *{$x}{$y}.
    my $is_dyn_typeglob_slot = ref($term) eq 'PPI::Structure::Block'
        && $term->start() eq '{'
        && $i >= 2
        && ref($e->[$i-1]) eq 'PPI::Structure::Block'
        && $e->[$i-1]->start() eq '{'
        && ref($e->[$i-2]) eq 'PPI::Token::Cast'
        && $e->[$i-2]->content() eq '*'
        && $self->_block_is_glob_slot($term);
    next
        if !$self->is_arrow_op($term)
        && !$self->is_arr_or_hash_braces($term)
        && !$is_kv_slice_block
        && !$is_kv_arr_constructor
        && !$is_kv_arr_deref_constructor
        && !$is_kv_hash_deref_block
        && !$is_list_slice
        && !$is_typeglob_slot
        && !$is_dyn_typeglob_slot;

    die "WTF? :-) Expr starts with ->/brace??\n" . _dd($e) . "\n"
        if $i == 0;

    my $pre     = $e->[$i-1];
    my $nxt     = $e->[$i+1];
    my $nxt_2   = $e->[$i+2];   # (So 'undef' if after the last.(
    my $nxt_is_brace;
    $nxt_is_brace++
        if $nxt && $self->is_arr_or_hash_braces($nxt);

    my $is_reference;
    if ($self->is_arrow_op($term)) {
      if ($nxt_is_brace) {
        # Handle Case 3 (X->[]) like X[], with a special flag:
        # Just remove the '->' part and fall through, handled with X[].
        splice @$e, $i, 1;
        $term   = $nxt;
        $nxt    = $e->[$i+1];
        $is_reference++;
      } elsif ($self->is_internal_node_type($nxt)
               && $nxt->{type} eq 'tree_val') {
        # Case 2: X->(..) Apply a fun call.
        # Need to make $pre a funref call to the parameters in the
        # parentheses.

        # That can look like: '$q[3][4]->(5, 6)', we need to handle []s/{}s
        # first. Tree should be like:
        #            ref_funcall
        #         a_acc     5     6
        #     a_acc   4
        #    $q   3

        # (This '($q...)->(5)' should work the same.)
        #
        # Leading scalar derefs bind WITH the ref target: $$r->() means
        # (${$r})->() — deref $r to the coderef, THEN call.  PPI hands us a flat
        # run of Cast('$') before the Symbol/Block, and without consuming it
        # here the casts would wrap the whole funcall instead — ${ $r->() }.
        # ALL of them belong to the target (#305): `$$$crr->(1)` is
        # `${${$crr}}->(1)`, so parse the whole run together with $pre.
        # (#1620: this reading is now the shared _arrow_invocant — every arrow
        # arm asks it, so they cannot drift again.)
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i, 1);
        my $pst_id = $nxt->{id};
        my $kids   = $self->get_node_children($pst_id);

        my($node, $id) = $self->make_node_insert('ref_funcall');
        $self->add_child_to_node($id, $pre_id);   # Fun ref
        for my $kid_id (@$kids) {
          $self->add_child_to_node($id, $kid_id); # Parameters
        }

        # Replace [casts…, ref term, '->', param list] with the new node.
        # With no casts $cast_s == $i-1, so this is the plain two-token splice.
        $e->[$cast_s] = $node;
        splice @$e, $cast_s+1, ($i + 1) - $cast_s;
        my $np = $cast_s;        # the new node's position in @$e
        $i = $cast_s;
        # Implicit arrow after a call: $cr->(){k} / $cr->()[i] mean
        # $cr->()->{k} / $cr->()->[i].  PPI cannot tell a {k} after the ')'
        # is a subscript and tags it a Block; left alone it matches no case
        # and the parse falls through to the "Missing case" die.  Re-tag each
        # DIRECTLY following one as a Subscript so the X{} machinery below
        # chains it exactly like the Subscripts in $x->[0]{k}.  (A [i] there
        # is a Subscript already: PCL's PPI subscripts after any ')', §48.)
        for (my $j = $np + 1; $j < scalar(@$e); $j++) {
          my $t = $e->[$j];
          if (ref($t) eq 'PPI::Structure::Block'
              && $t->start && $t->start->content eq '{') {
            bless $t, 'PPI::Structure::Subscript';
          } elsif (ref($t) eq 'PPI::Structure::Subscript') {
            next;
          } else {
            last;
          }
        }
        next;
      } elsif ($self->is_internal_node_type($nxt)
               && $nxt->{type} eq 'funcall') {
        # Should really have a check for if it is the first.

        # Case 1: X->foo(...) (method call)
        # The 'f00->(...)' part has been compiled by handle_subcalls()
        # at the top of parse().

        # Need to change that to 'methodcall' and the first parameter
        # of that ref_funcall to whatever is to the left of this.

        # So: '$barf[2]->foobar(1,2)' becomes:
        #             methodcall
        #    a_acc    foobar     1  2
        #  $barf  2

        $nxt->{type}= 'methodcall';

        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i);   # #1620
        my $pst_id  = $nxt->{id};
        $self->prepend_child_to_node($pst_id, $pre_id);
        # Remove the invocant (cast run included) and the arrow; the methodcall
        # node is $nxt, which lands at $cast_s.
        splice @$e, $cast_s, $i - $cast_s + 1;
        $i = $cast_s;  # recheck from the node for a following subscript
        next;
      } elsif (defined(my $name_end = $self->_dynamic_method_end($e, $i + 1))) {
        # Case 1B: X->$name(...), X->$$name(...), X->${ EXPR }(...) -- a method
        # whose name (or code reference) is the value of a scalar, with an
        # optional argument list (already a tree_val node).  e.g. Moo::Object's
        # $self->${\(...)}(@_), Sub::Exporter's $class->$$generator(...).
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i);   # #1620
        my $meth_id = $self->parse([ @$e[$i + 1 .. $name_end] ]);
        my ($node, $id) = $self->make_node_insert('methodcall');
        $self->add_child_to_node($id, $pre_id);   # Object
        $self->add_child_to_node($id, $meth_id);  # Method (computed)
        my $last   = $name_end;
        my $params = $e->[$last + 1];
        if ($params && $self->is_internal_node_type($params)
            && $params->{type} eq 'tree_val') {
          $self->add_child_to_node($id, $_)
            for @{ $self->get_node_children($params->{id}) };
          $last++;  # also consume the params node
        }
        _reduce_pre($e, \$i, $node, $last - $i + 1, $cast_s);
        next;
      } elsif ($self->is_word($nxt)) {
        # Case 1C: X->method (no parentheses)
        # Method call without arguments, e.g., $obj->DEBUG or $self->nodes
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i);   # #1620
        my $meth_id = $self->make_node($nxt);  # Method name as node

        my($node, $id) = $self->make_node_insert('methodcall');
        $self->add_child_to_node($id, $pre_id);  # Object
        $self->add_child_to_node($id, $meth_id); # Method name

        _reduce_pre($e, \$i, $node, 2, $cast_s);  # Remove -> and method name

        next;
      } elsif (ref($nxt) eq 'PPI::Token::Cast'
               && $nxt->content() =~ /^([\$@%&*])\*$/) {
        # Postfix deref: X->$* (scalar), X->@* (array), X->%* (hash),
        # X->&* (code, called with the current @_), X->** (glob) — Perl 5.20+.
        # Equivalent to $$X, @$X, %$X, &$X, *$X respectively, and lowered onto
        # exactly those prefix casts (#612: `&*` and `**` used to fall through
        # to the "unhandled postfix '->' term" die, i.e. a whole statement DROP).
        my $sigil = $1;
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i, 1);   # #1620, #7520
        my $node  = $self->_prefix_op_node(PPI::Token::Cast->new($sigil),   # Cast sigil ($, @, or %)
                                           $pre_id);                        # Ref being dereferenced
        _reduce_pre($e, \$i, $node, 2, $cast_s);  # Remove -> and Cast($*/\@*/\%*)
        next;
      } elsif (ref($nxt) eq 'PPI::Token::Cast'
               && $nxt->content() eq '$#*') {
        # Postfix deref: X->$#* — last index of an arrayref (Perl 5.20+).
        # Equivalent to $#{X}; build the same $# prefix_op the braced form uses
        # ($# op token + ref operand) so codegen emits (p-array-last-index X).
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i, 1);   # #1620, #7520
        my $node = $self->_prefix_op_node(PPI::Token::Cast->new('$#'),   # $# operator
                                          $pre_id);                # Arrayref being dereferenced
        _reduce_pre($e, \$i, $node, 2, $cast_s);  # Remove -> and Cast($#*)
        next;
      } elsif (ref($nxt) eq 'PPI::Token::Cast'
               && $nxt->content() =~ /^([@%])$/
               && defined($nxt_2)
               && (ref($nxt_2) eq 'PPI::Structure::Subscript'
                   || ref($nxt_2) eq 'PPI::Structure::Block')) {
        # Postfix deref slice: X->@[i,j] / X->@{k,l} / X->%[i,j] / X->%{k,l}
        # (Perl 5.20+).  Equivalent to @{X}[i,j], @{X}{k,l}, %{X}[i,j], %{X}{k,l}
        # — build the same slice node the prefix forms use.
        my $sigil  = $1;
        my $is_arr = ($nxt_2->start() eq '[');
        my $type   = $sigil eq '@'
                     ? ($is_arr ? 'slice_a_acc'    : 'slice_h_acc')
                     : ($is_arr ? 'kv_slice_a_acc' : 'kv_slice_h_acc');
        my ($pre_id, $cast_s) = $self->_arrow_invocant($e, $i, 1);   # #1620, #7520
        my ($node, $id) = $self->make_node_insert($type);
        $self->add_child_to_node($id, $pre_id);
        my @ix    = $nxt_2->children();
        my $ix_id = $self->_parse_subscript_ix(\@ix, $is_arr);
        # Flatten comma-separated indices/keys into separate children
        $self->add_child_flattening($id, $ix_id, 'progn');
        # Remove ->, Cast(@/%), and the subscript
        _reduce_pre($e, \$i, $node, 3, $cast_s);
        next;
      } else {
        my $fn = eval { $self->parser->filename } // '(unknown)';
        die "PExpr: unhandled postfix '->' term in $fn: "
          . "term=" . _dd($term) . " next=" . _dd($nxt)
          . " next2=" . _dd($nxt_2) . "\n";
      }
    }

    if ($self->is_arr_or_hash_braces($term)
        && !$is_kv_slice_block && !$is_kv_arr_constructor
        && !$is_kv_arr_deref_constructor && !$is_kv_hash_deref_block
        && !$is_typeglob_slot && !$is_list_slice) {
      # X[] or X{}
      # #211: with a REAL arrow ($is_reference), a leading scalar-deref cast
      # binds WITH the ref target — `$$rr->{k}` == `(${$rr})->{k}`, deref
      # $rr FIRST, then the arrow derefs THAT value (same rule Case 2 gives
      # `$$r->()`).  Parse [Cast, $pre] together as the base; the cast-removal
      # after the node build then consumes a cast that is genuinely part of
      # the base, instead of silently swallowing a deref level (the arrow
      # splice had turned `$$rr->{k}` into `$$rr{k}`, one level short).
      # Without the arrow the cast IS the one deref the *_ref_acc node
      # encodes ($$scalar{key}), so nothing changes there.
      # The cast run before the base (#305).  $n_casts == 0 or 1 reproduces
      # the pre-#305 behaviour exactly; 2+ is what used to be dropped.
      my $cast_s   = $self->_cast_run_start($e, $i-1);
      my $n_casts  = $i - 1 - $cast_s;
      my $base_ok  = (!$self->is_internal_node_type($pre)
                      && $self->is_var($pre) && $pre->content() =~ /^\$/)
                  || (ref($pre) eq 'PPI::Structure::Block'
                      && $pre->start() eq '{');

      # How many of the casts fold INTO the base parse as deref levels:
      #   arrow    — all of them (the arrow supplies the access kind);
      #   no arrow — all but the OUTERMOST, which is the access kind and is
      #              the one deref the *_ref_acc / slice node itself encodes.
      my $base_casts = 0;
      if ($base_ok && $n_casts) {
        if ($is_reference) {
          $base_casts = $n_casts
            if $self->_all_arrow_deref_casts($e, $cast_s, $i-2);
        } elsif ($n_casts >= 2) {
          $base_casts = $n_casts - 1
            if $self->_all_scalar_casts($e, $cast_s+1, $i-2);
        }
      }
      my $pre_id = $base_casts
                 ? $self->parse([@$e[$i-1-$base_casts .. $i-2], $pre])
                 : $self->parse([$pre]);
      my $pre_n = $self->get_a_node($pre_id);

      # The cast that DECIDES the access kind is the outermost one.  When the
      # run is 0 or 1 long this is the same token the pre-#305 code read at
      # $i-2.
      my $outer_cast = $n_casts ? $e->[$cast_s] : undef;

      my $type  = ($self->is_arr_braces($term) ? "a_acc" : "h_acc");
      # If it was X->[] or X->{}:
      if ($is_reference) {
        $type   = ($self->is_arr_braces($term) ? "a_ref_acc" : "h_ref_acc");
      } elsif (ref($pre) eq 'PPI::Structure::Block'
               && $pre->start() eq '{'
               && $outer_cast
               && ($outer_cast->content() eq '@'
                   || $outer_cast->content() eq '$')) {
        # Braced deref with a TRAILING subscript: @{EXPR}[..] / @{EXPR}{..} are
        # slices of the deref'd EXPR; ${EXPR}[..] / ${EXPR}{..} are element
        # accesses.  The subscript's position disambiguates at parse time: a
        # subscript AFTER the block makes a slice/element node here, while
        # @{$a[0]} / @{$h{k}} (subscript INSIDE the block, no trailing one)
        # never enter this branch and stay plain casts.  EXPR is an arbitrary
        # expression — an array/hash ref or a symbolic-ref name string;
        # p-aref/p-gethash resolve ref-vs-string at runtime.  The %-sigil kv
        # forms have their own raw-token patterns above ($is_kv_*_deref_*).
        # See docs/symbolic-ref-slice-parse-fix.md.
        $type = $outer_cast->content() eq q{@}
              ? ($self->is_arr_braces($term) ? "slice_a_acc" : "slice_h_acc")
              : ($self->is_arr_braces($term) ? "a_ref_acc"   : "h_ref_acc");
      } elsif ($base_casts
               || ($self->is_var($pre_n) && $pre_n->content() =~ /^\$/)) {
        # Check for $$scalar[n] / $$scalar{key} (Cast '$') or
        # @{$hashref}{keys} / @$scalar{keys} (Cast '@') patterns.
        #
        # $base_casts alone also qualifies: once inner casts are folded into
        # the base (`@$$arr[0,1]`), $pre_n is a cast node, not the Symbol the
        # is_var test wants — but the OUTERMOST cast still decides the access
        # kind by exactly this mapping.  Without this the type silently fell
        # back to a plain a_acc and the slice returned one element (#305).
        my $cast_before = $outer_cast;
        if ($cast_before
            && ref($cast_before) eq 'PPI::Token::Cast'
            && $cast_before->content() eq '$') {
          # $$scalar[n] or $$scalar{key} — dereference ref
          $type = ($self->is_arr_braces($term) ? "a_ref_acc" : "h_ref_acc");
        } elsif ($cast_before
                 && ref($cast_before) eq 'PPI::Token::Cast'
                 && $cast_before->content() eq '@') {
          # @$ref[indices] — ARRAY ref slice (square brackets);
          # @$ref{keys} / @{$hashref}{keys} — HASH ref slice (curly braces).
          # The bracket type decides, NOT the ref type.  (Was always slice_h_acc,
          # so @$ar[0,2] wrongly hit p-hslice → p-gethash on a vector → crash.)
          $type = $self->is_arr_braces($term) ? "slice_a_acc" : "slice_h_acc";
        } elsif ($cast_before
                 && ref($cast_before) eq 'PPI::Token::Cast'
                 && $cast_before->content() eq '%'
                 && $self->is_arr_braces($term)) {
          # %$ref[indices] — KV array slice of array ref
          $type = "kv_slice_a_acc";
        } elsif ($cast_before
                 && ref($cast_before) eq 'PPI::Token::Cast'
                 && $cast_before->content() eq '%'
                 && !$self->is_arr_braces($term)) {
          # %$ref{keys} — KV hash ref slice
          $type = "kv_slice_h_acc";
        }
      } elsif ($self->is_var($pre_n)
               && $pre_n->content() =~ /^@/) {
        $type   = "slice_$type";
      }
      my($node, $id) = $self->make_node_insert($type);

      my @ix    = $term->children();
      my $ix_id = $self->_parse_subscript_ix(\@ix, $self->is_arr_braces($term));

      # Add $pre as child 1
      $self->add_child_to_node($id, $pre_id);

      # Add index to arr or hash:
      if ($type =~ /^slice_/ || $type eq 'kv_slice_h_acc') {
        # Skip the 'progn' for slices:
        $self->add_child_flattening($id, $ix_id, 'progn');
      } else {
        $self->add_child_to_node($id, $ix_id);
      }

      # Replace $pre with the new node, remove the subscript term.
      $e->[$i-1] = $node;
      splice @$e, $i, 1;         # Remove $term (subscript)

      # Remove the casts this node ACCOUNTED for, so none is applied again as
      # a prefix p-cast-$ on the result.  That is the ones folded into the
      # base plus, when the outermost cast chose the access kind, that one
      # too.  A cast the node did NOT account for (a run whose inner casts
      # were not all '$', so $base_casts stayed 0) is deliberately left in
      # the stream to fail loudly rather than silently lose a deref level.
      # $base_casts > 0 means a widened path ran, and both of those account
      # for the WHOLE run: the arrow path folds every cast into the base, the
      # no-arrow path folds all but the outermost and spends that one on the
      # access kind.  Otherwise it is the pre-#305 single-cast test.
      my $consumed = $base_casts ? $n_casts
        : ($outer_cast
           && ((($type eq 'slice_a_acc' || $type eq 'slice_h_acc'
                 || $type eq 'kv_slice_a_acc' || $type eq 'kv_slice_h_acc')
                && ($outer_cast->content() eq '@'
                    || $outer_cast->content() eq '%'))
               || (($type eq 'a_ref_acc' || $type eq 'h_ref_acc')
                   && $outer_cast->content() eq '$'))) ? 1 : 0;
      splice @$e, $i-1-$consumed, $consumed if $consumed;
      $i = $i - 1 - $consumed;
      next;
    }

    # Handle KV slice: %hash{keys} - PPI gives Symbol '%h' + Block '{keys}'
    # (unlike @h{keys} which gives Subscript)
    if ($is_kv_slice_block) {
      my $node = $self->_kv_slice_node('kv_slice_h_acc', $self->parse([$pre]), $term);
      _reduce_pre($e, \$i, $node, 1);
      next;
    }

    # Handle KV array slice: %arr[indices] - PPI gives Symbol '%arr' + Constructor '[...]'
    if ($is_kv_arr_constructor) {
      my $node = $self->_kv_slice_node('kv_slice_a_acc', $self->parse([$pre]), $term);
      _reduce_pre($e, \$i, $node, 1);
      next;
    }

    # Handle KV array slice via block-deref: %{$ref}[indices]
    if ($is_kv_arr_deref_constructor) {
      my @block_kids = $e->[$i-1]->children();
      my $node = $self->_kv_slice_node('kv_slice_a_acc', $self->parse(\@block_kids), $term);
      $e->[$i-2] = $node;   # Replace Cast '%' position with node
      splice @$e, $i-1, 2;  # Remove Block and Constructor
      $i -= 2;
      next;
    }

    # Handle KV hash slice via block-deref: %{$ref}{"keys"} - Cast('%') + Block('{ref}') + Block('{"keys"}')
    # e.g., %{$h}{"c","d"} -> (p-kv-hslice $h "c" "d")
    if ($is_kv_hash_deref_block) {
      my @block_kids = $e->[$i-1]->children();
      my $node = $self->_kv_slice_node('kv_slice_h_acc', $self->parse(\@block_kids), $term);
      $e->[$i-2] = $node;   # Replace Cast '%' position with node
      splice @$e, $i-1, 2;  # Remove Block and Block
      $i -= 2;
      next;
    }

    # Dynamic typeglob slot *{EXPR}{SLOT} — Cast('*') + Block + Block(SLOT).
    # UNREACHABLE: _precollapse_dyn_glob_slots reduces exactly this triple (and
    # its `*$var{SLOT}` sibling) at parse() entry, before this loop, and nothing
    # in the loop manufactures a fresh Block; measured ZERO firings over the
    # perl-tests corpus, perl's t/, the 14-dist board, lib/ and every `*{` file
    # of 108 CPAN dists (#153 FOLD chunk 3, s398).  A firing here would mean the
    # pre-pass and this predicate disagree — say so (rule 12); never reduce the
    # same shape a second way.
    if ($is_dyn_typeglob_slot) {
      die "PCL: internal: dynamic glob-slot *{EXPR}{SLOT} reached the arrow "
        . "loop unreduced (pre-pass missed it): "
        . _dd([ @$e[$i-2 .. $i] ]) . "\n";
    }

    # Handle typeglob slot access: *name{SLOT} — Symbol '*name' + Subscript '{SLOT}'
    # e.g., *_{ARRAY} -> (p-glob-slot (p-make-typeglob "main" "_") "ARRAY")
    if ($is_typeglob_slot) {
      my $glob_id = $self->parse([$pre]);
      my($node, $id) = $self->make_node_insert('glob_slot');
      $self->add_child_to_node($id, $glob_id);
      # Slot: literal bareword (*name{CODE}), scalar var, string, or expression.
      $self->_attach_glob_slot($id, $node, $term);
      _reduce_pre($e, \$i, $node, 1);
      next;
    }

    # The LIST SLICE (see $is_list_slice): an a_ref_acc marked
    # list_ctx_subscript, which ExprToCL's gen_array_ref_access_form reads to
    # evaluate the base in LIST context and index the list, never to
    # dereference a scalar.  `qw(a b c)[2]` is the same slice as `(…)[2]`:
    # #527 taught _is_paren_scalar_base that a multi-element paren group IS a
    # scalar base, so an unmarked qw slice dereferenced the LAST WORD.
    if ($is_list_slice) {
      my $pre_id = $self->is_internal_node_type($pre) ? $pre->{id}
                                                      : $self->parse([$pre]);
      my($node, $id) = $self->make_node_insert('a_ref_acc');
      $self->node_tree->set_metadata($id, 'list_ctx_subscript', 1);
      my @ix    = $term->children();
      my $ix_id = $self->parse(\@ix);
      $self->add_child_to_node($id, $pre_id);
      $self->add_child_to_node($id, $ix_id);
      _reduce_pre($e, \$i, $node, 1);
      next;
    }
  }


  # - - - handle ops:

  # Loop, replacing highest precedence 'op' with small tree:
  # #6742 step one (s552f): the scan below re-reads EVERY term of the run at
  # every reduction (N reductions x 2N+1 terms -- Regexp::Common::zip's 735
  # concatenations spent 4 s here).  A term's op_info and operator name are
  # read ONCE per term for this loop and remembered: both answer from the
  # term alone (its class and text, the precedence table, and for the word
  # `isa` the feature state at the term's own site), which no reduction
  # changes -- a reduction puts a NEW item in the run, which gets its own
  # entry.  The entry holds the term, so a freed item's address cannot be
  # reused by another term while the loop runs.  The same values in the same
  # order: the same operator is selected at every round.
  my %opmemo;
  my $opmemo = sub {
    my ($t) = @_;
    return (scalar($self->op_info($t)), scalar($self->is_token_operator($t))) if !ref $t;
    my $m = $opmemo{ Scalar::Util::refaddr($t) }
         //= [ $t, scalar($self->op_info($t)), scalar($self->is_token_operator($t)) ];
    return ($m->[1], $m->[2]);
  };
  while(1) {
    my $hi_ix;
    my $hi_prio = -1;
    my($op, $op_name, $op_info);

    for (my $i=0; $i < scalar(@$e); $i++) {
      my $term  = $e->[$i];
      my ($info, $term_op) = $opmemo->($term);
      next
          if !defined $info;

      # Skip marker-only operators (like ':' which is handled by ternary)
      next
          if $info->{no} == 0;

      # Check for unary minus/plus: if '-' or '+' has no operand before it
      # (or previous item is an operator), treat as unary with high precedence
      my $op_str = $term_op // '';
      if ($op_str eq '-' || $op_str eq '+') {
        my $is_unary = 0;
        if ($i == 0) {
          $is_unary = 1;  # Nothing before it
        } elsif (($opmemo->($e->[$i-1]))[1]) {
          $is_unary = 1;  # Previous is an operator
        }
        if ($is_unary) {
          $info = { assoc => 'r', no => 1, prec => 90 };  # Unary precedence
        }
      } elsif ($op_str eq 'not' && $self->_is_not_call($e, $i)) {
        $info = { assoc => 'r', no => 1, prec => 95 };  # a call: a term
      }

      if ($info->{prec} >= $hi_prio) {
        # Need to look at left and right associative, for the previous op.
        if ($hi_ix && $info->{prec} == $op_info->{prec}) {
          # Right associative 'x = y = z' should do y=z first.
          # So select the rightmost for replacement first. That is,
          # don't replace.

          next
              if $info->{assoc} eq 'l';

        }

        $hi_ix  = $i;
        $hi_prio= $info->{prec};
        $op     = $term;
        $op_info= $info;
        $op_name= $term_op;
      }
    }
    last
        if ! defined $hi_ix;

    # Low-precedence prefix 'not' deadlock: 'not' (prec 3) is the loosest prefix
    # operator, so when it is the right operand of a higher-precedence binary op
    # (e.g. '$x = not 5', 'my @a = not $y') it is never selected on its own and
    # the binary op would grab the bare 'not' token.  Reduce the 'not' first.
    # This is safe because, 'not' being looser than everything except and/or/xor,
    # its own right operand is already a single reduced term by now — so it grabs
    # exactly one term, matching Perl ('$x = not 5' => '$x = (not 5)', while
    # 'not $a == $b' still parses as 'not ($a == $b)' since '==' reduced earlier).
    # A ternary's ELSE arm starts a term the same way (#6999: `C ? A : not B`
    # -- the `:` is a marker, so the slot after it belongs to the `?`).
    my $not_ix = $hi_ix + 1;
    if ($op_info->{no} == 3
        && ($self->is_token_operator($e->[$not_ix]) // '') ne 'not') {
      my $colon = $self->find_matching_colon($e, $hi_ix + 1);
      $not_ix = $colon + 1 if defined $colon;
    }
    if ($not_ix < scalar(@$e)) {
      my $rn      = $e->[$not_ix];
      my $rn_str  = $self->is_token_operator($rn) // '';
      my $rn_info = $self->op_info($rn);
      if ($rn_str eq 'not' && defined $rn_info && $rn_info->{prec} < $hi_prio) {
        # The premise above holds only for operators TIGHTER than the binary
        # op: `0 || not $k = 5` is `0 || not($k = 5)` in perl, and `=` (like
        # `?:`, `..`) is looser than `||`, so `$k = 5` is NOT reduced yet and
        # `not` grabbed `$k` alone -- the statement became `(0 || not $k) = 5`
        # (#1511, Algorithm::Diff's `... || not $meth = $getName{...}`).
        # `not`'s operand is everything up to the next operator at least as
        # loose as `not` itself (and/or/xor); collapse that run into ONE term
        # first, so `not` reduces over it.
        my $s   = $not_ix + 1;
        my $end = $self->_not_operand_end($e, $s);
        if ($end > $s) {
          my $id_operand = $self->parse([ @$e[$s .. $end] ]);
          splice @$e, $s, $end - $s + 1, $self->make_subtree_item($id_operand);
        }
        $hi_ix    = $not_ix;
        $op       = $rn;
        $op_info  = $rn_info;
        $op_name  = $rn_str;
        $hi_prio  = $rn_info->{prec};
      }
    }

    # `**` AND A UNARY OPERATOR (s543i; docs/ppi-upstream-bugs.md §15 §34):
    # `**` binds TIGHTER than a unary operator on its LEFT and its RIGHT
    # operand may itself start with one -- perly.y's `term POWOP term` with
    # UMINUS looser than POWOP: `-3**2` is `-(3**2)`, `2**-$x**2` is
    # `2**(-($x**2))`, `2**!$x` is `2**(!$x)`.  ONE reading, here, where every
    # operand of `**` is bound.
    if (($op_name // '') eq '**') {
      # LEFT: perl has no negative literal, but PPI hands `-3**2` over as
      # Number<-3> ** 2 (a signed Number token is PPI's design, not a mis-lex):
      # give the token back as perl's two -- the unary minus (90) then takes
      # the power (91) -- and select again.
      my $l = $hi_ix > 0 ? $e->[$hi_ix - 1] : undef;
      if ($l && _is_number_token($l) && $l->content =~ /\A-(.+)\z/s) {
        my $minus = bless { content => '-' }, 'PPI::Token::Operator';
        my $num   = bless { content => $1 }, ref($l);
        splice @$e, $hi_ix - 1, 1, $minus, $num;
        next;
      }
      # RIGHT: a unary operator (or a run of them: `2**-!$x`) after `**`
      # reduces first, its rightmost member innermost.  The `**` chain to its
      # right is already one term: `**` is right-associative, so the
      # rightmost `**` of a run is always the one selected.
      my $j = $hi_ix + 1;
      if ($self->_is_unary_at($e, $j)) {
        $j++ while $self->_is_unary_at($e, $j + 1);
        $hi_ix   = $j;
        $op      = $e->[$j];
        $op_name = $self->is_token_operator($op);
        $op_info = $op_name =~ /\A[-+]\z/ ? +{ assoc => 'r', no => 1, prec => 90 }
                                          : $self->op_info($op);
        $hi_prio = $op_info->{prec};
      }
    }

    # Adjacent prefix operators must reduce INNER-first, regardless of their
    # precedence numbers: `!-e $x` is `!(-e $x)` and `! -d $x` is `!(-d $x)`.
    # The loop picks the highest-precedence op, which for `! -e` is `!` (90) —
    # but `!`'s operand is the not-yet-reduced `-e $x`, so reducing `!` first
    # strands `$x` and the parse falls through.  When the selected op is a
    # prefix operator whose right neighbour is ALSO a prefix operator, walk to
    # the RIGHTMOST operator in that consecutive run and reduce it first.
    if ($self->_is_prefix_op_token($op)) {
      my $j = $hi_ix;
      while ($j + 1 < scalar(@$e)
             && $self->_is_prefix_op_token($e->[$j + 1])) {
        $j++;
      }
      if ($j != $hi_ix) {
        $hi_ix   = $j;
        $op      = $e->[$j];
        $op_info = $self->op_info($op);
        $op_name = $self->is_token_operator($op);
        $hi_prio = $op_info->{prec};
      }
    }

    say "++++++ Found an op to replace. Got ", $op->content(),
        ", precedence: $hi_prio"                     if 2 & DEBUG;

    # Create the tree:
    my $no_pars = $op_info->{no};

    # Handle chained comparison (e.g. 1 < $x < 10, or a == b != c == d):
    # With assoc='r', hi_ix is the rightmost chained op.  Scan left to find
    # the leftmost chained op in this run, then build a single flat chain node
    # covering all N terms and N-1 operators.
    if ($self->op_is_chained($op_info)) {
      # Only operators of the SAME precedence chain together.  Perl parses
      # `2 != 3 > 4` as `2 != (3 > 4)` (relational `>` is tighter than `!=`),
      # NOT as a chain `(2 != 3) && (3 > 4)`.  Restrict the left-scan to ops
      # whose precedence equals this op's precedence.
      my $left = $hi_ix;
      while ($left >= 2) {
        my $prev_op   = $e->[$left - 2];
        my $prev_info = $self->op_info($prev_op);
        last unless defined $prev_info && $self->op_is_chained($prev_info);
        last unless $prev_info->{prec} == $op_info->{prec};
        $left -= 2;
      }

      if ($left < $hi_ix) {
        # Chain of 2+ operators spanning positions $left-1 .. $hi_ix+1.
        # Positions alternate: term at even offset, op at odd offset from $left-1.
        my @chain_kids;
        for my $pos (($left - 1) .. ($hi_ix + 1)) {
          my $offset = $pos - ($left - 1);
          if ($offset % 2 == 0) {
            push @chain_kids, $self->parse([$e->[$pos]]);   # term
          } else {
            push @chain_kids, $self->make_node($e->[$pos]); # op
          }
        }

        my($top_node, $top_id) = $self->make_node_insert('postfix_op');
        $self->add_child_to_node($top_id, $_) for @chain_kids;

        $e->[$left - 1] = $top_node;
        splice @$e, $left, ($hi_ix + 1) - $left + 1;
        next;
      }
      # else: single isolated chained op — fall through to binary node
    }

# say _dd $e; say "---"; say _dd $op_info; say _dd $self->node_tree; exit 0;


    if ($no_pars == 2) {
      my $prev  = $e->[$hi_ix-1];
      my $post  = $e->[$hi_ix+1];
      my $id_bef= $self->parse([$prev]);

      # Ugly. Set flag for parsing this, so it doesn't add '$_ =~' to regexp:
      my $match_op = ($op_name eq '=~' || $op_name eq '!~');
      if ($match_op && ref($post) =~ /PPI::Token::Regexp/) {
        $post->{_has_match_context}++;
      }

      # Special case for 'isa': RHS bareword class name must stay as a bareword,
      # not be treated as a function call by handle_subcalls inside parse().
      # Convert it to a string token so parse() doesn't call it.
      if ($op_name eq 'isa' && ref($post) eq 'PPI::Token::Word') {
        my $class_name = $post->content();
        $post = PPI::Token::Quote::Single->new("'$class_name'");
      }

      my $id_aft= $self->parse([$post]);

      say "=========   OP replace 2 params for ", $op->content(),
          ", ix $hi_ix.\nParam before:", _dd($prev),
          "\nParam after:", _dd($post), "\n======"
                                                     if 2 & DEBUG;
      my $n_id  = $self->make_node($op);

      $e->[$hi_ix] = $self->make_subtree_item($n_id);
      $self->add_child_to_node($n_id, $id_bef);
      $self->add_child_to_node($n_id, $id_aft);
      splice @$e, $hi_ix+1, 1;
      splice @$e, $hi_ix-1, 1;

      next;
    } elsif ($no_pars == 3) {
      # Ternary operator (? :)
      # hi_ix points to '?', need to find matching ':'
      my $ternary_prec = $op_info->{prec};  # 15
      my $colon_pos = $self->find_matching_colon($e, $hi_ix + 1);

      if (!defined $colon_pos) {
        die "Ternary operator: Found '?' but no matching ':'\n" . _dd($e);
      }

      # Find cond start: scan backwards from ? to find lower-prec op or ':'
      my $cond_start = 0;
      for (my $i = $hi_ix - 1; $i >= 0; $i--) {
        my $info = $self->op_info($e->[$i]);
        if ($info && $info->{prec} <= $ternary_prec) {
          # Stop at lower-precedence operators OR at ':' (which marks
          # outer ternary boundary)
          $cond_start = $i + 1;
          last;
        }
      }

      # Find false end: scan forward from : to find lower-prec operator, OR a
      # ':' marking the boundary of an ENCLOSING ternary.  The latter matters
      # for a nested ternary in the true branch: `A ? B ? C : D : E` reduces the
      # inner `?` first (right-assoc picks the rightmost `?` as hi_ix), and its
      # false branch (`D`) must stop at the outer `:` — which has the same prec
      # 15, so a strict `prec < ternary_prec` test would wrongly swallow `D : E`.
      my $false_end = $#{$e};
      for (my $i = $colon_pos + 1; $i <= $#{$e}; $i++) {
        my $tok_op = $self->is_token_operator($e->[$i]) // '';
        my $info = $self->op_info($e->[$i]);
        if ($tok_op eq ':' || ($info && $info->{prec} < $ternary_prec)) {
          $false_end = $i - 1;
          last;
        }
      }

      say "Ternary: cond_start=$cond_start, ?=$hi_ix, :=$colon_pos, ",
	  "false_end=$false_end"
          if 2 & DEBUG;

      # Extract the three parts
      my @condition  = @$e[$cond_start .. $hi_ix - 1];
      my @true_expr  = @$e[$hi_ix + 1 .. $colon_pos - 1];
      my @false_expr = @$e[$colon_pos + 1 .. $false_end];

      # Parse each part recursively
      my $cond_id  = $self->parse(\@condition);
      my $true_id  = $self->parse(\@true_expr);
      my $false_id = $self->parse(\@false_expr);

      # Build ternary node
      my($ternary_node, $ternary_id) = $self->make_node_insert('ternary');
      $self->add_child_to_node($ternary_id, $cond_id);
      $self->add_child_to_node($ternary_id, $true_id);
      $self->add_child_to_node($ternary_id, $false_id);

      # Replace the ternary portion (cond_start to false_end) with ternary node
      splice @$e, $cond_start, $false_end - $cond_start + 1, $ternary_node;

      next;
    } elsif ($no_pars == 1) {
      # Hiighest prio op is for one param.
      my $prev  = $hi_ix ? $e->[$hi_ix-1] : undef;
      my $post  = ($hi_ix < scalar(@$e)-1) ? $e->[$hi_ix+1] : undef;

      my $postfix;
      my $can_be_postfix = $self->postfix->{$op_name} // 0;
      if ($can_be_postfix == 2) {
        $postfix++;          # Always postfix isn't in Perl (right? :-) )
      } elsif ($can_be_postfix == 1 && $prev) {
        # Might be postfix.
        # t1 op t2. So it must be 't1 <pfix> op t2', or 't1 op t2 <pfix>'.
        # Previous must be a term, next must be an op or end.

        if (! $self->is_token_operator($prev)
            && (! defined $post
                || $self->is_token_operator($post))) {
          $postfix++;
        }
      }

      if ($postfix) {
        # XXXXX Test:
        my $id_bef= $self->parse([$prev]);
        my($node, $id) = $self->make_node_insert('postfix_op');
        my $op_id      = $self->make_node($op);
        $self->add_child_to_node($id, $id_bef); # Expr.
        $self->add_child_to_node($id, $op_id);  # Postfix fun

        $e->[$hi_ix-1] = $node;
        splice @$e, $hi_ix, 1;
        next;
      } else {
        die "Got op '$op_name', not postfix. But there is nothing after it??"
            if ! $post;
        my $id_term    = $self->parse([$post]);
        # Mark \(LIST) so code-gen can distribute refs over list elements.
        # By the time we reach here, Structure::List has been converted to a
        # 'tree_val' PPIreference by the ()→node pass above (lines 704-723).
        if ($op_name eq '\\' && ref($post) eq 'PPIreference'
                             && ($post->{type} // '') eq 'tree_val') {
            $self->node_tree->set_metadata($id_term, 'backslash_paren_list', 1);
        }
        my $node = $self->_filetest_prefix_node($op, $op_name, $post, $id_term)
                // $self->_prefix_op_node($op, $id_term);

        $e->[$hi_ix] = $node;
        splice @$e, $hi_ix+1, 1;
        next;
      }

    }

    die "Unknown. Bug. op=" . _dd($op) . " info=" . _dd($op_info);
  }

  if (scalar(@$e) == 1 && $self->is_internal_node_type($e->[0])) {
    return $self->id_of_internal_node($e->[0]);
  }

  # Single atomic element (number, string, variable, etc.)
  if (scalar(@$e) == 1) {
    return $self->make_node($e->[0]);
  }

  die "Bug. Fell through. Missing case: " . _dd($e);
}


# Makes a list of nodes of the children of an expr:
# THE ARGUMENT RUN of the call word NOW, parsed to node ids: both spellings of a
# call, `NAME(RUN)` and `NAME RUN`, come here (#271).  A `my (LIST)` that is the
# WHOLE run of a builtin list operator is its argument LIST -- `pipe my ($r,
# $w)` is pipe($r, $w), as in perl (the parenthesised list is the listop's own;
# beside another argument it is ONE operand, and `socketpair my ($a, $b), D, T,
# P` is perl's "Not enough arguments").  A named unary takes one operand, and a
# declared sub's prototype counts the list as one.
sub _argument_run_ids {
  my ($self, $now, $run) = @_;
  return [] if !@$run;
  my $name = $self->is_word($now) ? $now->content : '';
  local $self->{_whole_my_list_is_run} = 1
    if defined Pl::PExpr::Config::keyword_class($name)
       && $self->word_class($name, $now) eq 'LSTOP';
  return $self->parse_list($run);
}

sub make_nodes_from_list {
  my $self      = shift;
  my $list      = shift;

  my @children  = $list->children();
  my $c_ids     = $self->parse_list(\@children);
  return $c_ids;
}

# Gets a list of "," separated parameters to a fun and call parse() on them.
# (Not for qw/foo bar ../, etc.)

# In parameters: array of expr objects, offset to start and to end.
# Returns: Array with list of IDs.
sub parse_list {
  my $self      = shift;
  my $e_list    = shift;        # Won't be changed.
  my $from      = shift;
  my $to        = shift;
  my $my_list_is_run = delete local $self->{_whole_my_list_is_run};

  # Copy data structure, since it will be modified in some places.
  if ($from || $to) {
    # Just working with part of that array?
    $to         = scalar(@$e_list)-1 # Default is the rest of expr.
        if ! defined $to;
    my @work    = @$e_list[$from .. $to];
    $e_list     = \@work;
  }

  say "Starting parse_list:\n"                 if 4 & DEBUG;
  $e_list       = $self->cleanup_for_parsing($e_list); # Needed??
  $e_list       = $self->remove_expression_object_around($e_list);
  $e_list       = $self->cleanup_for_parsing($e_list);
  # Strip declarators (my/our/state/local) - they may have been unwrapped above
  my @stripped  = $self->extract_declarations($e_list);
  $e_list       = \@stripped;
  if ($my_list_is_run) {                 # _argument_run_ids
    my @sig = grep { ref($_) !~ /::Whitespace$/ } @$e_list;
    return $self->make_nodes_from_list($sig[0])
      if @sig == 1 && ref($sig[0]) eq 'PPI::Structure::List' && $sig[0]->{_pcl_decl_list};
  }
  $self->handle_subcalls($e_list, 1); # If a funcall w/o () in the list.

  # Perl precedence: ',' binds TIGHTER than the low-precedence logical
  # operators (perlop: not > and > or/xor, and all of them are looser than
  # ',').  These streams reach us comma-first, so a top-level and/or/xor owns
  # the whole list: `A and B, C` is `A and (B, C)`, and f(1, 2 and 3, 4)
  # calls f(3, 4).  Reduce the loosest such operator (rightmost among equals
  # — left assoc) BEFORE any comma split; each side re-enters parse(), where
  # remaining commas become the usual progn/list handling.  A bare prefix
  # `not` with commas after it swallows the tail the same way — (1, not 0, 2)
  # is (1, not(0, 2)) — EXCEPT when its operand is parenthesized: `not(0), 5`
  # is a func-call-style not((0)) followed by 5.
  {
    my %LOGICAL_PREC = (or => 1, xor => 1, and => 2);
    my ($lo_ix, $lo_prec, @not_ix);
    for (my $i = 0; $i < scalar(@$e_list); $i++) {
      my $tok = $e_list->[$i];
      next if ref($tok) ne 'PPI::Token::Operator';
      my $op  = $tok->content();
      # `and => 1` — the fat comma auto-quotes the word; a key, not an op.
      my $next = $e_list->[$i+1];
      next if $next && ref($next) eq 'PPI::Token::Operator'
                    && $next->content() eq '=>';
      if (exists $LOGICAL_PREC{$op} && $i > 0) {
        if (!defined $lo_prec || $LOGICAL_PREC{$op} <= $lo_prec) {
          ($lo_ix, $lo_prec) = ($i, $LOGICAL_PREC{$op});
        }
      } elsif ($op eq 'not' && !$self->is_list($next)) {
        unshift @not_ix, $i;
      }
    }
    if (defined $lo_ix) {
      my @left  = @$e_list[0 .. $lo_ix - 1];
      my @right = @$e_list[$lo_ix + 1 .. $#$e_list];
      my $id_l  = $self->parse(\@left);
      my $id_r  = $self->parse(\@right);
      my $n_id  = $self->make_node($e_list->[$lo_ix]);
      $self->add_child_to_node($n_id, $id_l);
      $self->add_child_to_node($n_id, $id_r);
      return [$n_id];
    }
    # The rightmost `not` first: it may stand inside the operand of another.
    # In a ternary's arm the operand ends with the ARM (#6999: `$c ? not $x
    # : not $y, 5` is `$c ? (not $x) : (not($y, 5))`).
    for my $not_ix (@not_ix) {
      my $end     = $self->_not_operand_end($e_list, $not_ix + 1);
      my @operand = @$e_list[$not_ix + 1 .. $end];
      next if !grep { ref($_) eq 'PPI::Token::Operator' && $_->content() eq ',' }
                    @operand;
      my $id_term = $self->parse(\@operand);
      splice @$e_list, $not_ix, $end - $not_ix + 1,
             $self->_prefix_op_node($e_list->[$not_ix], $id_term);
      # fall through to the ordinary comma split with the reduced operand
    }
  }

  # 1. Split into list with ","-separated. Eval them
  say "Parts in list:\n", _dd $e_list         if 4 & DEBUG;
  my $parts     = $self->parse_comma_separated_list($e_list);
  say "Split into list:\n", _dd $parts        if 4 & DEBUG;

  # 2. Call the parts recursively to parse()
  my @node_ids;
  for my $e_part (@$parts) {
    # Skip empty parts (can happen with leading commas)
    next if !@$e_part;
    say "Parse this:", _dd $e_part            if 4 & DEBUG;
    my $id      = $self->parse($e_part);
    say "  ==> id: ", _dd $id                 if 4 & DEBUG;
    push @node_ids, $id;
  }

  say "Got node ids:", join(", ", @node_ids)   if 4 & DEBUG;
  return \@node_ids;
}

# Returns true if a PPI::Structure::Block looks like a hash constructor:
# first significant token is a bareword followed by =>
# e.g., {a => $_, b => $x}
# Extend an operand-boundary index over a trailing POSTFIX chain, returning the
# new (inclusive) end index.  This is the one place that knows the postfix grammar
#   postfix := [subscript] | {subscript}
#            | -> [..] | -> {..}              (arrow subscript)
#            | -> @* | -> %* | -> $*          (postfix deref)
#            | -> @[..] | -> @{..} | -> %[..] | -> %{..}   (postfix slice)
#            | -> method                      (method name; args are bounded elsewhere)
#            | -> <funcall>                    (method call whose `name(args)` handle_subcalls
#                                                already reduced — #153 chunk 3, W1)
#            | -> ( args )                       (coderef call: raw List, or the <tree_val> the
#                                                ()-replacement makes of it — chunk 3, W2)
#            | -> $#*                             (postfix last-index — chunk 3, W3)
#            | -> ${ EXPR }                        (computed method name — chunk 3, W7;
#                                                its `( args )` are taken by _term_extent)
# It replaces five hand-rolled, subtly-divergent copies of this walk that used to
# live in the named-unary / 1-arg-function operand-boundary logic (some handled
# `-> subscript` but not `-> @*`, etc.).  $end is the index of the last token of
# the term so far; the walk looks at $e->[$end+1] onward.  See
# docs/pexpr-term-parsing-review.md (Option A) for the rationale and Option B for
# the eventual two-phase replacement.
sub _extend_postfix_chain {
  my ($self, $e, $end) = @_;
  my $n = scalar(@$e);
  while ($end + 1 < $n) {
    my $nx = $e->[$end + 1];
    if (ref($nx) eq 'PPI::Structure::Subscript') {
      $end++;                                       # [..] or {..}
      next;
    }
    last unless ref($nx) eq 'PPI::Token::Operator'
             && $nx->content() eq '->'
             && $end + 2 < $n;
    my $after = $e->[$end + 2];
    if (ref($after) eq 'PPI::Structure::Subscript') {
      $end += 2;                                    # -> [..] / -> {..}
    } elsif (ref($after) eq 'PPI::Token::Cast'
             && $after->content() =~ /^[\$\@%&*]\*$/) {
      $end += 2;                                    # -> @* / %* / $* / &* / ** (#612)
    } elsif (ref($after) eq 'PPI::Token::Cast'
             && $after->content() =~ /^[\@%]$/
             && $end + 3 < $n
             && ($e->[$end + 3]->isa('PPI::Structure::Subscript')
                 || $e->[$end + 3]->isa('PPI::Structure::Block'))) {
      $end += 3;                                    # -> @[..]/@{..}/%[..]/%{..}
    } elsif (ref($after) eq 'PPI::Token::Word'
             || ref($after) eq 'PPI::Token::Symbol'
             || ref($after) eq 'PPI::Token::Magic') {
      $end += 2;                                    # -> method (name)
    } elsif (defined(my $name_end = $self->_dynamic_method_end($e, $end + 2))) {
      $end = $name_end;                             # -> $$name / ${ EXPR } (W7)
    } elsif ($self->is_internal_node_type($after)
             && ($after->{type} // '') eq 'funcall') {
      $end += 2;                                    # -> <funcall> (method + args, W1)
    } elsif (ref($after) eq 'PPI::Structure::List'
             || ($self->is_internal_node_type($after)
                 && ($after->{type} // '') eq 'tree_val')) {
      $end += 2;                                    # -> ( args )  coderef call (W2)
    } elsif (ref($after) eq 'PPI::Token::Cast'
             && $after->content() eq '$#*') {
      $end += 2;                                    # -> $#*  (W3)
    } else {
      last;
    }
  }
  return $end;
}

# ---------------------------------------------------------------------------
# #153 / E5.0 (Option B, docs/pexpr-term-parsing-review.md) — phase 1 pieces.
#
# _term_extent(\@e, $start, $limit) is the ONE walker that knows the term
# grammar:
#
#   term := cast* primary postfix*
#
# It returns the (inclusive) index of the last element of the term starting
# at $start — never past $limit — or undef when the walker cannot bound the
# term CONFIDENTLY.  undef is a first-class answer, not an error: a bare
# word (list operator? filehandle? class name? constant?), a prefix
# operator, or anything else outside the grammar above stays with the call
# site's legacy derivation.  The walker answers only when the tokens match
# the grammar; it never guesses, so switching a site to it can only replace
# hand-derived boundaries with grammar-derived ones, never widen coverage
# silently.
sub _term_extent {
  my ($self, $e, $start, $limit) = @_;
  my $n = scalar(@$e);
  $limit = $n - 1 if !defined($limit) || $limit > $n - 1;
  return undef if $start < 0 || $start > $limit;

  # cast*: sigil/reference casts ($ @ % & * \ $#) before the primary.
  my $i = $start;
  $i++ while $i < $limit && ref($e->[$i]) eq 'PPI::Token::Cast';
  return undef if ref($e->[$i]) eq 'PPI::Token::Cast';  # cast, no primary

  my $p = $e->[$i];
  my $r = ref($p);
  my $end;
  if ($r eq 'PPI::Token::Symbol'
      || $r eq 'PPI::Token::Magic'
      || $r eq 'PPI::Token::ArrayIndex'
      || $r =~ /^PPI::Token::Number/
      || $r =~ /^PPI::Token::Quote::/
      || $r =~ /^PPI::Token::QuoteLike::/
      # A match, a substitution or a transliteration is self-delimited like
      # qr// (`sin /;/, 9`, `lc /A/i ? 1 : 0`: PCL's PPI reads the pattern
      # after a builtin since group BE, docs/ppi-upstream-bugs.md §71).
      || $r =~ /^PPI::Token::Regexp::/
      || $r eq 'PPI::Token::HereDoc'
      || $r eq 'PPI::Structure::Block'
      || $r eq 'PPI::Structure::Constructor'
      || $r eq 'PPI::Structure::List'
      # PPI labels the leading `(…)` of a postfix-conditional CONDITION a
      # Structure::Condition (`return X if (A)->[0] ne 'tag'`); in an
      # expression it is just a parenthesised group — the same equivalence the
      # single-element site draws (#153 chunk 3, W8).
      || $r eq 'PPI::Structure::Condition') {
    $end = $i;
  } elsif ($self->is_internal_node_type($p)) {
    $end = $i;                       # already-reduced node
  } elsif ($self->is_word($p)) {
    # A word is a self-bounded term ONLY as `name(...)` — a call with
    # parens — or as `Name->…` — a word DIRECTLY followed by an arrow is the
    # invocant / callee of that arrow (class name, `shift->m`, `__PACKAGE__->m`,
    # `foo->[0]`) and nothing else: not a filehandle, not a list operator, not
    # an `=>` autoquote (#153 chunk 3, W5 — measured the second-largest
    # embedded population the fold left to the legacy loop).  WHAT the word
    # means is still decided by the reduction (the same branches as before);
    # the walker only bounds it.  Anything else about barewords is not this
    # walker's call.
    if ($i + 1 <= $limit && ref($e->[$i + 1]) eq 'PPI::Structure::List') {
      $end = $i + 1;
    } elsif ($i + 1 <= $limit && $self->is_arrow_op($e->[$i + 1])) {
      $end = $i;
    } else {
      return undef;
    }
  } else {
    return undef;                    # operator, regex-op, anything else
  }

  # GLOB SLOT: *name{SLOT} arrives as Symbol(*name) + Block({SLOT}) — PPI does
  # not attach the group as a Subscript after a glob sigil.  One postfix group,
  # and the chain CONTINUES: a slot yields a value (`*STDOUT{IO}->autoflush`).
  # (#153 chunk 3, W6 — the Glob branch's embedded firings over four
  # populations were all this shape.  `*{EXPR}{SLOT}` / `*$v{SLOT}` never
  # reach here: _precollapse_dyn_glob_slots reduces them before the loop.)
  if ($end == $i && $r eq 'PPI::Token::Symbol' && $p->content() =~ /^\*/
      && $end + 1 <= $limit
      && ref($e->[$end + 1]) eq 'PPI::Structure::Block'
      && $e->[$end + 1]->start() eq '{') {
    $end++;
  }

  # KV-slice postfix: %h{a,b} / %h[0,1] arrive as Symbol + Block/Constructor
  # (PPI does not attach these as Subscript).  One group, no further chain —
  # a KV slice yields a list; nothing postfixes it.
  if ($end == $i && $i == $start && $r eq 'PPI::Token::Symbol'
      && $p->content() =~ /^%/ && $end + 1 <= $limit) {
    my $nx = $e->[$end + 1];
    if ((ref($nx) eq 'PPI::Structure::Block' && $nx->start() eq '{')
        || (ref($nx) eq 'PPI::Structure::Constructor' && $nx->start() eq '[')
        || ref($nx) eq 'PPI::Structure::Subscript') {
      return $end + 1;
    }
  }

  # postfix*: subscripts and -> groups, via the single shared chain walker.
  # The chain walker's `-> method` step consumes only the NAME — the args of a
  # method call are a separate postfix step, taken here (#153 step 4a) because
  # the walker is the only caller that wants them: a parenthesised List
  # directly after a method name IS that call's argument list, and the chain
  # continues past it (`$o->m(1)->n(2)[0]`).  Before step 4 this shape made the
  # walker DECLINE rather than stop in the middle of a method call.  The list
  # may already be the <tree_val> the ()-replacement makes of it -- the shape a
  # DYNAMIC method name leaves (`$o->$m(1)->new(7)`: a static `name(1)` is a
  # <funcall> by then, the chain walker's W1), and the chain continues past it
  # the same way (#4481: it stopped at `$m`, and `(1)->new(7)` was parsed as a
  # second term -- the statement was DROPPED).
  while (1) {
    my $next = $self->_extend_postfix_chain($e, $end);
    my $args = $next + 1 <= $limit ? $e->[$next + 1] : undef;
    if ($next > $end
        && $args
        && (ref($args) eq 'PPI::Structure::List'
            || ($self->is_internal_node_type($args)
                && ($args->{type} // '') eq 'tree_val'))
        && $self->_follows_arrow($e, $next)) {
      $end = $next + 1;                # -> method ( args )
      next;
    }
    $end = $next;
    last;
  }
  return undef if $end > $limit;

  # A Block/Constructor group directly after a cast-deref term is PPI's
  # spelling of a SLICE on the deref (`@{$r}[0]`, `%{$h}{a}`) — a Subscript
  # everywhere else, but PPI classifies it by what precedes it, and a `}` or a
  # cast-deref does not qualify.  It is one postfix group and the term ends
  # there: a slice yields a list, and nothing postfixes a list.  (#153 step 4b;
  # the walker used to decline here rather than stop inside the term.)
  if ($i > $start && $end + 1 <= $limit
      && (ref($e->[$end + 1]) eq 'PPI::Structure::Constructor'
          || ref($e->[$end + 1]) eq 'PPI::Structure::Block')) {
    return $end + 1;
  }
  return $end;
}

# Extend an operand end index rightward through high-precedence binary
# operators (prec >= 55: . + - * / % x ** =~ !~ << >>) and their operands,
# stopping before comparison/logical/comma/assignment.  This is the
# named-unary precedence rule (`length $s + 1` == length($s + 1)); it is
# OPERATOR knowledge, deliberately separate from _term_extent's term
# grammar.  Factored from the two identical in-line walks at the
# named-unary operand site.
sub _extend_high_prec {
  my ($self, $e, $j) = @_;
  while ($j + 1 < scalar(@$e)) {
    my $nxt = $e->[$j + 1];
    if (ref($nxt) eq 'PPI::Token::Operator') {
      my $op_str = $nxt->content();
      unless ($op_str eq '->') {
        my $op_info = $self->config->precedences->{$op_str};
        last unless defined $op_info && $op_info->{prec} >= 55;
      }
    }
    $j++;
  }
  return $j;
}

# THE CLASS OF A CALL WORD at its call site (s543ag, item 1b of
# docs/parser-review-s525.md): perl's parse class, 'UNIOP' (a named unary),
# 'LSTOP' (a list operator), 'FUNC0' (no operand) or 'FUNC1' (`not`).
#   * a KEYWORD has its toke.c class (Pl::PExpr::Config::keyword_class) --
#     unless, HERE, it is not the builtin: a feature-gated keyword whose
#     feature is off (_gated_sub_here, #4703), or a weak keyword displaced at
#     this site by an import / `use subs` / CORE::GLOBAL override (the
#     registry the emission's override lookup reads, Pl::ExprToCL); then the
#     word is the user's sub;
#   * a DECLARED sub has its prototype's class (_proto_parse_spec);
#   * any other word is a list-operator call (perly.y `NOAMP subname
#     optlistexpr`).
sub word_class {
  my ($self, $name, $tok) = @_;
  return 'LSTOP' if !defined $name || !length $name;
  my $c = Pl::PExpr::Config::keyword_class($name);
  return $c if defined $c
            && !$self->_gated_sub_here($name, $tok)
            && !$self->_builtin_overridden_here($name, $tok);
  return $self->_declared_class($name) // 'LSTOP';
}

# The class a DECLARED sub's record gives NAME, or undef when NAME has no
# record of its own (the environment's builtin seed rows carry no min_params).
# _proto_parse_spec is the ONE reading of the prototype's shape.
sub _declared_class {
  my ($self, $name) = @_;
  return undef if !$self->has_environment;
  my $rec = $self->environment->get_prototype($name);
  return undef if !$rec || !defined $rec->{min_params};
  my $spec = $self->_proto_parse_spec($rec);
  return 'UNIOP' if ref($spec) eq 'ARRAY' && @$spec == 2
                 && $spec->[0] == 0 && $spec->[1] == 1;       # (;$)
  if (!ref($spec)) {
    my $c = { 0 => 'FUNC0', 1 => 'UNIOP', -1 => 'LSTOP' }->{$spec};
    return $c if defined $c;
  }
  die "PExpr: _proto_parse_spec answered '" . (ref($spec) ? "[@$spec]" : $spec)
    . "' for '$name', which has no class\n";
}

# Is keyword NAME displaced at TOK by a sub -- a weak keyword
# (Environment::builtin_is_overridable) with an import / `use subs` /
# CORE::GLOBAL override in force at TOK's position in the current package?
# The `CORE::NAME` spelling names the builtin unconditionally.
sub _builtin_overridden_here {
  my ($self, $name, $tok) = @_;
  return 0 if !$self->has_environment;
  return 0 if ref($tok) && $tok->{_core_qualified};
  my $env = $self->environment;
  return 0 if !$env->builtin_is_overridable($name);
  my $at  = (ref($tok) && $tok->can('location')) ? ($tok->location || undef) : undef;
  my $pkg = $env->current_package // 'main';
  return defined $env->builtin_override_target($pkg, $name, $at ? @$at[0, 1] : ())
    ? 1 : 0;
}

# THE OPERAND EXTENT of a paren-less call word at $i, by its CLASS (s543ag,
# item 1b).  perly.y has ONE operand rule per class, and this is that rule,
# at ONE site:
#   FUNC0  `term : FUNC0` -- no operand: the extent ends at the word ($i).
#   LSTOP  `listop : LSTOP optlistexpr` -- a LIST, up to the argument CEILING
#          ($ceiling, _listop_arg_ceiling: the same-level `and` `or` `xor`, an
#          enclosing ternary's `:`).
#   UNIOP  `term : UNIOP term` -- ONE term, and the production has UNIOP's
#          precedence (perly.y `%nonassoc UNIOP`, between the relational and
#          the shift operators), so the term extends through every operator
#          that binds tighter (shift, additive, multiplicative, `=~`, the
#          prefix operators, `**`, `->`) and stops at every one that binds
#          looser (relational, equality, bitwise, `&&` `||` `//`, `..`, `?:`,
#          assignment, the comma, `and` `or` `xor` `not`).  The TERM is
#          _term_extent's, the operators are _extend_high_prec's.
# Returns the index of the operand's last element; rule 12: a class without a
# rule dies naming it.
sub _operand_extent {
  my ($self, $e, $i, $class, $ceiling, $name) = @_;
  return $i       if $class eq 'FUNC0';
  return $ceiling if $class eq 'LSTOP';
  die "PExpr: no operand rule for the class '$class' of '" . ($name // '?') . "'\n"
    if $class ne 'UNIOP';
  return $ceiling if $ceiling <= $i + 1;
  my $end = $self->_term_extent($e, $i + 1, $ceiling);
  $self->_term_probe('unary', $name, $e, $i, $ceiling, $end) if $ENV{PCL_TERM_DECL};
  $end = $self->_unary_operand_declined($e, $i, $ceiling, $name) if !defined $end;
  return $self->_extend_high_prec($e, $end);
}

# The operand START of a named unary when _term_extent declines -- the two
# shapes it declines BY DESIGN (#153 step 5): a bare WORD primary (a call? a
# filehandle? a class name? a constant? -- not the term grammar's call) and a
# PREFIX operator (`!` `~`, unary `+` `-`, a filetest), plus a cast over a
# bare word (`ref \select`).  Returns where the operand's first piece ends;
# _operand_extent extends it through the tighter operators.  Every other
# first token is inside `cast* primary postfix*`, so the walker answered:
# a decline there would mean the term crossed the ceiling, which the
# ceiling's own definition forbids (it falls only at a top-level low-
# precedence operator or a ternary `:`) -- rule 12, loud.
sub _unary_operand_declined {
  my ($self, $e, $i, $ceiling, $name) = @_;
  my $next_term = $e->[$i + 1];
  return $i + 2 if ref($next_term) eq 'PPI::Token::Cast' && $ceiling >= $i + 2;
  return $i + 1 if $self->is_word($next_term)
                || ref($next_term) eq 'PPI::Token::Operator'
                || ref($next_term) eq 'PPI::Token::Cast';
  die sprintf "PExpr: term walker declined a %s operand to '%s' "
            . "(#153 step 5 believed this unreachable): %s\n",
      ref($next_term), $name // '?', $self->_tok_run_desc($e, $i, $ceiling);
}

# MEASUREMENT (#153, PCL_TERM_DECL=1): report every operand-site consultation
# the walker DECLINED, with the token run.  That inventory is what says which
# shapes still reach a site's fallback — the argument behind step 5's deletions
# and their `die` guards — so it stays live for whoever widens the walker next.
# Read it with tools/term-diff-sweep.pl over BOTH populations (the 111-file
# corpus alone is not enough; s361).
sub _term_probe {
  my ($self, $site, $fn, $e, $i, $ceiling, $ans) = @_;
  return if defined $ans;
  warn sprintf "PCL_TERM_DECL %s fn=%s toks=[%s]\n", $site, $fn,
      $self->_tok_run_desc($e, $i, $ceiling);
}

# Debug/probe helper: describe a token run compactly for PCL_TERM_DIFF logs.
sub _tok_run_desc {
  my ($self, $e, $from, $to) = @_;
  $to = scalar(@$e) - 1 if $to > scalar(@$e) - 1;
  my @out;
  for my $t (@$e[$from .. $to]) {
    if ($self->is_internal_node_type($t)) {
      push @out, '<' . ($t->{type} // 'node') . '>';
    } else {
      my $c = eval { $t->content } // '?';
      $c = substr($c, 0, 20) . '…' if length($c) > 21;
      my ($short) = (ref($t) =~ /([^:]+)$/);
      push @out, "$short($c)";
    }
  }
  return join(' ', @out);
}

# _reduce_term(\@e, $start, $limit) — reduce the term starting at $start to
# ONE parsed node.  Returns ($node_id, $next_index), or the empty list when
# _term_extent cannot bound the term.  The slice is reduced by the same
# recursive parse the operand sites use for their ranges today, so the node
# is identical to what the legacy derivations produce for the same range.
sub _reduce_term {
  my ($self, $e, $start, $limit) = @_;
  my $end = $self->_term_extent($e, $start, $limit);
  return () if !defined $end;
  my $node_id = $self->parse([ @$e[$start .. $end] ]);
  return ($node_id, $end + 1);
}

# --- #153 FOLD, chunk 1: phase-1 term reduction in the main loop -----------
#
# Reduce every POSTFIX-BEARING term whose primary the walker can claim into
# ONE node, in place, BEFORE the opportunistic arrow/subscript machinery
# runs.  After this pass the legacy loop sees a single already-reduced node
# where it used to hand-walk `$h -> {a} [2]` token by token; the reduction
# itself is _reduce_term's recursive parse of exactly the term's tokens, so
# the node is built by the SAME builder branches the in-place walk uses for
# the same tokens — byte-identical emission is the measured expectation, not
# a hope (corpus + suite emission compare, s375).
#
# Deliberately NOT folded here (they stay with the legacy loop, later
# chunks):
#   * a WORD-led term — indirect-object syntax, list operators, filehandles
#     and `=>` autoquote all read the raw word and its neighbours;
#   * a BLOCK-led term — a `{…}` after grep/map/sort/eval/do/sub is that
#     word's BLOCK ARGUMENT, not a hash-constructor primary; the
#     block-vs-constructor question belongs to handle_subcalls
#     (_ctor_deref_verdict, chunk 2 — s389);
#   * a term followed by a Block/Constructor group — the legacy loop has
#     combining rules that read the raw pair (indirect method args
#     `$o->SUPER::m{@a}`, kv-slice spellings); folding the left side would
#     blind them.
#
# The whole-array guard is load-bearing: _reduce_term parses the subrange
# through this same function, so claiming ALL of @$e would recurse forever.
# A term that IS the whole expression is exactly what the legacy machinery
# already reduces top-down; the fold's job is only the embedded case.
sub _fold_terms {
  my ($self, $e) = @_;
  for (my $i = 0; $i < scalar(@$e); $i++) {
    my $t = $e->[$i];
    my $r = ref($t);
    my $is_start =
         $r eq 'PPI::Token::Cast'
      || $r eq 'PPI::Token::Symbol'
      || $r eq 'PPI::Token::Magic'
      || $r eq 'PPI::Token::ArrayIndex'
      || $r eq 'PPI::Structure::List'
      || $r eq 'PPI::Structure::Condition'      # PPI's postfix-if paren label (W8)
      || $r eq 'PPI::Structure::Constructor'
      || $self->is_internal_node_type($t)
      # #153 chunk 3 (W5): a quoted string or a qw() list can head a postfix
      # chain (`"Class"->new`, `qw(a b)[1]`), and so can a WORD that is
      # DIRECTLY followed by an arrow (`Foo->new(...)`, `shift->m`,
      # `__PACKAGE__->m`) — the arrow makes the word an invocant, never a
      # filehandle / list operator / `=>` key.  All other words stay with the
      # main loop, by design (s364).
      || $r =~ /^PPI::Token::Quote::/
      || $r eq 'PPI::Token::QuoteLike::Words'
      || ($self->is_word($t) && $i + 1 < scalar(@$e)
          && $self->is_arrow_op($e->[$i + 1]));
    next if !$is_start;
    # A position PRECEDED by a cast or an arrow is the middle of some term,
    # never a start: folding the tail alone re-binds the subscript under the
    # wrong reading (`$$r[0]` would become `${ $r[0] }`; `$o->$m(...)`'s $m
    # would become an @m element).  The proper start (the cast / the chain
    # head) either claimed this position already or was guarded off.
    if ($i > 0) {
      my $prev = $e->[$i - 1];
      next if ref($prev) eq 'PPI::Token::Cast'
           || $self->is_arrow_op($prev);
      # ...and so is the ARGUMENT LIST of a method whose name is not a funcall
      # yet -- `-> $m ( args )`, `-> ${ EXPR } ( args )`: the `( args )` after
      # the name belongs to that call (_term_extent takes it), never a term
      # of its own.  Folding `(1)->new(7)` alone left `$o->$m` with no
      # arguments beside a second methodcall, and the statement DROPPED (#4481).
      if ($r eq 'PPI::Structure::List'
          || ($self->is_internal_node_type($t) && ($t->{type} // '') eq 'tree_val')) {
        next if ref($prev) =~ /^PPI::(?:Token::(?:Symbol|Magic|Word)|Structure::Block)\z/
             && $self->_follows_arrow($e, $i - 1);
      }
      # A Constructor is a genuine anon-array primary only where nothing
      # before it could own it as a POSTFIX group.  PPI classifies `[...]`
      # by its predecessor, and after a `)` (list slice `(...)[0]`), a qw
      # list, or an already-reduced node it hands over a Constructor that is
      # really a SUBSCRIPT — folding `[0]->{k}` alone would orphan the term
      # it subscripts (found live: ref.t list-slice rows, grep.t deref-map).
      # Only an operator (or expression start) guarantees primary position.
      next if $r eq 'PPI::Structure::Constructor'
           && ref($prev) ne 'PPI::Token::Operator';
    }
    my $end = $self->_term_extent($e, $i, undef);
    next if !defined $end;
    next if $i == 0 && $end == scalar(@$e) - 1;      # whole array: recursion guard
    # Postfix-bearing only: a bare `$x` / `@$x` / `(…)` term is left as raw
    # tokens — the machinery reads those shapes (content, sigils) all over.
    my $p = $i;
    $p++ while ref($e->[$p]) eq 'PPI::Token::Cast';
    next if $end <= $p;
    # Combining-rule guard: raw Block/Constructor after the term.
    if ($end + 1 < scalar(@$e)) {
      my $after = ref($e->[$end + 1]);
      next if $after eq 'PPI::Structure::Block'
           || $after eq 'PPI::Structure::Constructor';
    }
    my ($node_id) = $self->_reduce_term($e, $i, undef);
    next if !defined $node_id;
    # The tree stores an internal node's PPIreference wrapper as its data —
    # that wrapper (with its {type}) is what belongs in the token array.  A
    # non-wrapper result (the parse reduced to a raw token) gets a fresh one.
    my $node = $self->get_a_node($node_id);
    $node = $self->make_subtree_item($node_id)
        if !$self->is_internal_node_type($node);
    splice @$e, $i, $end - $i + 1, $node;
  }
  return;
}

# Pre-pass (runs before handle_subcalls): collapse a dynamic typeglob-slot into a
# single glob_slot node, for both spellings:
#   *{EXPR}{SLOT}  — Cast('*') + Block('{EXPR}') + {SLOT}
#   *$var{SLOT}    — Cast('*') + Symbol('$var')  + {SLOT}   (Perl: == *{$var}{SLOT})
# SLOT must be a known glob-slot bareword (CODE/SCALAR/…); it arrives as a Block
# (after a Block glob-name) or a Subscript (after a Symbol glob-name).  Doing this
# early — before handle_subcalls and before $var{SLOT} is read as a hash access —
# lets a preceding named unary (`defined *{$g}{CODE}` in Sub::Override) grab the
# whole glob-slot as one argument.  The in-loop handler (~line 1234) still covers
# the Block/Block form reached via later recursion.

# THE LIST SLICE (§48, task #3740).  PCL's PPI builds the `[` after the `)` of
# a list, of a statement modifier's condition or of a qw() as a Subscript
# (toke.c yyl_rightparen returns a term; docs/ppi-upstream-bugs.md §48), and
# the `[j]` / `{k}` groups after it as Subscripts too.  The arrow loop turns
# each arrow-less `[` group of that run into an a_ref_acc marked
# list_ctx_subscript (the base evaluated in LIST context and indexed), and a
# `{k}` into the ordinary hash access; an explicit `->` between two groups of
# the run stays (Case 0 leaves it).  By the time the arrow loop sees a group,
# the List before it is a tree_val node like any other and the groups after it
# follow reduced nodes, so the run is MARKED here, while the list is still a
# raw List / Condition / qw token.  (Until s532e PPI built the groups as
# Constructors and Blocks: `_retag_list_slice_subscripts`, a qw builder and a
# Constructor-after-node builder, `_term_extent`'s W4 and a Constructor arm of
# `_is_elided_call_prev` read that shape; they were measured inert over the
# corpus, perl's t/ + core lib, lib/ and the board, and deleted.)
sub _mark_list_slice_runs {
  my ($self, $e) = @_;
  for (my $i = 1; $i < scalar(@$e); $i++) {
    next unless ref($e->[$i]) eq 'PPI::Structure::Subscript'
             && $e->[$i]->start() eq '[';
    my $r = ref($e->[$i-1]);
    next unless $r eq 'PPI::Structure::List'
             || $r eq 'PPI::Structure::Condition'
             || $r eq 'PPI::Token::QuoteLike::Words';
    # `$code->(ARGS)[0]` is the element of the reference the call returns
    # (the arrow left out between the two groups), not a slice of ARGS.
    next if $i >= 2 && $self->is_arrow_op($e->[$i-2]);
    my $j = $i;
    while ($j < scalar(@$e) && ref($e->[$j]) eq 'PPI::Structure::Subscript') {
      $e->[$j]{_pcl_list_slice} = 1 if $e->[$j]->start() eq '[';
      $j++;
    }
    $i = $j - 1;
  }
}

# #411 (task #153 / B3.1): a `(args)` list DIRECTLY after a completed postfix
# element is an ELIDED-ARROW CALL of that element's result — perl lets you drop
# the `->` between chain links, so `$a[0](1)`, `$s2->()()`, `(sub{})[0]()` and
# `$r->{m}()` all call the coderef the left side yields.  PPI hands the trailing
# `(...)` over as a plain Structure::List with no operator before it, so the
# arrow/subscript reducer (Case 2, `X->(...)`) never fires and the statement
# DROPPED ("Bug. Fell through. Missing case: [").  Rather than teach the reducer
# a second call spelling, this pass makes the elided arrow EXPLICIT — exactly as
# _retag_* normalize PPI's predecessor-classified braces — so the ONE existing
# `-> ( args )` path (walker W2 + reduction Case 2) handles every shape.
#
# A List is an elided call iff its predecessor is a COMPLETED postfix element
# that yields a value, never the bare primary: a Subscript (`$a[0]`, `$h{k}`,
# `$x->{m}`, and a list slice `(sub{})[0]` -- PCL's PPI subscripts the list,
# docs/ppi-upstream-bugs.md §48) or a `-> ( )` call result (a List whose own
# predecessor is `->`).  A List after a bare Symbol (`$foo(1)` — not a call in perl), a Word (`func(1)` —
# the word's own args), an arrow (`$x->(1)` — already explicit) or a Cast is
# left alone.  Building a fresh list makes the insertion cascade: `$a[0]()(0)`
# becomes `$a[0]->()->(0)` because the `->` inserted before the first call is
# the predecessor the second call's rule then sees.
sub _insert_elided_call_arrows {
  my ($self, $e) = @_;
  my @out;
  for my $t (@$e) {
    if (ref($t) eq 'PPI::Structure::List' && $t->start && $t->start->content eq '('
        && @out && $self->_is_elided_call_prev(\@out)) {
      push @out, PPI::Token::Operator->new('->');
    }
    push @out, $t;
  }
  @$e = @out;
}

# Does the tail of the already-emitted run end in a completed postfix element a
# following `(...)` would CALL?  (See _insert_elided_call_arrows.)
sub _is_elided_call_prev {
  my ($self, $out) = @_;
  my $prev  = $out->[-1];
  my $prev2 = @$out >= 2 ? $out->[-2] : undef;
  my $rp = ref($prev);
  return 1 if $rp eq 'PPI::Structure::Subscript';  # $a[0](  $h{k}(  $x->{m}(  (sub{})[0](
  return 1 if $rp eq 'PPI::Structure::List'        # $s2->()(
           && $prev2 && $self->is_arrow_op($prev2);
  return 0;
}

sub _precollapse_dyn_glob_slots {
  my ($self, $e) = @_;
  for (my $i = 2; $i < scalar(@$e); $i++) {
    my $term = $e->[$i];
    next unless (ref($term) eq 'PPI::Structure::Block'
                 || ref($term) eq 'PPI::Structure::Subscript')
             && $term->start() eq '{'
             && $self->_block_is_glob_slot($term);
    my $name = $e->[$i-1];
    my $name_ok = (ref($name) eq 'PPI::Structure::Block' && $name->start() eq '{')
               || (ref($name) eq 'PPI::Token::Symbol'    && $name->content() =~ /^\$/);
    next unless $name_ok;
    # `*$$r{SLOT}` (Data::Dump's `*$$rval{$k}`, #3324): a run of `$` casts may
    # sit between the `*` and the name -- the glob is `*$$r`, the slot follows.
    my $k = $i - 2;
    $k-- while $k > 0 && ref($e->[$k]) eq 'PPI::Token::Cast' && $e->[$k]->content() eq '$';
    my $cast = $e->[$k];
    next unless ref($cast) eq 'PPI::Token::Cast' && $cast->content() eq '*';
    my $glob_id = $self->parse([@$e[$k .. $i-1]]);
    my ($node, $id) = $self->make_node_insert('glob_slot');
    $self->add_child_to_node($id, $glob_id);
    $self->_attach_glob_slot($id, $node, $term);
    $e->[$k] = $node;       # replace Cast '*' position with the glob_slot node
    splice @$e, $k + 1, $i - $k;   # remove the casts, glob-name and SLOT tokens
    $i = $k;
  }
}

# Classify the SLOT block of a dynamic glob-slot access *{EXPR}{SLOT}.
# Returns () if BLOCK is not a glob slot, otherwise a (kind, value) pair:
#   ('lit',  "CODE")     — a literal bareword slot ({CODE}); Perl's glob-slot
#                          autoquote means the bareword is the *string* "CODE",
#                          not a call to sub CODE, so it is recorded verbatim.
#   ('expr', \@tokens)   — anything else: a scalar var ({$type}), a string
#                          ({"CODE"}), or a full expression ({uc $x}, {"CO".$s}).
#                          Parsed and evaluated at runtime; p-glob-slot stringifies
#                          the result.  Moo's glob-copy loop uses the {$type} form.
# Only ever consulted in a `*`-cast-guarded context (every caller requires a
# preceding Cast '*'), and a glob has no hash-element semantics, so accepting an
# arbitrary expression here cannot make ordinary hash access $h{$k} mis-parse.
sub _glob_slot_spec {
  my ($self, $block) = @_;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return () unless @ch;
  # Lone bareword slot — restricted to the known slot names so an unknown bareword
  # isn't silently swallowed as a glob slot (it falls through to normal parsing).
  if (@ch == 1 && $ch[0]->isa('PPI::Token::Word')) {
    my $name = $ch[0]->content;
    return $name =~ /^(?:SCALAR|ARRAY|HASH|CODE|IO|GLOB|NAME|PACKAGE|FORMAT)$/
         ? ('lit', $name) : ();
  }
  # Everything else (scalar/string/expression) is computed at runtime.
  return ('expr', \@ch);
}

# True if BLOCK is a glob slot: {CODE}, {SCALAR}, ..., {$type}, or any expression.
# Used to recognize the SLOT block of *{EXPR}{SLOT} dynamic glob-slot access.
sub _block_is_glob_slot {
  my ($self, $block) = @_;
  return scalar($self->_glob_slot_spec($block)) ? 1 : 0;
}

# Attach the SLOT of a glob_slot NODE (whose glob is already child 0) from BLOCK:
# a literal bareword sets {slot_name}; anything else is parsed as a child
# expression and flagged {slot_is_expr} (codegen reads child 1, runtime stringifies).
sub _attach_glob_slot {
  my ($self, $id, $node, $block) = @_;
  my ($kind, $slot) = $self->_glob_slot_spec($block);
  if ($kind eq 'expr') {
    $self->add_child_to_node($id, $self->parse($slot));  # $slot = \@tokens
    $node->{slot_is_expr} = 1;
  } elsif ($kind eq 'lit') {
    $node->{slot_name} = $slot;
  } else {
    # Unrecognized lone bareword (e.g. *name{SOMEWORD}): keep its text verbatim,
    # defaulting to SCALAR for an empty block — matches the historical static
    # *name{SLOT} behavior (p-glob-slot returns undef for an unknown slot).
    my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children()
        if @ch == 1 && $ch[0]->isa('PPI::Statement');
    $node->{slot_name} = @ch ? $ch[0]->content() : 'SCALAR';
  }
}

# An expression-embedded block (map/grep/sort/eval body, do{}, a &-proto
# call's block, anon sub) is compiled by the PARSER — one call, one route
# (Phase B3, docs/plan-one-compiler-s411.md): Pl::Parser::embed_block answers
# through Parser2's `_v2_embed` hook when one is installed (structural forms,
# or v1's text as one raw form when the structural route declines — decided
# and captured there, never here) and with v1's own text otherwise (no
# Parser2 above this parse).  $kind 'map'|'grep'|'sort'|'eval' → an arrayref
# of BODY forms for an inline_lambda; 'do'|'sub' → the whole LAMBDA form for
# a func_ref.  Under analysis_only the block is not compiled at all and the
# node stays body-less (an emitter reaching it dies).
sub _embedded_block {
  my ($self, $block, $kind) = @_;
  return undef if $self->analysis_only;
  return $self->parser->embed_block($block, $kind);
}

# Is the brace group $block an anonymous-hash constructor rather than a BLOCK?
# A map/grep/(&@) body or a lone term brace group: a hash only when it opens
# with `WORD =>` (the intuit_more-style guess).  (The brace group that OPENS a
# deref block, `%{{ map … }}`, #2085, is PPI's Constructor since PPI §59.)
sub _block_is_hash_constructor {
  my ($block) = @_;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return @ch >= 2
      && ref($ch[0]) eq 'PPI::Token::Word'
      && ref($ch[1]) eq 'PPI::Token::Operator'
      && $ch[1]->content() eq '=>';
}

# `{}` / `{ }` / `{ # comment\n }` — braces with no content at all.  Same
# whitespace/comment-stripping and same lone-Statement unwrapping as its
# sibling above, so the two answer the same question about the same shape.
sub _block_is_empty {
  my $block = shift;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return scalar(@ch) == 0;
}

# #153 FOLD chunk 2 — perl's intuit_curly boundary for a brace group after
# grep/map/sort that is FOLLOWED by a `->` subscript (probed vs perl 5.40,
# s389): a hash-constructor-shaped `{…}` (or an empty `{}`) is not a block
# at all — it is an anon-hash EXPR term.  `grep {a=>1}->{a}, LIST` selects;
# `sort {a=>1}->{a}, (3,1)` prints "1 1 3" — the deref'd value is simply a
# LIST ELEMENT, sort has no expr-comparator form; `grep {}->{a}, LIST` is
# the empty-hash spelling.  A block-SHAPED `{…}` followed by `->` is a perl
# COMPILE-TIME syntax error (`near "}->"`) for all three words.  Returns
# 'ctor', 'err', or undef (no `->` subscript follows — not this boundary's
# question; the brace group keeps its block reading).
sub _ctor_deref_verdict {
  my ($block, $t1, $t2) = @_;
  return undef unless $t1 && $t2
    && ref($t1) eq 'PPI::Token::Operator' && $t1->content() eq '->'
    && ref($t2) eq 'PPI::Structure::Subscript';
  return (_block_is_hash_constructor($block) || _block_is_empty($block))
    ? 'ctor' : 'err';
}

# If a deref BLOCK contains exactly one bareword identifier (e.g. the `foo` in
# ${foo} / @{foo} / %{foo}), return that identifier — Perl autoquotes it into a
# symbolic ref to the package variable of that name.  Returns undef for anything
# else (a sub call `foo()` has a trailing List; `$ref`/`[...]`/`\ ...` are not a
# lone Word; multi-token blocks are expressions), so those keep their normal
# parse.
# Collapse a Cast sigil + Block-of-sole-bareword into a single variable token.
# ${name} → $name, @{name} → @name, %{name} → %name, $#{name} → $#name.
# Operates in place on the token list $e.  See the call site for rationale.
sub _collapse_braced_bareword_derefs {
  my ($self, $e) = @_;
  for (my $i = 0; $i < scalar(@$e) - 1; $i++) {
    my $cast = $e->[$i];
    next unless ref($cast) eq 'PPI::Token::Cast';
    my $sigil = $cast->content();
    next unless $sigil eq '$' || $sigil eq '@' || $sigil eq '%'
             || $sigil eq '$#';
    my $blk = $e->[$i+1];
    next unless ref($blk) eq 'PPI::Structure::Block' && $blk->start() eq '{';
    # `${name{KEY}}` / `${name[IDX]}` / `@{name[LIST]}` / `@{name{LIST}}` are
    # the ELEMENT / SLICE `$name{KEY}` ... (toke.c S_scan_ident: an identifier
    # followed by `{` or `[` inside `${...}` is the subscripted variable), not
    # a call of `name` (task #3864).
    if ($sigil eq '$' || $sigil eq '@') {
      if (my $sub = _block_word_subscript($blk)) {
        splice @$e, $i, 2, PPI::Token::Symbol->new($sigil . $sub->[0]), $sub->[1];
        next;
      }
    }
    my $bw = _block_sole_bareword($blk);
    # `${1}` / `@{1}` / `%{12}` / `$#{1}`: an all-DIGIT name is the same
    # spelling (#5370, s543k: perl's `${ DIGITS }` is the variable, never a
    # block -- `${1}` read the NUMBER 1).  PPI lexes the digits as a Number,
    # so the variable takes the token PPI makes for the PLAIN spelling (`$1` /
    # `@1` Magic, `%1` Symbol, `$#1` ArrayIndex); a subscript after it is the
    # element of @1 / %1, exactly as for `$1[0]` (#1679).
    if (!defined $bw && defined(my $dg = _block_sole_digits($blk))) {
      splice @$e, $i, 2, plain_name_token($sigil, $dg);
      next;
    }
    # `$#{^CAPTURE}`: a CARET name in the block.  PPI lexes `${^CAPTURE}` and
    # `@{^CAPTURE}` as one Magic token but has no token for the `$#` spelling,
    # so it alone arrives here as Cast + Block (task #412).
    $bw = _block_caret_name($blk) if !defined $bw;
    next unless defined $bw;
    splice @$e, $i, 2, plain_name_token($sigil, $bw);
  }
}

# The token PPI makes for the PLAIN spelling of a brace-named variable --
# SIGIL (`$` `@` `%` `$#`) + NAME: `$#NAME` an ArrayIndex; an all-DIGIT name
# the Magic `$1` / `@1` (`%1` a Symbol, #5370); any other a Symbol.  The
# collapse above and the `local` plan's reading (Pl::Stmt::brace_names_plain,
# s543l) build it here, one rule.
sub plain_name_token {
  my ($sigil, $name) = @_;
  return PPI::Token::ArrayIndex->new('$#' . $name) if $sigil eq '$#';
  return PPI::Token::Magic->new($sigil . $name) if $name =~ /\A\d+\z/ && $sigil ne '%';
  return PPI::Token::Symbol->new($sigil . $name);
}


# A caret-name deref block, `{^CAPTURE}` → the braced name.  Kept SEPARATE from
# _block_sole_bareword on purpose: that predicate also drives the symbolic-ref
# autoquote (`${foo}` → `${"foo"}`), where a caret name is not a package
# variable name at all.  Returning the braced form lets the collapse build the
# very `$#{^CAPTURE}` ArrayIndex token the ordinary `$#name` path already
# lowers — no new emission case (rule 11).
sub _block_caret_name {
  my $block = shift;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return undef unless @ch == 2
                   && ref($ch[0]) eq 'PPI::Token::Operator'
                   && $ch[0]->content() eq '^'
                   && ref($ch[1]) eq 'PPI::Token::Word';
  my $w = $ch[1]->content();
  return $w =~ /\A[A-Za-z_]\w*\z/ ? '{^' . $w . '}' : undef;
}


# A deref block holding exactly an identifier and ONE brace / bracket group,
# `{name{KEY}}` / `{name[IDX]}` (task #3864): returns [NAME, SUBSCRIPT] where
# SUBSCRIPT is that group as the PPI::Structure::Subscript PPI builds for the
# plain spelling `$name{KEY}` -- PPI lexes the group after a Word as a Block
# or a Constructor, so it is re-classed IN PLACE (its statement becomes the
# Statement::Expression a subscript holds, which the bareword-key autoquote
# reads).  A group already re-classed by an earlier walk of the same tokens
# is accepted as it is.  undef for anything else.
sub _block_word_subscript {
  my $block = shift;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return undef unless @ch == 2 && ref($ch[0]) eq 'PPI::Token::Word';
  my $w = $ch[0]->content();
  return undef unless $w =~ /\A[A-Za-z_]\w*(?:::\w+)*\z/;
  my $g = $ch[1];
  my $r = ref $g;
  # toke.c S_scan_ident excludes exactly one name: `${sub {...}}` is the deref of
  # an anonymous sub (`strNE(dest, "sub")` for the `{` spelling only).
  return undef if $w eq 'sub' && $r ne 'PPI::Structure::Constructor';
  return undef unless ($r eq 'PPI::Structure::Block' && $g->start() eq '{')
                   || ($r eq 'PPI::Structure::Constructor' && $g->start() eq '[')
                   || $r eq 'PPI::Structure::Subscript';
  if ($r ne 'PPI::Structure::Subscript') {
    bless $g, 'PPI::Structure::Subscript';
    for my $st ($g->children()) {
      bless $st, 'PPI::Statement::Expression' if ref($st) eq 'PPI::Statement';
    }
  }
  return [$w, $g];
}

sub _block_sole_bareword {
  my $block = shift;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return undef unless @ch == 1 && ref($ch[0]) eq 'PPI::Token::Word';
  my $w = $ch[0]->content();
  return ($w =~ /\A\w+(?:::\w+)*\z/ && $w !~ /\A\d/) ? $w : undef;
}

# A deref block holding exactly one all-DIGIT Number (`{1}`, `{ 12 }`, never
# `{ +1 }` / `{ \ 1 }` / `{ 1; }`, which are blocks): the digits, else undef
# (#5370).  The ONE reading of that spelling here; Parser2::_brace_name_refs
# is its document-level twin (the rename / requalify / binder passes).
sub _block_sole_digits {
  my $block = shift;
  my @ch = grep { ref($_) !~ /Whitespace|Comment/ } $block->children();
  if (@ch == 1 && $ch[0]->isa('PPI::Statement')) {
    @ch = grep { ref($_) !~ /Whitespace|Comment/ } $ch[0]->children();
  }
  return undef unless @ch == 1 && ref($ch[0]) eq 'PPI::Token::Number';
  my $d = $ch[0]->content();
  return $d =~ /\A\d+\z/ ? $d : undef;
}


# The two symbols a `sort` comparator lambda must BIND (#287, s380).
#
# Perl sets the `$a`/`$b` of the package the sort was COMPILED in.  v2 emits a
# whole block as ONE top-level CL form, so inside a block-level `package X;`
# region the reader has already interned every bare name in the ENCLOSING
# package — which is why Parser2's requalifier rewrites the region's source
# spellings ($a → $X::a) in the first place.  The comparator body therefore
# reads X's pair there and the section's bare pair everywhere else (a
# FILE-level `package X;` is split into its own top-level form, so a bare $a
# is already read as X's), and the lambda must bind whichever the body reads.
#
# The region test is Parser2's ONE package-in-effect walk (rule 11 — never a
# fresh scope loop here).  Without the v2 seam there is no requalifier either,
# so the bare pair is right by construction; that is what has_parser gates.
# The result is CL text, not perl text: package X's `$a` is the symbol `X::$a`.
sub _sort_pair {
  my ($self, $tok) = @_;
  return ['$a', '$b'] unless $self->has_parser;
  return ['$a', '$b'] unless ref $tok && $tok->isa('PPI::Element');
  my $pkg = Pl::Parser2::_pkg_region_at($tok);
  return ['$a', '$b'] unless defined $pkg;
  (my $sym = $self->parser->_cl_pkg_designator($pkg)) =~ s/^://;
  return ["${sym}::\$a", "${sym}::\$b"];
}

# This replaces all sub calls in an expression.
# It use known number of parameters for subs and priorities.

sub handle_subcalls {
  my $self       = shift;
  my $e          = shift;
  my $in_arglist = shift // 0;  # 1 when called from parse_list (inside explicit parens)

  say "---- handle_subcalls. Incoming expr:\n", _dd($e)     if 8 & DEBUG;

  # - - - Pre-pass: normalize CORE::<builtin> to the bare builtin name.
  # `CORE::foo` explicitly names Perl's builtin (bypassing any override).
  # Rewriting the token here makes ALL downstream logic — named-unary
  # detection, param specs, funcall recognition — treat it as the builtin.
  # Without this, `CORE::ref $x` / `CORE::shift` (no parens) parse as barewords.
  # Since #703 builtins ARE overridable (`use subs`), so the stripped token
  # keeps a MARKER: _core_qualified tells the emission's override lookup
  # (gen_funcall_form, #732) that this spelling names the builtin
  # UNCONDITIONALLY — deleting the prefix outright would hand CORE::length to
  # the same `use subs` lookup the bare spelling gets.
  for my $tok (@$e) {
    next unless ref($tok) eq 'PPI::Token::Word';
    my $c = $tok->content();
    if ($c =~ /^CORE::(\w+)$/
        && (exists $self->known_no_of_params->{$1}
            || $1 =~ /^(?:my|our|state|local)$/)) {
      $tok->set_content($1);
      $tok->{_core_qualified} = 1;
    }
  }

  # - - - Pre-pass (BEFORE fun(list) loop): Handle general indirect object syntax
  # "METHOD ClassName ARGS" → ClassName->METHOD(ARGS)
  # "METHOD $obj ARGS"      → $obj->METHOD(ARGS)
  # Must run BEFORE the fun(list) loop that transforms ClassName(ARGS) into a funcall,
  # which would prevent us from detecting the pattern.
  # Only triggers for non-builtin, non-keyword method names followed by uppercase Word or Symbol.
  {
    my %_indirect_skip = map { $_ => 1 } qw(
      my our local state
      return next last redo goto
      if unless elsif else
      while until for foreach do
      eval sub package use require no
      BEGIN END CHECK UNITCHECK INIT
      and or not xor CORE new
    );
    for (my $i = 0; $i < scalar(@$e) - 1; $i++) {
      my $now  = $e->[$i];
      my $next = $e->[$i+1];

      # First token must be a plain Word token (method name)
      next unless ref($now) eq 'PPI::Token::Word';
      next if $self->is_token_operator($now);
      my $method_name = $now->content;

      # Skip control keywords and "new" (handled by later pre-pass)
      next if $_indirect_skip{$method_name};

      # Skip known builtin functions
      next if exists $self->known_no_of_params->{$method_name};

      # Skip anything Perl already knows is CALLABLE here — a sub declared in
      # this file, a constant, an imported/prototyped name.  Perl resolves the
      # bareword at compile time and a known sub wins: `divide $text => 4` is
      # `divide($text, 4)`, never `$text->divide(4)`.  Without this the same
      # call parsed one way at statement level and the OTHER way inside a
      # `( … )` or `[ … ]` (only the nested form reaches this pre-pass), so
      # `[ divide $stdtext => 4 ]` died with "Can't locate object method
      # "divide" via package "<the string value>"" — Text-Balanced 05_extmul.t.
      # EXCEPT before the name of a package perl knows here: `PRELOAD
      # IO::WrapTie::Master LIST` is the method call though the file declares
      # `sub PRELOAD` (#7428, toke.c S_intuit_method).
      my $class_known = $self->_is_known_class_word($e, $i + 1);
      next if $self->_head_word_calls_sub($e, $i);

      # Skip if preceded by -> (this is a method name, not an invocant position)
      if ($i > 0 && $self->is_arrow_op($e->[$i-1])) {
        next;
      }

      # Determine invocant: next token must be uppercase-starting Word (class name)
      # or a Symbol ($var) as object reference
      my $invocant = _class_slot_word($next) // $next;
      my $invocant_is_class = 0;
      # `import PACKAGE LIST` (task #1506): perl's own spelling of
      # PACKAGE->import(LIST), and pragma packages are LOWER-case (`import
      # constant HAVE_THREADS => 0`, `import threads`), which the class shape
      # below refuses.  For the method `import` only, any package-shaped word
      # that is not itself callable here is the invocant -- `import` being
      # callable was already asked above (a file's own `sub import` keeps
      # `import "foo", 1` its call, settlement 2 of the task).
      my $import_invocant = $method_name eq 'import'
          && ref($invocant) eq 'PPI::Token::Word'
          && $invocant->content =~ /\A[^\W\d]\w*(?:::\w+)*\z/
          && !exists $self->known_no_of_params->{$invocant->content}
          && !$_indirect_skip{$invocant->content}
          && !$self->_is_known_callable($invocant->content, 1);
      if (ref($invocant) eq 'PPI::Token::Word'
          && !$self->is_token_operator($invocant)
          && ($import_invocant || $class_known
              || Pl::Environment::class_bareword_shape($invocant->content))) {
        # A qualified name (Foo::bar) immediately followed by parens is a
        # function call — `is UNIVERSAL::isa($x,$y)` is `is(UNIVERSAL::isa(...))`,
        # NOT the indirect-object `UNIVERSAL::isa->is(...)`.  (The `new Foo::Bar(...)`
        # indirect-with-parens form is handled by the dedicated `new` pre-pass.)
        # `import A::B(...)` with `import` no sub here needs no known package
        # (toke.c: the package test is asked only when the word IS a sub).
        if ($invocant->content =~ /::/ && !$class_known && !$import_invocant
            && $i + 2 <= scalar(@$e) - 1
            && ref($e->[$i+2]) eq 'PPI::Structure::List') {
          next;
        }
        # Skip all-uppercase invocants unless they are known declared packages:
        # unqualified all-caps words are typically filehandles (STDIN/STDOUT),
        # special blocks (BEGIN/END), or constants — not class names.
        # Exception: if the name is a known package, allow it as indirect invocant.
        if (Pl::Environment::all_caps_shape($invocant->content)) {
          my $is_known_pkg = $class_known || $self->has_environment
              && $self->environment->is_package($invocant->content);
          next unless $is_known_pkg;
        }
        $invocant_is_class = 1;
      } elsif (ref($invocant) eq 'PPI::Token::Symbol'
               && $invocant->content =~ /^\$/) {
        # If the token right after the symbol is ++ or --, this is $var++
        # (postfix operator on the invocant), not indirect object syntax
        if ($i + 2 <= scalar(@$e) - 1) {
          my $after_inv = $e->[$i+2];
          if (ref($after_inv) eq 'PPI::Token::Operator') {
            my $op = $after_inv->content;
            next if $op eq '++' || $op eq '--';
          }
        }
        $invocant_is_class = 0;
      } else {
        next;
      }

      # Find end of arg span: stop before low-priority operators (and/or/xor)
      # Find end of arg span.
      # Cases:
      # 1. Args in explicit parens: METHOD INV (args) → i+2 is a Structure::List.
      #    Stop at next ',' so we don't grab outer expression elements.
      # 2. No args (next is ',' separator or end of array): METHOD INV, other → no args.
      # 3. Bare args: METHOD INV a, b, c → grab all args until and/or/xor.
      my $args_explicit_parens = ($i + 2 <= scalar(@$e) - 1
                                  && ref($e->[$i+2]) eq 'PPI::Structure::List');
      # has_no_args: true when the invocant is the last token OR is immediately followed
      # by a comma (which is an outer-call arg separator, not a method arg).
      # e.g.  "method Pack, extra"  → Pack at i+2 is ',', so has_no_args=1 → only Pack
      my $has_no_args = 0;
      if ($i + 2 > scalar(@$e) - 1) {
        $has_no_args = 1;
      } elsif (!$args_explicit_parens) {
        my $first_arg_op = $self->is_token_operator($e->[$i+2]);
        if (defined $first_arg_op && $first_arg_op eq ',') {
          $has_no_args = 1;
        }
      }

      # For $variable invocants: require explicit parens around args OR be inside
      # an explicit arg list where the invocant is immediately followed by a comma
      # (meaning the comma is an outer separator, not part of the method's args).
      # "func $var, args" is ambiguous in standalone context — almost always a
      # normal function call (ok $x, 'desc', cmp_ok $a, '==', $b, etc.).
      # Exception: inside explicit parens (in_arglist=1), "method $obj, outer_arg"
      # with comma right after invocant is unambiguously "method($obj), outer_arg".
      # e.g. is(method $obj, "expected") → (p-method-call $obj 'method), "expected"
      my $comma_after_invocant = $has_no_args && ($i + 2 <= scalar(@$e) - 1);
      my $var_invocant_ok = $args_explicit_parens
          || ($in_arglist && $comma_after_invocant);
      next if !$invocant_is_class && !$var_invocant_ok;

      my $end_pars = $i + 1;  # default: just invocant, no args
      if ($args_explicit_parens) {
        $end_pars = $i + 2;   # perly.y: METHCALL0 indirob '(' optexpr ')'
      } elsif (!$has_no_args) {
        $end_pars = scalar(@$e) - 1;
        for my $j ($i + 2 .. scalar(@$e) - 1) {
          my $op = $self->is_token_operator($e->[$j]);
          if (defined $op) {
            if ($op eq 'and' || $op eq 'or' || $op eq 'xor') {
              $end_pars = $j - 1;
              last;
            }
          }
        }
      }

      # Build methodcall node: kids[0]=invocant, kids[1]=method, kids[2+]=args
      my($mc_node, $mc_id) = $self->make_node_insert('methodcall');

      # kids[0]: invocant
      if ($invocant_is_class) {
        # Class name bareword: wrap in funcall (gen_methodcall expects this shape)
        my($class_fc_node, $class_fc_id) = $self->make_node_insert('funcall');
        $self->add_child_to_node($class_fc_id, $self->make_node($invocant));
        $self->add_child_to_node($mc_id, $class_fc_id);
      } else {
        # $variable object: parse directly
        my $inv_id = $self->parse([$invocant]);
        $self->add_child_to_node($mc_id, $inv_id);
      }

      # kids[1]: method name
      $self->add_child_to_node($mc_id, $self->make_node($now));

      # kids[2+]: args (if any, after the invocant)
      if ($end_pars >= $i + 2) {
        my $arg_ids = $self->parse_list($e, $i + 2, $end_pars);
        for my $arg_id (@$arg_ids) {
          $self->add_child_to_node($mc_id, $arg_id);
        }
      }

      # Replace "METHOD INVOCANT [ARGS]" span with the single methodcall node
      splice @$e, $i, $end_pars - $i + 1, $mc_node;
    }
  }

  # - - - Pre-pass: Handle indirect object syntax "new ClassName ARGS"
  # Equivalent to ClassName->new(ARGS).  Must run BEFORE the fun(list) loop
  # below, which would otherwise collapse "ClassName(ARGS)" into a plain
  # funcall(ClassName, ARGS) and hide the indirect pattern (so `new Foo(1,2)`
  # mis-parsed as `new(Foo(1,2))`).  This is a dedicated handler for `new`
  # because the general indirect pre-pass skips all-caps invocants unless they
  # are known packages — but after the keyword `new`, even an all-caps bareword
  # (`new CGI`) is unambiguously a class name, never a filehandle.
  # Detects: Word("new") followed by a bare Word class name (not an operator).
  for (my $i = 0; $i < scalar(@$e) - 1; $i++) {
    my $now  = $e->[$i];
    my $next = $e->[$i+1];
    next unless $self->is_word($now) && $now->content() eq 'new';
    my $class_word = _class_slot_word($next) // next;
    next if $self->is_token_operator($next);
    # This package's own `sub new' before a sub's name: `new blessed $me' is
    # new(blessed($me)) (#7527).
    next if $self->_head_word_calls_sub($e, $i, 1);

    # Find end of args.
    # Explicit parens — `new Foo(ARGS)` — the args are exactly the single
    # Structure::List at i+2; do NOT grab trailing tokens (`new Foo(1), $x`).
    # Bare args — `new Foo 1, 2` — grab everything up to a low-priority operator.
    # No args — `new Foo, "x"` / `new Foo->m` (#4184): a COMMA or an ARROW right
    # after the class ends the indirect object (perl: `Foo->new`, and the comma
    # continues the ENCLOSING list; `new Foo->m` is `Foo->new->m`).
    my $end_pars;
    my $after_class = $self->is_token_operator($e->[$i+2] // '') // '';
    if (ref($e->[$i+2] // '') eq 'PPI::Structure::List') {
      $end_pars = $i + 2;
    } elsif ($after_class eq ',' || $after_class eq '=>'
             || $after_class eq '->') {
      $end_pars = $i + 1;
    } else {
      $end_pars = scalar(@$e) - 1;
      for my $j ($i + 2 .. scalar(@$e) - 1) {
        my $op = $self->is_token_operator($e->[$j]);
        if (defined $op && ($op eq 'and' || $op eq 'or' || $op eq 'xor')) {
          $end_pars = $j - 1;
          last;
        }
      }
    }

    # Build methodcall node: kids[0]=funcall{ClassName}, kids[1]=Word("new"), kids[2+]=args
    my($mc_node, $mc_id) = $self->make_node_insert('methodcall');

    # kids[0]: funcall wrapping the class name word (shape gen_methodcall expects)
    my($class_fc_node, $class_fc_id) = $self->make_node_insert('funcall');
    $self->add_child_to_node($class_fc_id, $self->make_node($class_word));
    $self->add_child_to_node($mc_id, $class_fc_id);

    # kids[1]: the method name "new"
    $self->add_child_to_node($mc_id, $self->make_node($e->[$i]));

    # kids[2..N]: arguments (if any)
    if ($end_pars >= $i + 2) {
      my $arg_ids = $self->parse_list($e, $i + 2, $end_pars);
      for my $arg_id (@$arg_ids) {
        $self->add_child_to_node($mc_id, $arg_id);
      }
    }

    # Replace "new ClassName ARGS" span with the single methodcall node
    splice @$e, $i, $end_pars - $i + 1, $mc_node;
  }

  # - - - Handle: `fun(...)`:
  # (Yes, loops to all but last.)
  for(my $i=0; $i < scalar(@$e)-1; $i++) {
    my $now     = $e->[$i];
    my $next    = $e->[$i+1];
    say "handle_subcalls: Look for subname(..) in:\n", _dd $now  if 8 & DEBUG;

    # Handle &funcname( list ) - direct function call with & sigil
    # e.g., &foo(1, 2) -> (pl-foo 1 2), &Pkg::foo(1,2) -> (Pkg::pl-foo 1 2)
    # The `&` sigil forces the user sub even when the name is a builtin (Perl
    # semantics: `&connect()` calls a user `sub connect`, not the builtin), via
    # force_user_sub. Gated on a trailing list, so `\&NAME` (no list) stays a
    # code-ref refgen and never reaches here.
    if (ref($now) eq 'PPI::Token::Symbol'
        && $now->content() =~ /^&(.+)$/
        && $self->is_list($next)) {
      my $func_name = $1;
      my $word_token = PPI::Token::Word->new($func_name);
      my($top_node, $top_id) = $self->make_node_insert('funcall');
      $top_node->{force_user_sub} = 1;
      # `&CORE::NAME(LIST)` is the BUILTIN with its arity enforced (perl's
      # pp_coreargs), never the prototype-ignoring & form (#4362).
      $top_node->{amp_core} = 1 if $func_name =~ /\ACORE::(?!GLOBAL::)/;
      my $c_ids = $self->make_nodes_from_list($next);
      my $node_id = $self->make_node($word_token);
      $self->add_child_to_node($top_id, $node_id);
      for my $c_id (@$c_ids) {
        $self->add_child_to_node($top_id, $c_id);
      }
      splice @$e, $i, 2, $top_node;
      next;
    }

    # Handle &$scalar(args) and &{expr}(args) — code ref call via & sigil
    # e.g., &$foo(1, 2)      -> (pl-funcall-ref $foo 1 2)
    # e.g., &{$arr[0]}(args) -> (pl-funcall-ref ($arr[0]) args...)
    if (ref($now) eq 'PPI::Token::Cast' && $now->content() eq '&'
        && $i + 2 < scalar(@$e) && $self->is_list($e->[$i+2])) {
      my $operand = $next;
      my $list    = $e->[$i+2];
      my $ref_id;
      # &$scalar(args) -- any SCALAR VARIABLE token: a Symbol or a Magic one
      # (`&$_(…)`, `&$1(…)`: PPI::Token::Magic is a Symbol subclass, and the
      # exact-class test here dropped the statement, #4807).  The one
      # predicate print's handle slot asks.
      if ($self->_is_scalar_fh_token($operand)) {
        $ref_id = $self->parse([$operand]);
      } elsif (ref($operand) eq 'PPI::Structure::Block') {
        # &{expr}(args) — parse the expression inside the braces
        my @blk_ch = grep { ref($_) !~ /Whitespace/ } $operand->children();
        if (@blk_ch == 1 && $blk_ch[0]->isa('PPI::Statement')) {
          @blk_ch = grep { ref($_) !~ /Whitespace/ } $blk_ch[0]->children();
        }
        $ref_id = @blk_ch ? $self->parse(\@blk_ch) : undef;
      }
      if (defined $ref_id) {
        my($top_node, $top_id) = $self->make_node_insert('ref_funcall');
        $self->add_child_to_node($top_id, $ref_id);
        my $c_ids = $self->make_nodes_from_list($list);
        for my $c_id (@$c_ids) {
          $self->add_child_to_node($top_id, $c_id);
        }
        # 4-arg splice: replace 3 elements (Cast+Symbol+List) with 1 node,
        # preserving any elements after $i+2 (e.g. comma and more args).
        splice @$e, $i, 3, $top_node;
        next;
      }
    }

    next
        if !$self->is_word($now); # Only want function calls.

    # `$o isa ("Q")': the infix operator, not a call of a sub `isa' (#7651).
    next if $i > 0 && $self->is_token_operator($now) && $self->_ends_operand($e, $i - 1);

    # #2193: after print / printf / say, a bareword HANDLE before a
    # parenthesised list is the handle, not a call (`print STDERR ("x")`) --
    # the print branch of the scan below takes it.
    next if $self->_print_handle_before_list($e, $i);

    # Strip the PROTOTYPE and/or ATTRIBUTES that may sit between the `sub`
    # keyword and an anonymous sub's block:
    #     sub (&) { … }        sub :lvalue { … }        sub :lvalue :method { … }
    #     sub ($x) :lvalue { … }
    # PPI spells an attribute as Operator(':') + Token::Attribute (the
    # attribute token carries its own parens, e.g. `prototype($$)`), so the
    # two forms interleave; consume whichever comes next until neither does.
    # Neither affects the generated CL — the named-sub path drops them the
    # same way — and removing them lets the ordinary `sub { BLOCK }` handler
    # below fire.  Without the ATTRIBUTE half, `sub :lvalue { … }` in
    # expression position fell through to "Missing case: [" and the whole
    # statement was replaced by a PARSE ERROR comment (op/sub_lval.t, #268).
    # A CLASSIC prototype on an anonymous sub (`sub ($) { … }`) is kept as
    # TEXT: perl's `prototype($anon)` answers it, so the func_ref built below
    # is wrapped in `__pcl_set_prototype(…, 'TEXT')` — the same registrar the
    # anonymous `:prototype(…)` attribute's pre-pass wrap calls (task #2533).
    # A paren list where signatures are in force is a signature, not this.
    my $anon_proto;
    my @anon_attrs;          # :lvalue :method ... (task #3162)
    if ($now->content() eq 'sub') {
      my $drop = 0;
      while ($i + 1 + $drop < scalar(@$e)) {
        my $t = $e->[$i + 1 + $drop];
        if (ref($t) eq 'PPI::Token::Prototype') {
          $anon_proto = Pl::Parser::prototype_token_text($t)
            if $drop == 0 && $self->has_parser
            && !$self->parser->head_is_signature($t->content, $t);
          $drop++;
          next;
        }
        last unless ref($t) eq 'PPI::Token::Operator' && $t->content eq ':'
          && $i + 2 + $drop < scalar(@$e)
          && ref($e->[$i + 2 + $drop]) eq 'PPI::Token::Attribute';
        # A LIVE `:prototype(…)` normally never reaches here: the named-sub
        # pass (Pl::Parser::_extract_prototype_attributes) has already turned
        # it into a runtime `__pcl_set_prototype` wrap.  But that pass has
        # silent bail-outs, and in those shapes the attribute arrives intact
        # and would be dropped without a word.  Announce it (#270 §8) — same
        # family as the anon-sub announce; the drop itself is effect-only.
        my $attr = $e->[$i + 2 + $drop];
        warn "PCL: attribute `:" . $attr->content . "` on an anonymous sub "
           . "is dropped (see docs/not-supported.md)\n"
          if $attr->content =~ /^prototype\(/;
        push @anon_attrs, $attr->content
          if $attr->content !~ /\Aprototype\(/;
        $drop += 2;
      }
      if ($drop) {
        splice @$e, $i + 1, $drop;
        $next = ($i + 1 < scalar(@$e)) ? $e->[$i + 1] : undef;
      }
    }

    say "handle_subcalls() Look for subname(..), was word. Is next list ",
        ($self->is_list($next) ? "Yes" : "No"), ". Dump:", _dd $next
        if 8 & DEBUG;

    # Handle grep/map( { BLOCK } LIST ) — paren form
    # e.g., map({$_} @list) — PPI gives Structure::List wrapping a Statement
    #   Structure::List → Statement → [Block, rest...]
    if ($self->is_list($next)) {
      my $func_name = $now->content();
      # Paren-wrapped indirect-object block form:
      #   system({ PROG } LIST) / exec({ PROG } argv...)
      # The leading brace block is the program path, the rest is argv.  The
      # funcall is marked `indirect_program`: the emitter spells it
      # (p-system :program PROG LIST...) so the runtime never uses the shell
      # and LIST[0] is argv[0], not an argument (#2082).
      if ($func_name eq 'system' || $func_name eq 'exec') {
        my @outer_ch = grep { ref($_) !~ /Whitespace/ } $next->children();
        my @inner_ch;
        if (@outer_ch == 1 && $outer_ch[0]->isa('PPI::Statement')) {
          @inner_ch = grep { ref($_) !~ /Whitespace/ } $outer_ch[0]->children();
        } else {
          @inner_ch = @outer_ch;
        }
        # Inside parens, PPI tokenises `{ PROG }` as an anon-hash Constructor,
        # not a Block — accept either, as long as it opens with `{`.
        if (@inner_ch
            && ref($inner_ch[0]) =~ /^PPI::Structure::(?:Block|Constructor)$/
            && $inner_ch[0]->start && $inner_ch[0]->start->content eq '{') {
          my $block = $inner_ch[0];
          my @rest_ch = @inner_ch[1 .. $#inner_ch];
          if (@rest_ch && ref($rest_ch[0]) eq 'PPI::Token::Operator'
              && $rest_ch[0]->content eq ',') {
            shift @rest_ch;
          }

          my($top_node, $top_id) = $self->make_node_insert('funcall');
          $top_node->{indirect_program} = 1;
          my $node_id = $self->make_node($now);
          $self->add_child_to_node($top_id, $node_id);

          # Block inner expression → program argument.
          my @bc = grep { ref($_) !~ /Whitespace/ } $block->children();
          if (@bc == 1 && ref($bc[0]) eq 'PPI::Statement') {
            my @sc = grep { ref($_) !~ /Whitespace/ } $bc[0]->children();
            @bc = @sc if @sc;
          }
          my $prog_expr = $self->cleanup_for_parsing(\@bc);
          $self->add_child_to_node($top_id, $self->parse($prog_expr));

          if (@rest_ch) {
            my $rest_expr = $self->cleanup_for_parsing(\@rest_ch);
            my $rest_ids  = $self->parse_list($rest_expr);
            $self->add_child_to_node($top_id, $_) for @$rest_ids;
          }

          splice @$e, $i, 2, $top_node;
          next;
        }
      }
      if ($func_name eq 'grep' || $func_name eq 'map' || $func_name eq 'sort') {
        # PPI wraps the list content in a Statement — unwrap it
        my @outer_ch = grep { ref($_) !~ /Whitespace/ } $next->children();
        my @inner_ch;
        if (@outer_ch == 1 && $outer_ch[0]->isa('PPI::Statement')) {
          @inner_ch = grep { ref($_) !~ /Whitespace/ } $outer_ch[0]->children();
        } else {
          @inner_ch = @outer_ch;
        }
        # sort( NAME LIST ) — named comparator in paren form
        # e.g. sort( Backwards @arr ) where Backwards is a sub name
        if ($func_name eq 'sort'
            && @inner_ch
            && $inner_ch[0]->isa('PPI::Token::Word')) {
          my $comp_name = $inner_ch[0]->content();
          # If NAME is followed immediately by (...), it's a function call: sort(func(args))
          # not a comparator: sort(NAME LIST).
          my $is_funcall = (@inner_ch >= 2 && ref($inner_ch[1]) eq 'PPI::Structure::List');
          if (!$is_funcall && $self->_sort_word_is_subname($comp_name, $inner_ch[1])) {
            my($top_node, $top_id) = $self->make_node_insert('funcall');
            my $node_id = $self->make_node($now);
            $self->add_child_to_node($top_id, $node_id);
            my($lambda_node, $lambda_id) = $self->make_node_insert('inline_lambda');
            $lambda_node->{params}          = ['$a', '$b'];
            $lambda_node->{body_cl}         = 'nil';
            $lambda_node->{for_func}        = 'sort';
            $lambda_node->{comparator_name} = $comp_name;
            $self->add_child_to_node($top_id, $lambda_id);
            # Rest of inner_ch (after NAME, skip optional leading comma)
            my @rest_ch = @inner_ch[1..$#inner_ch];
            if (@rest_ch && ref($rest_ch[0]) eq 'PPI::Token::Operator'
                && $rest_ch[0]->content eq ',') {
              shift @rest_ch;
            }
            if (@rest_ch) {
              my $rest_expr = $self->cleanup_for_parsing(\@rest_ch);
              my $rest_ids  = $self->parse_list($rest_expr);
              for my $rid (@$rest_ids) {
                $self->add_child_to_node($top_id, $rid);
              }
            }
            splice @$e, $i, 2, $top_node;
            next;
          }
        }
        # sort( $subref LIST ) — the scalar comparator in paren form: the same
        # question and the same node as the bare `sort $subref LIST` below.
        if ($func_name eq 'sort'
            && $self->_sort_scalar_is_comparator($inner_ch[0], $inner_ch[1])) {
          my($top_node, $top_id) = $self->make_node_insert('funcall');
          my $node_id = $self->make_node($now);
          $self->add_child_to_node($top_id, $node_id);
          $self->add_child_to_node($top_id, $self->_sort_scalar_comparator($now, $inner_ch[0]));
          my $rest_expr = $self->cleanup_for_parsing([@inner_ch[1 .. $#inner_ch]]);
          $self->add_child_to_node($top_id, $_) for @{ $self->parse_list($rest_expr) };
          splice @$e, $i, 2, $top_node;
          next;
        }

        # #153 FOLD chunk 2, paren spelling: grep({a=>1}->{a}, LIST) — the
        # brace group is an anon-hash TERM (see _ctor_deref_verdict), so
        # re-bless it into the Constructor it is and fall through to the
        # ordinary funcall path, which parses the List contents as plain
        # arguments.  The block-shaped spelling dies exactly as perl does.
        if (@inner_ch >= 3 && ref($inner_ch[0]) eq 'PPI::Structure::Block') {
          my $v = _ctor_deref_verdict(@inner_ch[0, 1, 2]);
          if (defined $v) {
            die 'PCL: syntax error near "}->" (a ' . $func_name
              . " BLOCK cannot be dereferenced)\n" if $v eq 'err';
            bless $inner_ch[0], 'PPI::Structure::Constructor';
          }
        }

        if (@inner_ch && ref($inner_ch[0]) eq 'PPI::Structure::Block') {
          my $block = $inner_ch[0];
          # Rest: children after the block; strip only the optional leading comma
          # (grep({ block }, LIST) has a comma between block and list, but
          # grep({ block } 1, 2, 3) needs the inner commas for parse_list).
          my @rest_ch = @inner_ch[1..$#inner_ch];
          if (@rest_ch && ref($rest_ch[0]) eq 'PPI::Token::Operator' && $rest_ch[0]->content eq ',') {
            shift @rest_ch;
          }
          # If rest is a single Structure::List, expand its children
          if (@rest_ch == 1 && ref($rest_ch[0]) eq 'PPI::Structure::List') {
            @rest_ch = grep { ref($_) !~ /Whitespace/ } $rest_ch[0]->children();
            # Unwrap inner Statement if present
            if (@rest_ch == 1 && $rest_ch[0]->isa('PPI::Statement')) {
              @rest_ch = grep { ref($_) !~ /Whitespace/ } $rest_ch[0]->children();
            }
          }

          my($top_node, $top_id) = $self->make_node_insert('funcall');
          my $node_id = $self->make_node($now);
          $self->add_child_to_node($top_id, $node_id);

          if ($self->has_parser) {
            my $params = ($func_name eq 'sort') ? $self->_sort_pair($now) : ['$_'];
            # (A following `->` deref chain never reaches this branch: the
            # chunk-2 normalizer above re-routed the ctor-shaped spelling
            # and died on the block-shaped one.)
            my $body_form = $self->_embedded_block($block, $func_name);

            my($lambda_node, $lambda_id) = $self->make_node_insert('inline_lambda');
            $lambda_node->{params}    = $params;
            $lambda_node->{body_form} = $body_form if $body_form;
            $lambda_node->{for_func} = $func_name;
            $self->add_child_to_node($top_id, $lambda_id);
          } else {
            my @bc = $block->children();
            my $be = $self->cleanup_for_parsing(\@bc);
            my $bid = $self->parse($be);
            my($sub_node, $sub_id) = $self->make_node_insert('anon_sub');
            $self->add_child_to_node($sub_id, $bid);
            $self->add_child_to_node($top_id, $sub_id);
          }

          if (@rest_ch) {
            my $rest_expr = $self->cleanup_for_parsing(\@rest_ch);
            my $rest_ids  = $self->parse_list($rest_expr);
            for my $rid (@$rest_ids) {
              $self->add_child_to_node($top_id, $rid);
            }
          }

          splice @$e, $i, 2, $top_node;
          next;
        }
      }
    }

    # #153 FOLD chunk 2, block spelling: `grep {a=>1}->{a}, LIST` — the brace
    # group followed by a `->` subscript is an anon-hash TERM, not a block
    # argument (see _ctor_deref_verdict).  Re-bless it into the Constructor
    # it is, so the branch below never fires and the ordinary word/args
    # machinery parses the term; die perl-shaped on the block-shaped
    # spelling.  This replaces the $deref_skip text-wrap route, which was
    # also silently WRONG for sort (it swallowed the deref'd value, which
    # perl treats as a plain LIST ELEMENT) and for eval (double-applied
    # deref — the wrapped chain was left in the stream and bound again).
    if (ref($next) eq 'PPI::Structure::Block'
        && $now->content() =~ /^(?:grep|map|sort)$/) {
      my $v = _ctor_deref_verdict($next, $e->[$i + 2], $e->[$i + 3]);
      if (defined $v) {
        die 'PCL: syntax error near "}->" (a ' . $now->content()
          . " BLOCK cannot be dereferenced)\n" if $v eq 'err';
        bless $next, 'PPI::Structure::Constructor';
      }
    }

    # #1285: a brace an EARLIER parse of this statement re-read as an
    # anonymous hash is a block again until this parse decides (below).
    if (ref($next) eq 'PPI::Structure::Constructor' && delete $next->{_pcl_hash_brace}) {
      bless $next, 'PPI::Structure::Block';
    }

    # Handle grep/map { BLOCK } LIST pattern
    # Uses Parser.pm callback for multi-statement blocks
    # Also handles: sub { ... } (anonymous subs)
    # Also handles: any function with & prototype (e.g., try { } from Try::Tiny)
    if (ref($next) eq 'PPI::Structure::Block') {
      my $func_name = $now->content();

      # Check if this function has & prototype (block arg)
      my $has_block_proto = 0;
      if ($self->environment) {
        my $proto = $self->environment->get_prototype($func_name);
        $has_block_proto = $proto && $proto->{has_block_arg};
      }

      # Indirect-object block form: system { PROG } LIST / exec { PROG } LIST.
      # Here the brace block is NOT a code block — it is the real program path,
      # while LIST supplies the argv (whose first element may differ from PROG,
      # a nuance the spawn cannot express).  The funcall is marked
      # `indirect_program`, which the emitter spells (p-exec :program PROG
      # LIST...) — never the shell, LIST[0] not an argument (#2082).
      if ($func_name eq 'system' || $func_name eq 'exec') {
        my($top_node, $top_id) = $self->make_node_insert('funcall');
        $top_node->{indirect_program} = 1;
        my $node_id = $self->make_node($now);
        $self->add_child_to_node($top_id, $node_id);

        # Parse the block's inner expression as the program argument.
        my @bc = grep { ref($_) !~ /Whitespace/ } $next->children();
        if (@bc == 1 && ref($bc[0]) eq 'PPI::Statement') {
          my @sc = grep { ref($_) !~ /Whitespace/ } $bc[0]->children();
          @bc = @sc if @sc;
        }
        my $prog_expr = $self->cleanup_for_parsing(\@bc);
        my $prog_id   = $self->parse($prog_expr);
        $self->add_child_to_node($top_id, $prog_id);

        # The remaining elements are the LIST (argv), and it ends where every
        # paren-less list operator's does — before a same-level and/or/xor:
        # `exec { "sh" } "n", "-c", $cmd or die` is (exec … ) or die in perl.
        # This site used to take EVERYTHING to the end, so the `or die` became
        # an argv element and the program ran with a die in its argument list
        # (#2082 review probe).  _take_rest_as_args is the one copy of that rule.
        $self->_take_rest_as_args($e, $i, $top_id, $top_node);
        next;
      }

      # Indirect-object block form with a SUPER::-qualified method:
      #   SUPER::m {@a}       — block list = (invocant, args...)
      #   SUPER::m {} @a      — trailing LIST appended to the (empty) block list
      #   SUPER::m {@a} "b"   — both concatenate
      # Perl semantics (verified vs perl 5.40): the block's list value and the
      # trailing LIST concatenate, and the INVOCANT is the first element of
      # the combined list — exactly %pcl-super-indirect's calling convention
      # (ExprToCL's SUPER:: funcall special case), so lower all three shapes
      # to funcall(SUPER::m, BLOCK-ARGS..., LIST...).  Without this, a
      # trailing element after the block fell through to the parse-error die.
      if ($func_name =~ /^SUPER::\w+$/) {
        my($top_node, $top_id) = $self->make_node_insert('funcall');
        my $node_id = $self->make_node($now);
        $self->add_child_to_node($top_id, $node_id);

        my @bc = grep { ref($_) !~ /Whitespace|Comment/ } $next->children();
        if (@bc == 1 && ref($bc[0]) eq 'PPI::Statement') {
          my @sc = grep { ref($_) !~ /Whitespace|Comment/ } $bc[0]->children();
          @bc = @sc if @sc;
        }
        if (@bc) {
          my $blk_expr = $self->cleanup_for_parsing(\@bc);
          my $blk_ids  = $self->parse_list($blk_expr);
          $self->add_child_to_node($top_id, $_) for @$blk_ids;
        }
        if ($i + 2 < scalar(@$e)) {
          my @rest = @$e[$i + 2 .. $#$e];
          my $rest_list = $self->cleanup_for_parsing(\@rest);
          my $rest_ids  = $self->parse_list($rest_list);
          $self->add_child_to_node($top_id, $_) for @$rest_ids;
        }
        splice @$e, $i, scalar(@$e) - $i;
        $e->[$i] = $top_node;
        next;
      }

      # The THIRD answer of the same decision (#1285): after the name of a sub
      # known HERE whose prototype does not take a block, `{` stands where a
      # TERM is expected, and there it is the ANONYMOUS HASH constructor --
      # whatever the braces hold (`blk { 42 }` is blk({42}), `show { 'a' =>
      # 1 }` one HASH argument).  PPI guessed a block after the word; the
      # brace is re-read as the constructor PPI makes of `{ a => 1 }`, and the
      # word's call takes it as its first argument below.  The re-read is
      # MARKED on the node: the answer is this parse's, and a later parse of
      # the same statement may know a `&` prototype this one did not (a
      # BEGIN-time `*tt = \&_t` registers it in between: glob-sub-alias-01.t),
      # so every parse undoes it first (above the Block branch) and decides
      # afresh.
      if (!$has_block_proto
          && $self->_brace_after_name_is_hash($now, $i > 0 ? $e->[$i - 1] : undef,
                                              $e->[$i + 2])) {
        bless $next, 'PPI::Structure::Constructor';
        $next->{_pcl_hash_brace} = 1;
      }

      if ($func_name eq 'grep' || $func_name eq 'map' || $func_name eq 'sort'
          || $func_name eq 'eval' || $func_name eq 'do' || $has_block_proto) {

        # Create funcall with block as first param
        my($top_node, $top_id) = $self->make_node_insert('funcall');
        my $node_id = $self->make_node($now);
        $self->add_child_to_node($top_id, $node_id);

        # Use parser callback if available (handles multi-statement blocks)
        if ($self->has_parser) {
          # Determine parameters based on function type
          my $params = ($func_name eq 'sort') ? $self->_sort_pair($now)
                     : ($func_name eq 'eval') ? []
                     : ($func_name eq 'grep' || $func_name eq 'map') ? ['$_']
                     : [];  # Other & prototype functions: no implicit params

          # For grep/map/sort/eval, use inline lambda (cleaner, avoids emission issues)
          # eval { } in expression context must use inline form — defun side-effect would
          # corrupt the surrounding p-if argument list (e.g. eval{} inside elsif condition).
          # For other blocks, use named function (may need to be called separately)
          if ($func_name eq 'grep' || $func_name eq 'map' || $func_name eq 'sort'
              || $func_name eq 'eval') {
            # (A `->` deref chain after the block never reaches this branch
            # for grep/map/sort — the chunk-2 normalizer above re-routed or
            # died.  For eval/do the chain stays IN the token stream and is
            # bound onto the funcall node by the ordinary postfix machinery,
            # derefing the block's RESULT exactly as perl does.)
            my $body_form = $self->_embedded_block($next, $func_name);

            # Create inline_lambda node
            my($lambda_node, $lambda_id) = $self->make_node_insert('inline_lambda');
            $lambda_node->{params}    = $params;
            $lambda_node->{body_form} = $body_form if $body_form;
            $lambda_node->{for_func} = $func_name;
            $self->add_child_to_node($top_id, $lambda_id);
          } elsif ($func_name eq 'do') {
            # do { } : an INLINE lambda (funcall (lambda () (progn …))) — never
            # a named defun, whose emission would land between the branches of
            # a surrounding p-if when the do{} sits in an elsif condition.  The
            # progn (not (block nil)) keeps it loop-transparent: an unlabeled
            # last/next/redo inside the do{} escapes to the enclosing loop, as
            # in perl.  The parser answers with the whole lambda form.
            my($ref_node, $ref_id) = $self->make_node_insert('func_ref');
            $ref_node->{lambda_form} = $self->_embedded_block($next, 'do');
            # The BLOCK mark: only this func_ref is the block of `do {}`.
            # `do sub { ... }` / `eval sub { ... }` are do / eval EXPR with a
            # code ref (do FILE / eval STRING of its string, the sub is never
            # called) and reach ExprToCL as a func_ref too (#3945).
            $ref_node->{block_arg} = 1;
            $self->add_child_to_node($top_id, $ref_id);
          } else {
            # A &-prototype sub (e.g. try/catch, first/reduce) receives the
            # block as an anonymous sub: it must accept call arguments via @_,
            # since the caller may invoke it with args (Try::Tiny's catch
            # passes $error).  The whole lambda arrives as one form IN PLACE
            # (the same anon-sub wrapper as `sub {…}` below), so it stays
            # inside the enclosing lexical `let` and closes over it — never a
            # top-level `(defun --anon-block-N--)` hoisted out of that let,
            # the bug the #26 gate guards against (fable-answers-s345.md §3).
            my($ref_node, $ref_id) = $self->make_node_insert('func_ref');
            $ref_node->{lambda_form} = $self->_embedded_block($next, 'sub');
            $self->add_child_to_node($top_id, $ref_id);
          }
        } else {
          # Fallback: parse block as expression (single statement only)
          my @block_children = $next->children();
          my $block_expr = $self->cleanup_for_parsing(\@block_children);
          my $block_id = $self->parse($block_expr);

          # Add a sub wrapper for the block
          my($sub_node, $sub_id) = $self->make_node_insert('anon_sub');
          $self->add_child_to_node($sub_id, $block_id);
          $self->add_child_to_node($top_id, $sub_id);
        }

        # For grep/map/sort: parse remaining elements as the list to process.
        # For eval/do: the block is the only argument; don't consume what follows.
        #
        # For a user (&;@)-prototype sub (Try::Tiny's try/catch/finally), the
        # slurpy @ consumes only JUXTAPOSED trailing terms; a comma immediately
        # after the block terminates the slurp and belongs to the enclosing list.
        # Perl: `try {42}, 42, "d"` → try gets ONLY the block (the 42,"d" are
        # siblings), whereas `try {} catch {}` (no comma) → catch{} is slurped.
        # grep/map/sort are true list-ops whose list starts juxtaposed and then
        # continues across commas, so this only applies to $has_block_proto subs.
        #
        # A `->` ends it too, and for a different reason: the slurpy @ consumes
        # juxtaposed TERMS, and `->` cannot start one — it is a POSTFIX
        # operator that binds to the block call's RESULT.  Perl:
        # `intercept {…}->upgrade` is `intercept(sub{…})->upgrade` (probed for
        # `(&)` and `(&;@)`, for a method, a `->[0]` and a `->{k}`), whereas
        # swallowing the arrow left it at the head of an argument list with
        # nothing before it and the whole statement DROPPED with the
        # "Expr starts with ->/brace" die (task #482's file, Test-Simple's
        # t/Legacy/Regression/637.t and t/Test2/modules/API/InterceptResult.t).
        # Leaving the arrow IN the stream is exactly what eval/do already do
        # (see the note at the inline-lambda branch above): the ordinary
        # postfix machinery then binds it onto the funcall node.
        my $next_after = $e->[$i + 2];
        my $comma_stops = $has_block_proto
          && $next_after
          && $next_after->isa('PPI::Token::Operator')
          && ($next_after->content eq ','
              || $next_after->content eq '=>'
              || $next_after->content eq '->');

        if ($func_name eq 'eval' || $func_name eq 'do' || $comma_stops) {
          # Replace eval+block (2 elements) with result node in-place
          splice @$e, $i, 2, $top_node;
        } else {
          $self->_take_rest_as_args($e, $i, $top_id, $top_node);
        }
        next;
      }

      # Handle anonymous sub: sub { ... }
      if ($func_name eq 'sub') {
        # Use parser callback if available (handles multi-statement blocks)
        if ($self->has_parser) {
          # Anonymous subs receive call arguments via @_ (like named subs);
          # the parser answers with the whole lambda form.
          my($ref_node, $ref_id) = $self->make_node_insert('func_ref');
          $ref_node->{lambda_form} = $self->_embedded_block($next, 'sub');
          # Its attributes: recorded where perl records them, at creation
          # (task #3162) -- the same wrap shape as the prototype below.
          if (@anon_attrs) {
            my ($fc_node, $fc_id) = $self->make_node_insert('funcall');
            $self->add_child_to_node($fc_id,
              $self->make_node(_runtime_op_word(q(__pcl_set_attributes))));
            $self->add_child_to_node($fc_id, $ref_id);
            (my $q = join(' ', @anon_attrs)) =~ s/([\\'])/\\$1/g;
            $self->add_child_to_node($fc_id,
              $self->make_node(PPI::Token::Quote::Single->new("'$q'")));
            ($ref_node, $ref_id) = ($fc_node, $fc_id);
          }
          if (defined $anon_proto) {
            my ($fc_node, $fc_id) = $self->make_node_insert('funcall');
            $self->add_child_to_node($fc_id,
              $self->make_node(_runtime_op_word(q(__pcl_set_prototype))));
            $self->add_child_to_node($fc_id, $ref_id);
            (my $q = $anon_proto) =~ s/([\\'])/\\$1/g;
            $self->add_child_to_node($fc_id,
              $self->make_node(PPI::Token::Quote::Single->new("'$q'")));
            $ref_node = $fc_node;
          }


          # Replace sub { } with the function reference (4-arg splice preserves comma)
          splice @$e, $i, 2, $ref_node;
        } else {
          # Fallback: parse block as expression (single statement only)
          my @block_children = $next->children();
          my $block_expr = $self->cleanup_for_parsing(\@block_children);
          my $block_id = $self->parse($block_expr);

          # Create anon_sub node
          my($sub_node, $sub_id) = $self->make_node_insert('anon_sub');
          $self->add_child_to_node($sub_id, $block_id);

          # Replace sub { } with the anon_sub (4-arg splice preserves comma)
          splice @$e, $i, 2, $sub_node;
        }
        next;
      }
    }

    # Handle sort NAME LIST — named comparator sub (not a block form)
    # e.g. sort compare @list  →  (p-sort (lambda ($a $b) (pl-compare)) @list)
    # The lambda params $a/$b create dynamic bindings (since defvar makes them special),
    # so named comparator subs that read $a/$b as globals see the values.
    if ($now->isa('PPI::Token::Word') && $now->content() eq 'sort'
        && $next->isa('PPI::Token::Word')) {
      my $comp_name = $next->content();
      # Only treat as comparator if NOT a known built-in (reverse, etc.)
      # and NOT a keyword (my, if, etc.)
      if ($self->_sort_word_is_subname($comp_name, $e->[$i+2])) {
        my($top_node, $top_id) = $self->make_node_insert('funcall');
        my $sort_id = $self->make_node($now);
        $self->add_child_to_node($top_id, $sort_id);

        # Inline lambda that wraps the named comparator call
        # body_cl is a placeholder; comparator_name drives ExprToCL codegen
        my($lambda_node, $lambda_id) = $self->make_node_insert('inline_lambda');
        $lambda_node->{params}          = $self->_sort_pair($now);
        $lambda_node->{body_cl}         = 'nil';
        $lambda_node->{for_func}        = 'sort';
        $lambda_node->{comparator_name} = $comp_name;
        $self->add_child_to_node($top_id, $lambda_id);

        # Parse remaining elements (after sort + NAME) as the list
        $self->_take_rest_as_args($e, $i, $top_id, $top_node);
        next;
      }
    }

    # Handle sort $scalar LIST — scalar variable as comparator (coderef, string, glob, glob ref)
    # e.g. sort $sortsub 4,1,3,2  →  (p-sort (lambda ($a $b) (funcall (p-sort-get-fn $sortsub) $a $b)) ...)
    # Only when a TERM follows the scalar (_sort_scalar_is_comparator, the one
    # question for this form and the parenthesised one): `sort $ar->@*`,
    # `sort $text =~ /re/g`, `sort $p, $q` sort a LIST that starts with it.
    if ($now->isa('PPI::Token::Word') && $now->content() eq 'sort'
        && $self->_sort_scalar_is_comparator($next, $e->[$i + 2])) {
      my($top_node, $top_id) = $self->make_node_insert('funcall');
      my $sort_id = $self->make_node($now);
      $self->add_child_to_node($top_id, $sort_id);
      $self->add_child_to_node($top_id, $self->_sort_scalar_comparator($now, $next));

      $self->_take_rest_as_args($e, $i, $top_id, $top_node);
      next;
    }

    next
        if !$self->is_list($next);

    # A stripped `my(...)`/`our(...)` declaration list is NOT this call's
    # argument parens: `f my($y), LIST` must parse as f($y, LIST).  Leave it for
    # the bare list-operator pass below (which grabs args until a low-prio op).
    next
        if ref($next) eq 'PPI::Structure::List' && $next->{_pcl_decl_list};

    # - - - open / sysopen
    # Special handling: register bareword filehandle BEFORE parsing args.
    # `sysopen` takes its handle in the SAME first slot (task #730), so the two
    # share this registration rather than growing a second copy of it.
    my $func_name = $now->can('content') ? $now->content() : '';
    # `return` is a list operator that is NEVER a function: its parentheses
    # are a TERM of its list, not its call parens -- `return (1, 2), 3`
    # returns 1, 2, 3 (#5373: the parens were taken as the whole argument list
    # and `, 3` vanished; `return (1, 2) x 2, 3` lost its tail the same way).
    # Every other list operator keeps perl's "looks like a function" rule
    # (`print((1, 2), 3)`, `die ("A"), "B"`).  Left, like a declaration list
    # above, to the bare list-operator pass below -- when a COMMA follows the
    # parens at this level: without one the two readings are the same list,
    # and `return (A, B);` keeps its `(p-return A B)`.
    next if $func_name eq 'return'
         && grep { ref($_) eq 'PPI::Token::Operator' && $_->content =~ /^(?:,|=>)$/ } @$e[$i + 2 .. $#$e];
    if (($func_name eq 'open' || $func_name eq 'sysopen') && $self->has_environment) {
      # Peek at first argument - if it's a bareword, register it as filehandle
      my @list_children = $next->children();
      if (@list_children) {
        my $first_child = $list_children[0];
        # Unwrap PPI::Statement::Expression if present
        if (ref($first_child) eq 'PPI::Statement::Expression') {
          my @expr_children = $first_child->children();
          $first_child = $expr_children[0] if @expr_children;
        }
        # Check if first arg is a bareword (not a variable)
        if (ref($first_child) eq 'PPI::Token::Word') {
          my $fh_name = $first_child->content();
          # Register as filehandle (skip 'my' keyword)
          if ($fh_name ne 'my') {
            $self->environment->add_filehandle($fh_name);
          }
        }
      }
    }

    # Special handling for split with regex pattern: mark regex before parsing
    if ($func_name eq 'split') {
      my @list_children = $next->children();
      for my $child (@list_children) {
        my @check = ref($child) eq 'PPI::Statement::Expression'
                  ? $child->children() : ($child);
        for my $item (@check) {
          if (ref($item) =~ /^PPI::Token::Regexp/) {
            $item->{_has_match_context} = 1;
            last;
          }
        }
      }
    }

    # Paren-form print/say/printf with a leading filehandle inside the parens:
    #   print($fh LIST)  print(STDERR LIST)  print({EXPR} LIST)
    # Extract the filehandle from the front of the list (it has no separating
    # comma) and prepend it as the funcall's first child.
    my ($paren_fh_id, $fh_heal);
    if ($func_name eq 'print' || $func_name eq 'say' || $func_name eq 'printf') {
      ($paren_fh_id, $fh_heal) = $self->_extract_paren_filehandle($next);
    }

    # Replace the two items in expr with a subtree:
    my($top_node, $top_id) = $self->make_node_insert('funcall');

    my $c_ids   = $self->_argument_run_ids($now, [$next->children]);
    # Args are built (make_nodes_from_list copies before mutating): re-attach the
    # pruned filehandle token so the shared PPI tree is pristine for any re-parse.
    if ($fh_heal) {
      my ($fh_el, $anchor) = @$fh_heal;
      if ($anchor && $anchor->parent) { $anchor->insert_before($fh_el) }
      elsif ($next->isa('PPI::Node')) {
        my ($expr) = grep { $_->isa('PPI::Statement') } $next->children;
        ($expr || $next)->add_element($fh_el);
      }
    }
    my $node_id = $self->make_node($now);

    # A bareword in a `*` slot means the same thing with parens as without —
    # `star(FOO, sub{…})` and `star FOO, sub{…}` are one call in perl and both
    # pass "FOO" (t/comp/proto.t asserts it).  The paren form used to get the
    # right answer only by ACCIDENT: the paren-less site registered FOO as a
    # handle, and the leaf emitter then spelled every later FOO as a bareword.
    $self->_read_star_slot_bareword($func_name, $c_ids)
      if @$c_ids && $self->has_environment;

    $self->add_child_to_node($top_id, $node_id);
    if (defined $paren_fh_id) {
      $self->add_child_to_node($top_id, $paren_fh_id);
    }
    for my $c_id (@$c_ids) {
      $self->add_child_to_node($top_id, $c_id);
    }

    # A WORD AFTER `->` IS A METHOD NAME (#2083): `$x->length()` calls the
    # METHOD with no arguments -- none of the builtin rewrites below (split's
    # pattern, the `$_`/`@_` default, the named-unary comma collapse) may
    # touch it.  Math::BigFloat's `$mant->length()` arrived with `$_` as an
    # extra argument and BigInt::length carped "Rounding is not supported".
    my $is_method_name = $self->_word_is_method_name($e, $i);

    # Add implicit $_ if function defaults to it (split's " ", $_ included)
    if (!$is_method_name) {
      $self->add_implicit_default_param($func_name, $top_id);
      $self->collapse_extra_unary_params($func_name, $top_id);
    }

    # So it is marked as finished.
    $e->[$i]    = $top_node;
    splice @$e, $i+1, 1;        # Remove parameters.
  }

  say "---- handle_subcalls: Before main loop. Has ", _dd $e   if 8 & DEBUG;

  # - - - Look for remaining funcalls without () around parameters:
  for(my $i=scalar(@$e)-1; $i >= 0; $i--) {
    my $now     = $e->[$i];

    # - - - A lower prio op than "," ends a param list to a fun:
    # foo a, b, c or d etc ==> foo(a,b,c) or d etc.
    # Its position is derived at the point of use (see "Parse parameters"
    # below), NEVER cached here: this loop's own reductions splice @$e and
    # shift positions, so a saved index goes stale (#343).
    my $op_name = $self->is_token_operator($now);
    if (defined $op_name && ($op_name eq 'and'
                             || $op_name eq 'or'
                             || $op_name eq 'xor')) {
      next;   # a boundary operator, never a call word
    }

    # - - - Make certain it is a fun name:
    # Note: is_word() returns 1 if word, undef otherwise (NOT the word content)
    next unless $self->is_word($now);
    my $sub_name = $now->content;

    # - - - Skip if this word is a binary operator (e.g. 'isa')
    # These are recognized by is_token_operator and handled in the binary op parser.
    next if $self->is_token_operator($now);

    # - - - Skip if preceded by a word-form binary operator (e.g. 'isa')
    # e.g. '$obj isa BaseClass' — BaseClass is a class name bareword, not a function call
    if ($i > 0) {
      my $prev_elem = $e->[$i - 1];
      if (ref($prev_elem) eq 'PPI::Token::Word' && $self->is_token_operator($prev_elem)) {
        next;  # Skip - RHS of a word-form binary operator, not a function name
      }
    }

    # - - - Skip if this word is followed by -> (class method call; Foo->new)
    # The word is a class/package name, not a function call
    if ($i + 1 < scalar(@$e)) {
      my $next_elem = $e->[$i + 1];
      if ($self->is_arrow_op($next_elem)) {
        next;  # Skip - will be handled as method call in parse()
      }
    }

    # - - - Skip if this word is preceded by -> (method name like $obj->method)
    # The word is a method name, not a function call
    if ($i > 0) {
      my $prev_elem = $e->[$i - 1];
      if ($self->is_arrow_op($prev_elem)) {
        next;  # Skip - will be handled as method call in parse()
      }
    }

    # - - - Skip if this is a bareword filehandle for a function with * prototype:
    # open FH, ...; print STDERR "hello" - FH/STDERR are filehandles, not functions
    # Functions like open, close have * as first param prototype.
    # print/say/printf are handled specially (no prototype) but also take filehandles.
    # The shape is asked of the NAME, so a package-qualified spelling is a
    # handle here too (#491): this scan runs RIGHT to LEFT, so without it
    # `print Foo::H1 "x"` reduced `Foo::H1` to a funcall before `print` was
    # ever looked at, and the `:fh` site downstream never saw a Word.
    if ($i > 0 && Pl::Environment::fh_bareword_shape($sub_name)) {
      my $prev = $e->[$i - 1];
      if ($self->is_word($prev)) {
        my $prev_name = $prev->content;
        my $is_fh_func = 0;

        # print/say/printf have special handling, not prototypes
        if ($prev_name eq 'print' || $prev_name eq 'say' || $prev_name eq 'printf') {
          $is_fh_func = 1;
        }
        # Check if previous function takes * (filehandle) as first param
        elsif ($self->has_environment) {
          my $proto = $self->environment->get_prototype($prev_name);
          if ($proto && $proto->{is_proto} && @{$proto->{params}}) {
            my $first_param_type = $proto->{params}[0]{proto_type} // '';
            $is_fh_func = 1 if $first_param_type eq '*';
          }
        }

        next if $is_fh_func;  # Skip - will be handled when processing the function
      }
    }

    # - - - Check if this is a known filehandle:
    # Leave as bareword — don't treat as funcall.  It will be emitted as-is
    # by ExprToCL.
    #
    # UNLESS THE NAME IS ALSO CALLABLE HERE (task #532).  perl's registry of
    # open handles says nothing about what a bareword MEANS: `sub FILE2 {43}
    # tell FILE2; sub fh(*){…} fh FILE2` passes 43 — the sub is CALLED, and
    # it wins in a user `(*)` slot even though FILE2 is an open handle (the
    # asymmetry `_read_star_slot_bareword` documents: only a BUILTIN handle
    # slot lets the handle win).  Taking this exit for a callable name left a
    # plain Word that `_read_star_slot_bareword` then declined, so the leaf
    # emitted the registered handle's CL SYMBOL — an unbound variable that
    # killed the run, in the `(*)` slot AND in an `open`'s dup source (#594).
    #
    # Falling through instead classifies it the ordinary way, and the two
    # slots where the HANDLE must still win are unaffected: the paren-less
    # filehandle slot returns above (the `$is_fh_func` skip), and the paren
    # form is unwrapped back to a Word by `_read_star_slot_bareword`'s
    # builtin half — which is exactly how `tell(FILE1)` with `sub FILE1`
    # declared already reaches -1 rather than 42.
    if ($self->has_environment && $self->environment->is_filehandle($sub_name)
        && $self->_bareword_callable_here($sub_name, $now) ne 'yes') {
      # …but as a whole ARGUMENT of a parenthesised sub or method call it is
      # no handle slot: under `no strict subs` perl passes the TEXT
      # (`foo(STDERR)` is "STDERR"), where the plain Word emitted the handle's
      # CL symbol and the load died "unbound variable" (task #2664).
      # (A fresh token carries the mark: the verdict is this parse's own.)
      if (!$self->_strict_subs_here($now)
          && $self->_is_paren_list_term($now, 1)) {
        my $w = PPI::Token::Word->new($now->content);
        $w->{_bareword_string} = 1;
        $e->[$i] = $w;
      }
      next;
    }

    # - - - Does it have zero parameters:
    # Simple case, e.g. time(), wantarray().

    # The ARITY of the name (known_no_of_params' convention, or a declared
    # sub's prototype): asked below only for "may the operand be ABSENT" --
    # a zero-arity word, or one that defaults to $_ / @_.
    my $no_pars = $self->no_params_of_sub($sub_name, $now);
    # Its CLASS (s543ag, item 1b): perl's parse class of the word HERE --
    # the class table's toke.c class, or a declared sub's prototype class.
    # Where the operand ENDS is the class's one rule (_operand_extent).
    my $class = $self->word_class($sub_name, $now);

    # Check if function takes 0 params, or can default to $_ or @_
    # and is followed by an operator (meaning no explicit args given)
    my $is_zero_param = 0;
    if (defined $no_pars) {
      if ($no_pars == 0 || $no_pars == -2 || $no_pars == -3) {
        $is_zero_param = 1;
      } elsif (ref($no_pars) eq 'ARRAY') {
        # Array spec like [1, -3] - check if it can take 0 params
        # -2 = default $_, -3 = default @_, 0 = explicit 0 params
        for my $spec (@$no_pars) {
          if ($spec == 0 || $spec == -2 || $spec == -3) {
            $is_zero_param = 1;
            last;
          }
        }
      }
    }

    # If can be zero-param, check if next token is an operator
    # (but NOT a Cast token like @, $, %, etc. which are deref operators for arguments)
    # Also NOT if the operator can be a unary prefix (like ~, !, +, -, not, \)
    # because then it's likely the start of an argument expression, not a binary op.
    # e.g., `length ~0` → length(~0), not length() followed by ~0
    if ($is_zero_param && $i + 1 < scalar(@$e)) {
      my $next = $e->[$i + 1];
      my $next_op = $self->is_token_operator($next);
      my %can_be_prefix = map { $_ => 1 } ('+', '-', '!', '~', '\\', 'not');
      # Filetest operators (-e, -f, -d, …) are always unary prefix: they start
      # an argument expression, not a binary op (e.g. `print -e $f`).
      if ($next_op && ref($next) ne 'PPI::Token::Cast'
          && !$can_be_prefix{$next_op}
          && $next_op !~ /^-[A-Za-z]$/) {
        # Function followed by binary-only operator - treat as zero params
        my($top_node, $top_id) = $self->make_node_insert('funcall');
        my $node_id = $self->make_node($now);
        $self->add_child_to_node($top_id, $node_id);
        $self->add_implicit_default_param($sub_name, $top_id);
        $self->collapse_extra_unary_params($sub_name, $top_id);
        $e->[$i] = $self->make_subtree_item($top_id, 'funcall');
        next;
      }
    }

    # FUNC0 (`term : FUNC0`): a word that takes no operand is a whole term.
    if ($class eq 'FUNC0') {
      my($top_node, $top_id) = $self->make_node_insert('funcall');
      my $node_id = $self->make_node($now);
      $self->add_child_to_node($top_id, $node_id);
      $e->[$i] = $self->make_subtree_item($top_id, 'funcall');
      next;
    }

    # - - - `- NAME`, a unary minus before a lone word that is no sub here, is
    # the string "-NAME" even under strict (#7431).
    if (my $w = $self->_negated_bareword_token($e, $i)) {
      $e->[$i] = $w;
      next;
    }

    # - - - If bareword is followed by binary-only operator, treat as zero-arg:
    # e.g., PI/2 should be PI() / 2, not PI(/2) which fails
    # Operators that CAN be unary prefix: + - ! ~ \ not
    # All other operators are binary-only and should terminate parameter list
    if ($i + 1 < scalar(@$e)) {
      my $next = $e->[$i + 1];
      my $next_op = $self->is_token_operator($next);
      if (defined $next_op) {
        # A name this file declares BELOW (`use constant PI` / `sub foo`
        # further down) is unknown to perl here, so a following `+`/`-` is
        # BINARY: `PI + 2` is "PI" + 2 (#2877).
        if ($self->_is_binary_only_op($next)
            || (($next_op eq '+' || $next_op eq '-')
                && $self->_bareword_callable_here($sub_name, $now) eq 'not-yet')) {
          # Binary-only operator - treat bareword as zero-arg function.
          # BUT: if the word is not a known function (not in known_no_of_params,
          # not declared in Environment), it's an unknown bareword string literal
          # in NO-STRICT code: e.g., !Bare || $x — Bare is the string "Bare".
          my $verdict_bop = $self->_bareword_callable_here($sub_name, $now);
          my $is_known_bop = $verdict_bop eq 'yes';
          # ALL-CAPS words (DIR, FILE, STDIN, MAXSIZE, etc.) are filehandles or
          # constants — leave them as funcalls so %p-fh-arg can identify them.
          # Only mixed-case unknown words (like Bare in !Bare) are string literals.
          # ASCII-ONLY on purpose — see all_caps_call_guess's header for why
          # this one does not share the Unicode widening (#820).
          my $is_all_caps_bop = _all_caps_guess_here($sub_name, $verdict_bop);
          # Under strict-subs an undeclared bareword is a COMPILE ERROR, so by
          # principle 9 anything that compiles here is a CALL, never a string —
          # a sub installed through a dynamic glob in a BEGIN loop is invisible
          # to the transpiler but real at runtime (task #193: File::Path's
          # `_IS_MSWIN32`, which also slips the ALL-CAPS escape via its leading
          # underscore).  Two operators autoquote the word to their left even
          # under strict and keep the string reading: `=>` (fat comma) and
          # `->` (class-name invocant).  This is the same strict_subs gate the
          # end-of-expression branch below already applies.
          my $strict_call_bop = $next_op ne '=>' && $next_op ne '->'
              && $self->_strict_subs_here($now);
          if (!($is_known_bop || $is_all_caps_bop || $strict_call_bop)) {
            $self->_mark_unplaceable_bareword($now, $sub_name, $verdict_bop,
                                              $next_op);
            next;
          }
          # An ALL-CAPS word nothing here can place, in `no strict subs`
          # code, is perl's string unless a sub / constant of that name is
          # known -- asked of the IMAGE (#6148, _image_answers_bareword).
          if ($verdict_bop eq 'no' && $next_op ne '=>' && $next_op ne '->'
              && $self->_image_answers_bareword($now)) {
            $e->[$i] = _image_bareword_token($now);
            next;
          }
          my($top_node, $top_id) = $self->make_node_insert('funcall');
          my $node_id = $self->make_node($now);
          $self->add_child_to_node($top_id, $node_id);
          # A zero-arg funcall built HERE needs the `$_`/`@_` default exactly
          # as the three sibling sites do — the helper is a no-op for anything
          # whose spec carries neither -2 nor -3, so this cannot reach a user
          # sub.  Reachable when the name is a `-2` BUILTIN that the
          # zero-param branch above declined because `no_params_of_sub`
          # answered for a same-named DECLARED SUB instead (that table is
          # keyed by the bare name, #421): `local $_ = …; join(",","a",
          # readpipe,"c")` in a file that also declares `sub readpipe`
          # elsewhere built `(p-backtick)` with no argument at all — an arity
          # error where perl reads $_ (t/op/exec.t:141, task #734).
          $self->add_implicit_default_param($sub_name, $top_id);
          $self->collapse_extra_unary_params($sub_name, $top_id);
          $e->[$i] = $self->make_subtree_item($top_id, 'funcall');
          next;
        }
      }
    }

    # - - - Parse parameters of fun:
    # The argument list of a paren-less list operator ends before the nearest
    # and/or/xor AT THIS LEVEL.  Derive that boundary from the CURRENT @$e,
    # never from an index saved earlier in the scan: this loop's own
    # reductions splice @$e and shift everything right of the reduction
    # leftward, so a saved position no longer means what it meant — the
    # arguments then swallow the operator that should end them (#343;
    # docs/b2-stale-operand-ceiling-s417.md has the trace and the
    # population scan, docs/b2-ceiling-fix-s418.md the equivalence argument).
    # …and before a ':' that closes an ENCLOSING ternary: `cond ? join "-",
    # @a : $fb` must parse as `cond ? (join "-", @a) : $fb`, not let join
    # swallow `: $fb` (which then orphans the colon and the whole expression
    # falls through).  A NESTED ternary's own ':' (whose '?' is inside the
    # args, e.g. `join "-", $c ? @a : @b`) stays part of the args.  ONE
    # helper carries both rules — the block-form path (_take_rest_as_args)
    # is its other consumer.
    # THE OPERAND EXTENT (s543ag, item 1b of docs/parser-review-s525.md):
    # ONE rule per class, at ONE site -- a named unary takes one term through
    # the operators that bind tighter than it, a list operator its whole
    # argument run up to the ceiling above.  (Before s543ag two sites decided
    # this from two hand tables: `named_unary` took the term + the tighter
    # operators, and the "strictly single" site -- every other name whose
    # arity table said "at most one" -- stopped at the first TERM, so
    # `close $fh . "x"` and `gmtime 0 + 86400` applied the operator to the
    # RESULT (#5751), and chomp / chop / glob / getprotobynumber had the
    # wrong class altogether (#5752).)
    my $end_pars = $self->_operand_extent($e, $i, $class,
                     $self->_listop_arg_ceiling($e, $i + 1, scalar(@$e) - 1),
                     $sub_name);

    # - - - Limit args for user-sub old-style prototypes (e.g., sub foo($)):
    # If the function has a fixed-count prototype with no @ or % param, limit
    # $end_pars so that only that many arguments are consumed, leaving the rest
    # for the surrounding expression.
    # e.g., `is _and 0, '0', 'str'` with _and($) -> `is(_and(0), '0', 'str')`
    # _proto_max_args returns undef for built-in prototypes (no min_params set),
    # so this only fires for user-defined subs with old-style prototypes.
    if ($self->has_environment) {
      my $proto = $self->environment->get_prototype($sub_name);
      my $max_args = $self->_proto_max_args($proto);
      if (defined $max_args) {
        if ($max_args == 0) {
          $end_pars = $i;
        } else {
          my $comma_count = 0;
          for my $j ($i + 1 .. $end_pars) {
            my $tok = $e->[$j];
            if (ref($tok) eq 'PPI::Token::Operator' && $tok->content() eq ',') {
              $comma_count++;
              if ($comma_count == $max_args) {
                $end_pars = $j - 1;
                last;
              }
            }
          }
        }
      }
    }

    # (The strictly-1-arg PCL_TERM_DIFF probe that used to sit here is gone
    # with the flip above — like the named-unary one, it can no longer
    # report anything about the walker: its answer IS $end_pars.  Both
    # operand sites are now on the walker; `_tok_run_desc` stays as the
    # shared describe-a-token-run helper for the next site's measurement.)

    # - - - Special handling for print/say with filehandle:
    # print FILEHANDLE LIST  (no comma between filehandle and list)
    # print $fh LIST         (variable filehandle)
    my $filehandle_id;
    if (($sub_name eq 'print' || $sub_name eq 'say' || $sub_name eq 'printf') && $i + 1 <= $end_pars) {
      my $maybe_fh = $e->[$i + 1];
      my $is_fh = 0;

      # Track filehandle expression end position (for multi-token expressions)
      my $fh_end = $i + 1;  # Start at first token after print/say

      # Check for uppercase bareword (STDERR, STDOUT, FH, etc.) or a
      # lower/mixed-case bareword already registered as a filehandle via
      # open(foo, ...) — Perl allows `print foo LIST` for any-case handles.
      if ($self->is_word($maybe_fh)) {
        my $fh_name = $maybe_fh->content;
        # A word this document declared as a zero-arg sub — `use constant FOO
        # => …`, `sub FOO () {…}` — is a TERM, and perl reads it as one:
        # `print FOO . "b"`, `print FOO - 1`, `print FOO x 3` all print the
        # constant's value combined with the operand, while `print STDOUT -1`
        # prints -1 to STDOUT.  The discriminator is the WORD (declared or
        # not), not what follows it (probed s406, task #361).  PCL took every
        # ALL-CAPS bareword as a handle, so those three statements were DROPPED
        # whole ("Fell through. Missing case: []") — the operator had no left
        # operand once the word was pruned as a filehandle.  A name that IS a
        # registered filehandle stays one: `open(FOO, …)` wins over a same-named
        # constant, because that is the only reading that can be intended.
        # A package-QUALIFIED spelling is the same handle, so the ALL-CAPS
        # shape is asked of the NAME, not of the qualifier (#491): perl reads
        # `print main::STDOUT "a"` and `print Foo::H1 "x"` as handles, and
        # PCL read them as CALLS to undefined subs.  The lower-case negative
        # is unchanged and is perl's own: `sub main::f {…}; print main::f "a"`
        # CALLS f (probed), because `f` fails this test either way.
        # ONE question, Pl::Environment::print_slot_handle -- the repair of a
        # `/` after the word (Parser2::_repair_word_match) asks it too (#5231).
        my $slot_fh = $self->has_environment
          ? $self->environment->print_slot_handle($fh_name, sub { $self->_is_zero_arg_func($fh_name) })
          : Pl::Environment::fh_bareword_shape($fh_name);
        if ($slot_fh) {
          # Not a filehandle if followed by -> (class method call: Foo->bar())
          my $after_fh = $e->[$fh_end + 1];
          # A comma/fat-comma right after the bareword means it is a LIST
          # element, not a filehandle: `print FOO, $x` (FOO is a constant/
          # string).  The filehandle form has NO separator between the handle
          # and the list (`print FH LIST`).
          my $after_op = $after_fh ? $self->is_token_operator($after_fh) : undef;
          my $blocks_fh = $after_fh
              && ($self->is_arrow_op($after_fh)
                  || (defined($after_op) && ($after_op eq ',' || $after_op eq '=>')));
          $is_fh = 1 unless $blocks_fh;
        }
      }
      # Check for block filehandle syntax: print {$expr} LIST
      elsif (ref($maybe_fh) eq 'PPI::Structure::Block') {
        $is_fh = 1;
        # Block is always a filehandle - contents will be parsed below
      }
      # Check for variable filehandle: print $scalar TERM
      # Only SIMPLE scalars can be filehandles (not $hash{key}, $arr[0])
      # Complex expressions need block form: print {$expr} LIST
      elsif ($self->_is_scalar_fh_token($maybe_fh)) {
        if ($fh_end + 1 <= $end_pars) {
          my $after = $e->[$fh_end + 1];
          $is_fh = $self->_is_print_term_start($after);
        }
        # Nothing follows → it's an argument, not a filehandle
      }

      # #2920: after a bareword HANDLE a TERM is expected, so `*` there starts
      # a GLOB, never a multiplication -- `print STDERR * 2, "\n"` prints
      # *main::2 to STDERR, and an unknown `FOO` is the never-opened handle
      # (perl prints nothing and goes on).  PPI lexes the digit / bareword
      # name apart from its `*` (Operator + Number/Word), which the list below
      # had no case for, so the whole statement was DROPPED.  The pair becomes
      # the one glob Symbol `*NAME` (the spelling PPI gives `*FOO` with no
      # space, which already lowers).  NOT for a word this file declares as a
      # sub: perl CALLS it there (`sub FOO {3} print FOO *2` is FOO(*2)), and
      # the handle reading would turn a loud drop into a silent wrong (#3182).
      if ($is_fh && $self->is_word($maybe_fh) && $fh_end + 2 <= $end_pars
          && $self->_bareword_callable_here($maybe_fh->content, $maybe_fh) ne 'yes') {
        my ($star, $nm) = @$e[$fh_end + 1, $fh_end + 2];
        if (ref($star) eq 'PPI::Token::Operator' && $star->content eq '*'
            && ((ref($nm) eq 'PPI::Token::Number' && $nm->content =~ /\A[0-9]+\z/)
                || (ref($nm) eq 'PPI::Token::Word' && $nm->content =~ /\A\w+(?:::\w+)*\z/))) {
          splice @$e, $fh_end + 1, 2, PPI::Token::Symbol->new('*' . $nm->content);
          $end_pars--;
        }
      }

      if ($is_fh) {
        my($fh_node, $fh_id) = $self->make_node_insert('filehandle');

        # Handle block syntax: parse block contents
        if (ref($maybe_fh) eq 'PPI::Structure::Block') {
          my @block_children = $maybe_fh->children();
          # Filter to just the expression (skip whitespace)
          @block_children = grep { ref($_) !~ /Whitespace/ } @block_children;
          # Unwrap PPI::Statement if present
          if (@block_children == 1 && ref($block_children[0]) eq 'PPI::Statement') {
            my @stmt_children = $block_children[0]->children();
            @stmt_children = grep { ref($_) !~ /Whitespace/ } @stmt_children;
            @block_children = @stmt_children if @stmt_children;
          }
          # Check if single bareword is a known filehandle
          if (@block_children == 1 && $self->is_word($block_children[0])) {
            my $name = $block_children[0]->content;
            if ($self->has_environment && $self->environment->is_filehandle($name)) {
              # Known filehandle - treat as bareword (don't parse as funcall)
              my $fh_name_id = $self->make_node($block_children[0]);
              $self->add_child_to_node($fh_id, $fh_name_id);
            } else {
              # Not a known filehandle - parse it (might be a sub call)
              my $fh_expr_id = $self->parse(\@block_children);
              $self->add_child_to_node($fh_id, $fh_expr_id);
            }
          } elsif (@block_children) {
            # Complex expression - parse it
            my $fh_expr_id = $self->parse(\@block_children);
            $self->add_child_to_node($fh_id, $fh_expr_id);
          }
        }
        # Handle simple variable or bareword: just make node from token
        else {
          my $fh_name_id = $self->make_node($maybe_fh);
          $self->add_child_to_node($fh_id, $fh_name_id);
        }

        $filehandle_id = $fh_id;
        # Remove the filehandle token from expression list
        splice @$e, $i + 1, 1;
        $end_pars -= 1;
        # `say FH LIST` where `say` is the USER's sub (no `say` feature here)
        # is perl's indirect object syntax, FH->say(LIST) -- IO::Handle::say,
        # which IS the builtin: print LIST and a newline to FH (#4703).  The
        # head names the builtin unconditionally, as `CORE::say` does.
        $now->{_core_qualified} = 1
          if $sub_name eq 'say' && $self->_gated_sub_here('say', $now);
      }
    }

    # - - - Special handling for split with regex pattern:
    # split /pattern/, LIST - the regex should not be wrapped with $_ =~
    if ($sub_name eq 'split' && $i + 1 <= $end_pars) {
      my $maybe_regex = $e->[$i + 1];
      # Direct regex: split /pattern/
      if (ref($maybe_regex) =~ /^PPI::Token::Regexp/) {
        $maybe_regex->{_has_match_context} = 1;
      }
      # Regex in parentheses: split(/pattern/)
      elsif (ref($maybe_regex) eq 'PPI::Structure::List') {
        # Look inside the list for the regex
        my @list_children = $maybe_regex->children();
        for my $child (@list_children) {
          # May be wrapped in PPI::Statement::Expression
          my @check = ref($child) eq 'PPI::Statement::Expression'
                    ? $child->children() : ($child);
          for my $item (@check) {
            if (ref($item) =~ /^PPI::Token::Regexp/) {
              $item->{_has_match_context} = 1;
              last;
            }
          }
        }
      }
    }

    # If no parameters would be consumed and the word is not a known function,
    # treat it as a bareword string literal instead of a zero-arg function call.
    # This handles e.g. parse([!, Bare]) where Bare is the operand of !, not a func,
    # and also the RHS of binary ops: "a .. c" — c after .. is also a bareword.
    # Decision: use strict_subs pragma to gate. Without strict, unknown standalone
    # words in operator context are strings. With strict, leave as funcall (may
    # fail at runtime, which is correct Perl behavior for typo'd sub names).
    if ($end_pars < $i + 1) {
      my $callable_fb = $self->_bareword_callable_here($sub_name, $now);
      # ALL-CAPS words are filehandles/constants — leave as funcalls.  ASCII
      # only; all_caps_call_guess's header says why (#820).  (A `no` verdict
      # in `no strict subs` code reaches the image instead, below: #6148.)
      # The guess is over once the word carries a mark (`- ALL`, the operand
      # parsed again on its own: _negated_bareword_token).
      my $is_all_caps_fb = !$now->{_bareword_runtime}
                           && _all_caps_guess_here($sub_name, $callable_fb);
      unless ($callable_fb eq 'yes' || $is_all_caps_fb) {
        my $prev_is_unary     = 0;
        my $prev_is_value_op  = 0;
        my $prev_is_separator = 0;
        my $prev_unary_op     = '';
        if ($i > 0) {
          my $prev_tok = $e->[$i - 1];
          my $prev_op  = $self->is_token_operator($prev_tok);
          if (defined $prev_op) {
            my %unary_ops = map { $_ => 1 } ('+', '-', '!', '~', '\\', 'not');
            if    ($unary_ops{$prev_op})                 { $prev_is_unary = 1; $prev_unary_op = $prev_op }
            elsif ($prev_op eq ',' || $prev_op eq '=>')  { $prev_is_separator = 1 }
            else                                         { $prev_is_value_op  = 1 }
          }
        }
        # In strict-subs mode: only unary context and already-flagged words → string.
        # In no-strict mode: any OPERATOR context → string, SEPARATORS INCLUDED.
        # Separators used to be excluded, on the grounds that a bareword after
        # `,` could be a class name or a sub call — but a name that is not
        # callable here and takes no arguments is neither: `print "x=", nosuch;`
        # fell through to a funcall and crashed at load with an undefined
        # function, where perl prints "nosuch" (probed, task #266).
        # NOT widened on 'no': the no-previous-token case ($i == 0).  A word
        # that starts its own run is `next;`, a `goto LABEL` operand, or a sub
        # this compiler cannot see (defined in a `require`d file, imported by a
        # `:DEFAULT` tag).  PCL's compile-time name knowledge is incomplete, so
        # an ABSENCE of knowledge keeps answering CALL there — measured:
        # widening that far turned `next`, `goto again` and File::Spec's
        # `curdir` into strings.  'not-yet' is different: the file declares the
        # name BELOW, so perl provably does not know it here either, and the
        # string reading holds with no previous token at all.
        my $strict_subs = $self->_strict_subs_here($now);
        # "Already decided" means EITHER marking — the token may carry
        # `_bareword_runtime` from the binary-only-operator branch above, and
        # reading only `_bareword_string` here let the same word be marked
        # there and then built into a funcall here (#1996).
        my $already = $now->{_bareword_string} || $now->{_bareword_runtime};
        # A PACKAGE-QUALIFIED name the compiler cannot place, with nothing
        # after it (`my $y = Foo::nob;`, `return Foo::nob`), is the string
        # perl reads (#4762) -- at ANY position, the no-previous-token case
        # included: the absence-of-knowledge worry above is about UNQUALIFIED
        # words, and a qualified 'no' is asked of the IMAGE anyway
        # (`_mark_unplaceable_bareword` -> `p-bareword-value`: a sub that
        # exists at run time, imported past the export scan, is still CALLED).
        # A word the source follows with `->` or `=>` is a class invocant / a
        # quoted key, decided by the method-call and pair machinery from the
        # SAME token when it reaches this branch alone (the invocant parse).
        my $src_next = ref($now) && $now->can('snext_sibling') ? $now->snext_sibling : undef;
        my $src_next_op = ($src_next && $src_next->isa('PPI::Token::Operator'))
                          ? $src_next->content : '';
        my $qualified_unknown = $callable_fb eq 'no'
            && $sub_name =~ /::[^\W\d]\w*\z/
            && $src_next_op ne '->' && $src_next_op ne '=>';
        my $is_op_context = $strict_subs
            ? ($prev_is_unary || $already)
            : ($prev_is_unary || $prev_is_value_op || $prev_is_separator
               || $callable_fb eq 'not-yet' || $already || $qualified_unknown);
        if ($is_op_context) {
          # STRICT SUBS: perl refuses a bareword after `+ ! ~ \ not` unless a
          # sub of that name exists (only `-WORD` is its own string), so a
          # program that compiles CALLS it.  This compiler cannot always see
          # the sub -- one an import installs through a glob (a HashBase-style
          # `_IS_CANON', read as `$self->{+_IS_CANON}') -- so the IMAGE is
          # asked (p-bareword-value: the call when the sub exists, else the
          # text).  A fresh token carries the mark (see the arm above).
          # s545b, #5881 (Test2::API::Context's release).
          if ($strict_subs && $prev_is_unary && $prev_unary_op ne '-'
              && $callable_fb eq 'no' && !$already) {
            my $w = PPI::Token::Word->new($now->content);
            $w->{_bareword_runtime} = 1;
            $e->[$i] = $w;
            next;
          }
          $self->_mark_unplaceable_bareword($now, $sub_name, $callable_fb);
          next;
        }
      }
      # Still here, the word would be built into a CALL: a sub known here
      # (`yes`), or a name nothing here can place (`no`) that the two
      # absence-of-knowledge guesses above keep a call -- an ALL-CAPS word,
      # or one with no operator before it (`my $y = Foo;`, `use M Pronk;`,
      # the sole argument `foo(n)` of #2664 / `(n)` of #1594).  In `no strict
      # subs` code a `no` word is asked of the IMAGE instead (#6148).
      if ($callable_fb eq 'no' && $self->_image_answers_bareword($now)) {
        $e->[$i] = _image_bareword_token($now);
        next;
      }
    }

    # Everything to the right of the Expr seems to be parameter(s).
    # #4793: THIS is where a paren-less word is GIVEN arguments -- the
    # detector table's site of a name the prototype lookup did not know says
    # so (`unknown-args`), so a `()` sub installed at BEGIN time under it is
    # reported: perl reads that call with no argument.  A term stays
    # `unknown` (the harmless class).
    $self->environment->detect_note_args($sub_name)
      if $end_pars >= $i + 1 && $self->has_environment;
    my($top_node, $top_id) = $self->make_node_insert('funcall');
    my $c_ids   = $self->_argument_run_ids($now, [@$e[$i + 1 .. $end_pars]]);
    # A Word THIS parse builds into a call is no unplaceable bareword: a mark
    # an EARLIER parse of the same statement left on the shared token (its
    # verdict `no`, this one's `yes` -- a BEGIN-time `*Foo::hello = sub {...}`
    # registered in between) made the call's HEAD the leaf form, emitted as
    # `(|(p-bareword-value "Foo|::|pl-hello")|)`, an undefined function
    # (s537a; `my $x = Foo::hello` in a sub on main, `::hello;` with #4762).
    delete @{ $e->[$i] }{qw(_bareword_runtime _bareword_string)}
      if ref($e->[$i]) eq 'PPI::Token::Word';
    my $node_id = $self->make_node($e->[$i]);

    # - - - Post-process for * (filehandle) prototype:
    # A bareword in a `*` slot is a HANDLE NAME, not a call.  It reaches here
    # in one of two shapes — a zero-param funcall (the usual classification of
    # an unplaceable bareword) or a plain Word (when the name is already a
    # REGISTERED handle, which `handle_subcalls` leaves alone) — and both are
    # the same fact, so both are read here.
    $self->_read_star_slot_bareword($sub_name, $c_ids)
      if @$c_ids && $self->has_environment;

    $self->add_child_to_node($top_id, $node_id);
    # Add filehandle as first parameter if present
    # Note: use 'defined' because ID 0 is valid but falsy
    if (defined $filehandle_id) {
      $self->add_child_to_node($top_id, $filehandle_id);
    }
    for my $c_id (@$c_ids) {
      $self->add_child_to_node($top_id, $c_id);
    }

    # Add implicit $_ if function defaults to it (split's " ", $_ included)
    $self->add_implicit_default_param($sub_name, $top_id);
    $self->collapse_extra_unary_params($sub_name, $top_id);

    $e->[$i]    = $top_node; # $self->make_subtree_item($node_id, 'funcall');

    splice @$e, $i+1, $end_pars-$i; # Should be correct, right? :-)
  }

  say "handle_subcalls: End"        if 8 & DEBUG;
}


# Add implicit $_ or @_ parameter to functions that default to it
# Call this after creating a funcall node
# Is the funcall NODE_ID of the feature-gated keyword NAME a call of the
# USER'S sub here (#4603)?  The one answer (Pl::Parser::gated_keyword_at), read
# at the call's head token; `CORE::NAME` (the _core_qualified mark) is the
# keyword always.
sub _gated_keyword_is_sub {
  my ($self, $name, $node_id) = @_;
  return 0 if !defined Pl::PExpr::Config::keyword_feature($name);
  my $kids = $self->get_node_children($node_id) || [];
  my $tok = @$kids ? $self->get_a_node($kids->[0]) : undef;
  return $self->_gated_sub_here($name, $tok);
}

# The same answer asked of the call's head TOKEN, for the parse sites that run
# before the funcall node exists (#4703): the operand grammar of a paren-less
# call (is_named_unary, no_params_of_sub), an argument's context
# (child_context) and the print-family handle slot.  A feature-gated keyword
# that is the user's sub HERE parses as that sub -- a list operator, or what
# its own prototype record says -- never with the builtin's facts.  0 for
# every name that is not a feature-gated keyword (one cached hash lookup).
sub _gated_sub_here {
  my ($self, $name, $tok) = @_;
  my $feature = Pl::PExpr::Config::keyword_feature($name) // return 0;
  return 0 if ref($tok) && $tok->{_core_qualified};
  require Pl::Parser;   # at run time: a compile-time `use` is circular, and a
                        # caller may have loaded PExpr alone (s438f)
  return Pl::Parser::gated_keyword_at(
           $self->has_parser ? $self->parser->lex_home : undef,
           $self->has_environment ? $self->environment : undef,
           $tok, $feature, $name) ? 0 : 1;
}

sub add_implicit_default_param {
  my $self      = shift;
  my $func_name = shift;
  my $node_id   = shift;

  return unless defined $func_name;

  # A DECLARED sub whose prototype has a `_` slot (#260; perlsub: "if this
  # argument is not provided, $_ will be used instead") -- the builtin
  # family's `$_` default below, asked of the sub's own record at the same
  # four call sites.  perl (op.c, ck_entersub_args_proto) adds `$_` when the
  # supplied arguments are used up and the NEXT prototype character is `_`:
  # so only a `_` before any `;` defaults, and only when the call supplies
  # exactly the slots before it.  `&NAME(...)` and `&NAME` never get here
  # (the prototype is not asked).
  if ($func_name !~ /^CORE::/
      && defined(my $proto = $self->_proto_with_underscore($func_name))) {
    my $given = scalar(@{ $self->get_node_children($node_id) }) - 1;
    $self->add_child_to_node($node_id,
      $self->make_node(PPI::Token::Symbol->new('$_')))
      if _proto_next_is_underscore($proto, $given);
    return;
  }

  # CORE::foo explicitly names the builtin (bypassing any override), so it must
  # inherit the builtin's param spec — e.g. CORE::shift()/CORE::pop() default to
  # @_ just like shift/pop.  Strip the prefix for the spec lookup.
  $func_name =~ s/^CORE:://;

  my $param_spec = $self->known_no_of_params->{$func_name};
  return unless defined $param_spec;
  # A feature-gated keyword (`fc`, `say`) where it is NOT one is the user's
  # sub, which takes no implicit operand (#4603, Pl::Parser::gated_keyword_at).
  return if $self->_gated_keyword_is_sub($func_name, $node_id);

  # split's defaults are its OWN, not `$_` in the first slot: a bare `split`
  # is `split ' ', $_` and `split /PAT/` is `split /PAT/, $_` (perlfunc).  This
  # is the ONE owner for every path that builds a split call (#5513: `map
  # split, LIST` came through the zero-argument path below the operator test
  # and got `(split $_)` -- the pattern slot filled, no string -- a raw
  # arity condition at run time; the two argument-list paths each carried a
  # copy of this rule).
  if ($func_name eq 'split') {
    my $given = scalar(@{ $self->get_node_children($node_id) }) - 1;
    $self->add_child_to_node($node_id,
      $self->make_node(PPI::Token::Quote::Double->new('" "'))) if $given == 0;
    $self->add_child_to_node($node_id,
      $self->make_node(PPI::Token::Symbol->new('$_'))) if $given <= 1;
    return;
  }

  # Check if function uses $_ as default (-2) or @_ as default (-3)
  my @specs = ref($param_spec) eq 'ARRAY' ? @$param_spec : ($param_spec);
  my $has_scalar_default = grep { $_ == -2 } @specs;
  my $has_array_default  = grep { $_ == -3 } @specs;

  return unless $has_scalar_default || $has_array_default;

  # Check how many parameters the funcall currently has
  my $children = $self->get_node_children($node_id);
  # First child is the function name, rest are parameters
  my $param_count = scalar(@$children) - 1;

  # If no parameters provided, add implicit $_ or @_/@ARGV
  if ($param_count == 0) {
    my $default_var;
    if ($has_array_default) {
      # @_ in subs, @ARGV in main
      my $in_sub = $self->has_environment && $self->environment->in_subroutine > 0;
      if ($in_sub) {
        $default_var = '@_';
        say "add_implicit_default_param: Adding \@_ to $func_name (in sub)" if 8 & DEBUG;
      } else {
        $default_var = '@ARGV';
        say "add_implicit_default_param: Adding \@ARGV to $func_name (at top level)" if 8 & DEBUG;
      }
    } else {
      $default_var = '$_';
      say "add_implicit_default_param: Adding \$_ to $func_name" if 8 & DEBUG;
    }

    # Create default variable token and node
    my $var_token = PPI::Token::Symbol->new($default_var);
    my $var_id = $self->make_node($var_token);
    $self->add_child_to_node($node_id, $var_id);
  }
}

# THE MIRROR of add_implicit_default_param, called from the same four sites:
# too FEW parameters get the `$_` default above; too MANY are the COMMA
# OPERATOR (task #1393, s473h).
#
# `eval (1,2,3)` is VALID perl and answers 3 — a builtin whose whole param
# spec is the named-unary one (0 / 1 / "$_ default") reads a parenthesised
# list as ONE comma EXPRESSION, whose value is its last operand and whose
# earlier operands are still evaluated.  PCL split it into three ARGUMENTS, so
# `p-eval`'s `lex-alist` parameter received the number 2 and the run died with
# an SBCL type error.
#
# The collapse REUSES the node type the doubly-parenthesised spelling
# `eval((1,2,3))` already produces — `progn` — so there is one comma-group
# lowering rather than two (rule 11), and the no-paren spelling `eval 1,2,3`
# (perl: 1, the list operator's first element) is untouched because its extra
# terms never became this funcall's children.
#
# perl REFUSES the same shape for most members of the family (`length("a","b")`
# is "Too many arguments for length"), which is INVALID input PCL does not have
# to reject (CLAUDE.md rule 9); answering perl's comma-operator value there is
# strictly better than the SBCL arity crash it replaces.
sub collapse_extra_unary_params {
  my $self      = shift;
  my $func_name = shift;
  my $node_id   = shift;

  return unless defined $func_name;
  $func_name =~ s/^CORE:://;

  my $param_spec = $self->known_no_of_params->{$func_name};
  return unless defined $param_spec;
  # The user's sub where a feature-gated keyword is none (#4703) keeps every
  # argument it was given.
  return if $self->_gated_keyword_is_sub($func_name, $node_id);
  my @specs = ref($param_spec) eq 'ARRAY' ? @$param_spec : ($param_spec);
  # The named-unary spec and nothing else: 0 args, 1 arg, or "$_ by default".
  # A list operator (-1), a "@_ default" (-3) or a "1 before a list" (-12)
  # legitimately has many children and must not be touched.
  return if grep { $_ != 0 && $_ != 1 && $_ != -2 } @specs;
  return unless grep { $_ == 1 } @specs;

  my $kids = $self->node_tree->children_ids($node_id);
  return unless @$kids > 2;            # [name, param] is already one argument

  my (undef, $group_id) = $self->make_node_insert('progn');
  $self->add_child_to_node($group_id, $_) for @$kids[1 .. $#$kids];
  splice @$kids, 1, scalar(@$kids) - 1, $group_id;
}

# Return the maximum fixed number of arguments for a user-defined old-style
# prototype, or undef if:
#  - no prototype / not is_proto
#  - no min_params key (built-in prototypes from _builtin_prototypes lack this)
#  - prototype has @ or % or * param (unbounded / filehandle)
sub _proto_max_args {
  my ($self, $proto) = @_;
  return undef unless $proto && $proto->{is_proto};
  return undef unless defined $proto->{min_params};  # built-ins have no min_params
  my $params = $proto->{params} // [];
  for my $p (@$params) {
    my $pt = $p->{proto_type} // '';
    return undef if $pt eq '@' || $pt eq '%' || $pt eq '*';
  }
  return scalar(@$params);
}


# Find the matching : for a ? at given position
# Handles nested ternaries by counting ? and : depth
sub find_matching_colon {
  my $self      = shift;
  my $e         = shift;
  my $start_pos = shift;

  my $depth     = 1;  # We're looking for the : that matches our ?

  for(my $i = $start_pos; $i < scalar(@$e); $i++) {
    next unless $self->is_token_operator($e->[$i]);
    my $op = $e->[$i]->content;

    if ($op eq '?') {
      $depth++;
    } elsif ($op eq ':') {
      $depth--;
      return $i if $depth == 0;
    }
  }

  return undef;  # No matching : found
}


# Should handle Perl std ones and prototype declared ones.

# Note that if declares parameters like a '&', expects code block or
# ref to a sub. So not the start of a hash. XXXXX This must change how
# parameters are handled above!
# The parser's ONE question about a name: how does a call to it PARSE?  The
# answer is in known_no_of_params' convention (0 = a term that takes no
# arguments, 1 = named unary, [0, 1] = named unary with an optional operand,
# -1 = list operator, -2/-3 = builtin $_/@_ defaults).  A DECLARED sub —
# prototype, signature, plain, `use constant` — answers from its record via
# _proto_parse_spec; the environment's builtin records carry no min_params
# and Config's table stays authoritative for those and for undeclared names.
# It used to return a declared sub's min_params, an ARITY fact — and the
# callers read 0 as "takes no arguments", so `(%)`, `(@)`, `(;$)`, `(;$;)`
# subs and all-defaulted signatures were called with ZERO arguments and the
# statement fell through and was dropped (task #259, t/comp/proto.t ×3).
#
# TOK (optional), the head token: a feature-gated keyword that is the user's
# sub there and has no record of its own is a LIST operator, never the
# builtin's row (#4703).
sub no_params_of_sub {
  my $self = shift;
  my $name = shift;
  my $tok  = shift;

  if ($self->has_environment) {
    my $rec = $self->environment->get_prototype($name);
    return $self->_proto_parse_spec($rec)
      if $rec && defined $rec->{min_params};
  }
  return -1 if $self->_gated_sub_here($name, $tok);

  return $self->known_no_of_params->{$name} // -1;
}

# perl decides how a declared sub's call parses from its PROTOTYPE alone
# (toke.c, just_a_word): an empty prototype makes a TERM that never takes
# arguments; a prototype that is, after its leading `;`s, exactly one of
# `$` `_` `*` `+` or one `\X` / `\[…]` group makes a NAMED UNARY operator
# (optional operand when a `;` led); everything else — `($$)`, `(@)`, `(%)`,
# `(&@)`, and `($;)` / `(;$;)`, whose TRAILING `;` keeps them list
# operators — is a LIST operator.  A signature is not a prototype and does
# not affect parsing; a plain sub is a list operator.  The `()` shape arrives
# as is_proto 0 / min_params 0 / no params (parse_prototype_or_signature's
# empty case, `use constant`'s registration) as well as is_proto 1 / '' —
# both are the term.  This is THE one reading of a prototype's shape for the
# parser; arity (min_params, _proto_max_args) is a different fact.
sub _proto_parse_spec {
  my ($self, $rec) = @_;
  if (!$rec->{is_proto}) {
    return (($rec->{min_params} // -1) == 0 && !@{ $rec->{params} // [] })
      ? 0 : -1;
  }
  my $ps = $rec->{proto_string} // '';
  $ps =~ s/\s+//g;
  return 0 if $ps eq '';
  my $optional = ($ps =~ s/\A;+//) ? 1 : 0;
  return -1 if $ps !~ /\A(?:[\$_*+]|\\(?:[\$\@\%\&*]|\[[^\]]*\]))\z/;
  return $optional ? [0, 1] : 1;
}

# The prototype string (blanks removed) of a DECLARED sub whose prototype has
# a `_`, or undef -- the record add_implicit_default_param asks (#260).  The
# same record no_params_of_sub reads: the one in force at this point.
sub _proto_with_underscore {
  my ($self, $name) = @_;
  return undef if !$self->has_environment;
  my $env = $self->environment;
  # The registered record first, which the detector does not count as a call
  # site: only a `_` prototype makes this question part of the parse, so only
  # then is the site's answer asked (and recorded).
  my $raw = $env->raw_prototype($name);
  return undef if ref($raw) ne 'HASH' || !$raw->{is_proto}
               || index($raw->{proto_string} // '', '_') < 0;
  my $rec = $env->get_prototype($name);
  return undef if !$rec || !$rec->{is_proto};
  (my $ps = $rec->{proto_string} // '') =~ s/\s+//g;
  return index($ps, '_') >= 0 ? $ps : undef;
}

# perl's own walk (op.c, ck_entersub_args_proto): each supplied argument skips
# the `;`s before it and takes one slot (`\[...]` and `\X` are one); when the
# arguments are used up and the NEXT character is `_`, `$_` is passed for it.
# So `(_)` defaults with no argument, `($_)` with one, `($;$_)` with two, and
# `($;_)` never (after one argument the next character is the `;`).
sub _proto_next_is_underscore {
  my ($ps, $given) = @_;
  for (1 .. $given) {
    $ps =~ s/\A;+//;
    return 0 if $ps eq '';
    $ps =~ s/\A(?:\\\[[^\]]*\]|\\.|.)//s;
  }
  return substr($ps, 0, 1) eq '_' ? 1 : 0;
}



sub op_info {
  my $self      = shift;
  my $op        = shift;

  my $name      = $self->is_token_operator($op) // '';

  # Cast tokens (deref: $$ref, @$ref, %$ref, &$ref, *$ref) are always
  # unary prefix operators with high precedence. Handle them specially
  # to avoid conflict with binary * (multiplication) in precedences hash.
  if (ref($op) eq 'PPI::Token::Cast') {
    return { assoc => 'r', no => 1, prec => 90 };
  }

  my $operands  = $self->precedences();

  # Exact match first: filetest operators are case-SENSITIVE (-M/-A have no
  # lowercase twin, and -C/-T/-S/... only worked because the lc lookup hit
  # the OTHER filetest's identical prec-52 entry).  lc stays as the fallback
  # for whatever case-insensitive word-operator lookups relied on it.
  return $operands->{$name} // $operands->{lc $name};
}

# After "print $var TOKEN", determine if TOKEN starts a new term
# (making $var a filehandle) or is an operator (making $var an argument).
# Filetest operators (-e, -f, -d, …) default their operand to $_ when no term
# follows: `grep { -e } @files`, `print -e ? ...`, bare `-e`.  Perl treats them
# like the named-unary functions that default to $_ (uc/lc/length/…); the only
# difference is PPI tokenises them as Operators, not Words, so the normal
# default-$_ machinery (the [1,-2] spec) never sees them.  Insert an explicit
# `$_` token after such a bare filetest so both the single-element and the
# operator-precedence parse paths handle it uniformly with no special-casing.
# Perl's `Bareword::` form: a bareword ENDING in :: evaluates to the package
# name as a string ("Foo::" eq "Foo", "Foo::Bar::" eq "Foo::Bar") — used as
# `tie $x, Pkg::` or `Pkg::->method` to name a class unambiguously.  Left
# alone, handle_subcalls turns the Word into an (undefined) function call
# pl-Foo::.  Replace it with the string literal up front; a method call on
# the string ("Foo"->method) is exactly perl's semantics for `Foo::->method`.
sub _stringify_trailing_colon_package {
  my ($self, $e) = @_;
  for (my $i = 0; $i < scalar(@$e); $i++) {
    my $tok = $e->[$i];
    next unless ref($tok) eq 'PPI::Token::Word'
             && $tok->content =~ /^(\w+(?:::\w+)*)::$/;
    my $name = $1;
    # Statement heads (sub/package Foo::) never parse through here, but a
    # quoted class after them would be nonsense — guard anyway.
    my $prev = $i > 0 ? $e->[$i - 1] : undef;
    next if defined $prev && ref($prev) eq 'PPI::Token::Word'
         && $prev->content =~ /^(?:sub|package)$/;
    my $str = PPI::Token::Quote::Single->new("'$name'");
    $str->{_colon_class} = $name;     # `meth Foo:: LIST' (_class_slot_word)
    splice @$e, $i, 1, $str;
  }
}

# The Word that names the class in the slot after a method word: the token
# itself, or the name of a `Foo::' that _stringify_trailing_colon_package made
# a string; undef for anything else.
sub _class_slot_word {
  my ($tok) = @_;
  return $tok if ref($tok) eq 'PPI::Token::Word';
  return undef if ref($tok) ne 'PPI::Token::Quote::Single' || !defined $tok->{_colon_class};
  return PPI::Token::Word->new($tok->{_colon_class});
}

# `@{+}` / `${!}` / `%{+}` — perl's BRACE spelling of a PUNCTUATION variable.
# `${ NAME }` accepts a punctuation name as readily as an identifier, so `@{+}`
# is the match-end array `@+` and `${!}` is `$!` — a variable, not a
# dereference of anything.
#
# ONE decision function, asked by both consumers (rule 11): the token-level
# fold below, and Pl::PExpr::StringInterpolation's `@{…}` scanner, which only
# ever holds the brace TEXT.  Returns the variable's ordinary spelling, or
# undef when the content is not a single punctuation character.
sub braced_punct_magic_name {
  my ($sigil, $inner) = @_;
  return undef unless defined $inner && $inner =~ /\A\s*([^\w\s])\s*\z/;
  return $sigil . $1;
}

# The token-level half.  PPI produces a single Token::Magic for the identifier
# and CARET spellings (`${^CAPTURE}`), but for the punctuation ones it produces
# Cast + Structure::Block holding a lone Operator, because `+` is an operator
# everywhere else it appears.
#
# A deref block holding exactly ONE Operator token can never be an expression —
# `+` alone is not one — so the reading is unambiguous and this is a pure
# re-tokenization: fold the pair into the Magic token PPI itself makes for the
# bare spelling.  ONE pre-pass, so both consumers see an ordinary magic
# variable (rule 11): the term machinery below, and the INTERPOLATION path,
# which compiles a reference's source text back through this same parser.
#
# Before this, `@{+}` in code silently produced an EMPTY list, and inside a
# regex it died in ExprToCL::_interp_ref_form ("cannot compile interpolated
# regex reference '@{+}'") — which was re/pat_rt_report.t's whole file, 2513
# rows held hostage by four assertions that spell @+ and @- that way (#314).
# STAYS after s527d: PCL's PPI (group AF) folds a braced name that is in
# its %MAGIC into one Magic token (read by Pl::Parser::_canonical_spaced_symbols),
# but not the others -- `%{^}` still arrives as Cast + Block (deleting this
# dropped Pl/t/punct-array-glob-01.t's `%{^}` rows).
sub _fold_braced_punct_magic {
  my ($self, $e) = @_;
  for (my $i = 0; $i + 1 < scalar(@$e); $i++) {
    my $cast = $e->[$i];
    next unless ref($cast) eq 'PPI::Token::Cast'
             && $cast->content =~ /^[\$\@\%]$/;
    my $blk = $e->[$i + 1];
    next unless ref($blk) eq 'PPI::Structure::Block' && $blk->start eq '{';
    my @inner = grep { !$_->isa('PPI::Token::Whitespace') }
                map  { $_->isa('PPI::Statement') ? $_->schildren : $_ } $blk->children;
    next unless @inner == 1 && ref($inner[0]) eq 'PPI::Token::Operator';
    my $name = braced_punct_magic_name($cast->content, $inner[0]->content)
      or next;
    splice @$e, $i, 2, PPI::Token::Magic->new($name);
  }
}

# `$#-` / `$#+` — the last index of the magic arrays @- and @+.  PPI lexes
# `$#foo` as a Token::ArrayIndex but these two as a single Token::Magic, so
# they never reached the `$#…` machinery: the leaf emitter had no case and they
# came out as the literal CL symbols `|$#-|` / `|$#+|`, unbound at load.  That
# is what re/pat_rt_report.t died on the moment the @{+} fold let it start
# (#314).  Retag to the ArrayIndex token the ordinary path already lowers —
# `(p-array-last-index @-)` — so there is no new emission case (rule 11).
sub _retag_magic_array_index {
  my ($self, $e) = @_;
  for (my $i = 0; $i < scalar(@$e); $i++) {
    my $tok = $e->[$i];
    next unless ref($tok) eq 'PPI::Token::Magic'
             && $tok->content =~ /^\$#[-+]$/;   # @- and @+ are the only magic ARRAYS
    $e->[$i] = PPI::Token::ArrayIndex->new($tok->content);
  }
}

sub _default_filetest_operand {
  my ($self, $e) = @_;
  for (my $i = 0; $i < scalar(@$e); $i++) {
    my $tok = $e->[$i];
    next unless ref($tok) eq 'PPI::Token::Operator'
             && $tok->content =~ /^-[A-Za-z]$/;
    my $next = $e->[$i + 1];   # undef past end
    next if defined $next && $self->_is_print_term_start($next);
    splice @$e, $i + 1, 0, PPI::Token::Symbol->new('$_');
    $i++;   # skip the token we just inserted
  }
}

# A SCALAR VARIABLE in the filehandle slot of print/printf/say — the other
# half of the `print $fh LIST` decision, whose second half is
# _is_print_term_start (does what follows begin a new term?).  ONE predicate,
# two call sites: the operator-loop print path and the paren form
# `print($fh LIST)` (#466).  (The third, the `print $fh -e $f` filetest repair,
# is gone since s527b: PCL's own PPI lexes the filetest -- vendor/PPI, group N.)
#
# perl's grammar is `listop: LSTOP indirob listexpr` with
# `indirob: WORD | scalar | block`, and `scalar` is ANY scalar variable — a
# punctuation or digit one as readily as a named one.  Probed 5.40.3:
# `local $_ = \*STDOUT; print $_ "x\n"` writes x to STDOUT, `$0 = "STDOUT";
# print $0 "x\n"` writes through the symbolic handle named by $0, and
# `print $, "x\n"` is the same reading.  PPI hands the punctuation/digit/caret
# spellings over as PPI::Token::Magic, which IS a subclass of
# PPI::Token::Symbol — so the old exact-class `ref eq 'PPI::Token::Symbol'`
# test answered "not a scalar" for every one of them, no filehandle was
# extracted, and the leftover `$_ "x\n"` run had no operator between its two
# terms: the WHOLE statement was dropped ("Bug. Fell through. Missing case").
# Test::Builder::NoOutput's `print $_ @_ for @$self;` is the wild case.
# ->isa is the test; the `$` guard is what keeps `@_`/`%ENV` out, and
# $#array is a PPI::Token::ArrayIndex (not a Symbol subclass), so it stays out
# by construction.
sub _is_scalar_fh_token {
  my ($self, $tok) = @_;
  return 0 unless ref($tok) && $tok->isa('PPI::Token::Symbol');
  return $tok->content =~ /^\$/ ? 1 : 0;
}

sub _is_print_term_start {
  my ($self, $token) = @_;
  my $ref = ref($token);

  # Binary operators → $var is part of an expression, NOT a filehandle
  # Exception: ! and ~ are unary-only and always start a new term
  if ($ref eq 'PPI::Token::Operator') {
    my $op = $token->content;
    return 1 if $op eq '!' || $op eq '~' || $op eq 'not';
    # A filetest `-X` is unary-only too, so it ALWAYS starts a term.  The
    # letter is what discriminates: plain `-` is binary minus (`print $x - 3`)
    # and must keep answering 0.  All three callers want perl's answer here —
    # `print STDERR -e $f` reads STDERR as the handle BECAUSE `-e` starts a
    # term, and `_default_filetest_operand` must not splice `$_` into the
    # middle of a stacked run (`-f -d $x` is not `-f $_ -d $x`).
    return 1 if $op =~ /^-[A-Za-z]$/;
    # A SIGN with whitespace before it and none after it starts the LIST
    # (toke.c, case '$': `+`/`-` not followed by a space or `=` is XTERM in
    # the indirect-object slot): `print $fh -$n` and `print $fh +(LIST)[0]`
    # write to $fh, `sort $by -$n, 0` and `sort $by +1, 0` sort by $by; the
    # spaced `print $x - 3` / `sort $x + 1, 0` stay binary (#405, #5510).
    # (`-1` is PPI's Number in this slot already; `-=` / `->` are other ops.)
    return 1 if ($op eq '-' || $op eq '+') && _sign_glued_after_space($token);
    return 0;  # All others: , . + - * / == && || etc.
  }

  # The infix `isa' is a Word to PPI: `say $o isa Q' prints a test (#7651).
  return 0 if $ref eq 'PPI::Token::Word' && $self->is_token_operator($token);

  # Subscript {key}/[idx] means it's $var{key} or $var[idx], NOT a filehandle
  return 0 if $ref eq 'PPI::Structure::Subscript';

  # Everything else IS a term start:
  #   Symbol ($x, @arr), Magic ($_), Quote ("str"), Number (42),
  #   Cast (\, @{), Word (func), Regexp (/pat/), HereDoc (<<EOF),
  #   QuoteLike (qw()), Structure::List ((expr)), Constructor ([]),
  #   and already-parsed internal nodes
  return 1;
}

# Does $e->[$k] end an operand, so that an infix operator may follow?  A bare
# word is taken for a call word unless it is a method's name.
sub _ends_operand {
  my ($self, $e, $k) = @_;
  my $t = $e->[$k];
  return $k > 0 && $self->is_arrow_op($e->[$k - 1]) ? 1 : 0 if ref($t) eq 'PPI::Token::Word';
  return defined $self->is_token_operator($t) || ref($t) eq 'PPI::Structure::Block' ? 0 : 1;
}

# The adjacency half of _is_print_term_start's sign rule: TOK (a source
# Operator) has whitespace right before it and none right after it.  A token
# the parser built has no siblings and answers no.
sub _sign_glued_after_space {
  my ($tok) = @_;
  return 0 unless $tok->can('previous_sibling');
  my $before = $tok->previous_sibling;
  my $after  = $tok->next_sibling;
  return ($before && $before->isa('PPI::Token::Whitespace')
          && $after && !$after->isa('PPI::Token::Whitespace')) ? 1 : 0;
}


# Detect and extract a filehandle from the front of a paren-form print:
#   print(FH LIST)   print($fh LIST)   print({EXPR} LIST)
# The filehandle is the first significant token inside the parens, separated
# from the first real argument by whitespace (no comma). On success this prunes
# the filehandle token from the PPI list (so the remaining tokens parse as the
# args) and returns the new filehandle node id; otherwise returns undef and
# leaves the list untouched (it's an ordinary parenthesised argument list).
sub _extract_paren_filehandle {
  my ($self, $list) = @_;

  # Find the inner expression node that actually holds the tokens.
  my ($expr) = grep { ref($_) =~ /^PPI::Statement/ } $list->children;
  $expr ||= $list;
  my @kids = grep { ref($_) !~ /Whitespace/ } $expr->schildren;
  return undef unless @kids >= 2;

  my $first  = $kids[0];
  my $second = $kids[1];

  # The first token must look like a filehandle, and the second must start a
  # new term (no separating comma → not a normal argument list).
  my $is_fh = 0;
  if ($self->is_word($first)
      && Pl::Environment::fh_bareword_shape($first->content)) {
    $is_fh = 1;            # bareword: print(STDERR ...), print(main::STDOUT ...)
  }
  elsif ($self->_is_scalar_fh_token($first)) {
    $is_fh = 1;            # scalar: print($fh ...)
  }
  elsif (ref($first) eq 'PPI::Structure::Block') {
    $is_fh = 1;            # block: print({EXPR} ...)
  }
  return undef unless $is_fh && $self->_is_print_term_start($second);

  # Build the filehandle node.
  my ($fh_node, $fh_id) = $self->make_node_insert('filehandle');
  if (ref($first) eq 'PPI::Structure::Block') {
    my @bk = grep { ref($_) !~ /Whitespace/ } $first->schildren;
    if (@bk == 1 && ref($bk[0]) =~ /^PPI::Statement/) {
      @bk = grep { ref($_) !~ /Whitespace/ } $bk[0]->schildren;
    }
    my $inner = $self->parse([@bk]);
    $self->add_child_to_node($fh_id, $inner);
  }
  else {
    my $name_id = $self->make_node($first);
    $self->add_child_to_node($fh_id, $name_id);
  }

  # Prune the filehandle token from the PPI list so the rest parses as args.
  # This mutates the SHARED PPI tree, which is a problem because v2 parses the
  # same statement twice (VarAnnotator's analysis pass, then the emission pass):
  # after the first prune the second parse no longer sees the filehandle and
  # drops it (`print($fh …)` → `(p-print …)` with no fh).  So return a heal token
  # `[$first, $anchor]` the caller re-inserts once it has built the arg nodes —
  # leaving the tree pristine after each parse.  ($anchor is the sibling the fh
  # preceded, or undef if it was last.)
  my $anchor = $first->next_sibling || undef;
  $first->remove;
  return ($fh_id, [$first, $anchor]);
}


# ----------------------------------------------------------------------
# Context handling

# Annotate the tree with contexts after parsing is complete.
# Call this with the root node ID after parse_expr_to_tree().
#
# Usage: $expr_o->annotate_contexts($root_id, SCALAR_CTX);
sub annotate_contexts {
  my $self          = shift;
  my $node_id       = shift;
  my $context       = shift // SCALAR_CTX;

  # Use iterative approach with explicit stack to avoid deep recursion
  # warnings on long expression chains (e.g., many concatenations)
  my @stack = ([$node_id, $context]);

  while (@stack) {
    my ($current_id, $current_ctx) = @{pop @stack};

    say "annotate_contexts: node $current_id, context ",
        $self->context_name($current_ctx)
        if 16 & DEBUG;

    # Store context on this node
    $self->set_node_context($current_id, $current_ctx);

    my $node     = $self->get_a_node($current_id);
    my $children = $self->get_node_children($current_id);

    # Push children onto stack in reverse order (so first child is processed first)
    for my $i (reverse 0 .. $#{$children}) {
      my $child_id  = $children->[$i];
      my $child_ctx = $self->child_context($node, $current_id, $i, $current_ctx);
      push @stack, [$child_id, $child_ctx];
    }
  }
}


# Determine what context a child should be evaluated in.
# This is where we encode the rules about context propagation.
# The prototype a CALL node of FUNC_NAME obeys, or undef: THE one reading of
# perlsub's "the & form ignores the prototype" (task #3859, #3260 half 2).  A
# `&NAME(LIST)` call (force_user_sub) asks no prototype -- no slot context,
# no reference slot, no slurpy tail: LIST is passed in LIST context as it
# stands, whatever the prototype says.  ExprToCL's argument emission asks the
# same question through here (rule 11).
# THE predicate (#3859, #4362): does this CALL node take perlsub's "the &
# form ignores the prototype" rule?  `&NAME(LIST)` does; `&CORE::NAME(LIST)`
# does NOT -- perl's CORE:: subs check the builtin's own arity at call time
# (pp_coreargs: `&CORE::ucfirst(1,2)` dies "Too many arguments"), so it
# lowers as the builtin call.  Asked by call_prototype and by ExprToCL's
# p-amp-spread, which applied a runtime MACRO head (p-binmode, p-push,
# p-open) and died "is a macro, not a function".
sub amp_ignores_prototype {
  my ($call_node) = @_;
  return 0 unless (Scalar::Util::reftype($call_node) // "") eq "HASH";
  return ($call_node->{force_user_sub} && !$call_node->{amp_core}) ? 1 : 0;
}

sub call_prototype {
  my ($self, $call_node, $func_name) = @_;
  return undef if amp_ignores_prototype($call_node);
  return undef unless $self->environment && defined $func_name;
  return $self->environment->get_prototype($func_name);
}

# THE comma's operand context (#5460; perlop "Comma Operator").  In LIST
# context every operand is LIST -- a list, not the operator.  In any other
# context it is the comma OPERATOR: the LAST operand has the operator's own
# context (undef: the caller's rule decides), and every other one is
# evaluated for its effects -- VOID where the context is KNOWN (scalar: `my $y
# = (f(), g())` runs f in void; void: `f(), $x = 1;`), the DYNAMIC context
# where it is the caller's (INHERIT, a valued tail: perl runs `a()` of `sub t
# { a(), b() }` in the context t was called in -- probed, scalar included).
# PCL gave every non-last operand LIST, so a //g match there lost its pos and
# `wantarray` answered true.  Asked for the comma's two node shapes, a bare
# comma (progn) and a parenthesised one (a multi-child tree_val).
sub _comma_operand_context {
  my ($self, $parent_id, $child_index, $parent_ctx) = @_;
  return LIST_CTX if $parent_ctx == LIST_CTX;
  my $n = scalar @{ $self->get_node_children($parent_id) || [] };
  return undef if $child_index >= $n - 1;
  return $parent_ctx == INHERIT_CTX ? INHERIT_CTX : VOID_CTX;
}

sub child_context {
  my $self          = shift;
  my $parent_node   = shift;
  my $parent_id     = shift;
  my $child_index   = shift;
  my $parent_ctx    = shift;

  # - - - Internal node (has type field)
  if ($self->is_internal_node_type($parent_node)) {
    my $type        = $parent_node->{type};

    # Interpolated array/deref/slice ("@arr", "@{...}", "$r->@[...]"): the
    # joined expression is always a LIST — a slice child left to inherit a
    # scalar context would yield only its last element.
    return LIST_CTX if $type eq 'array_str_interp';

    # A LIST SLICE — `(LIST)[i]`, `qw(a b c)[1]`, `f()[0]` — evaluates BOTH
    # its list and its index list in LIST context, whatever context the slice
    # itself sits in (perl: `sub r { return (ctx(), "z")[0] }` called in scalar
    # context still runs ctx() in LIST context; `(localtime)[5,4,3]` inside a
    # scalar-context sprintf must yield three values, not `(progn 5 4)`).
    # The marker is the one PExpr's two slice sites already set and
    # gen_array_ref_access_form already reads — never a re-derivation of
    # "is this a slice" (task #2004).
    return LIST_CTX
      if $type eq 'a_ref_acc'
      && $self->node_tree->get_metadata($parent_id, 'list_ctx_subscript');

    # The REFERENCE operand of an arrow / element deref -- `f()->{k}`,
    # `$o->m->[0]`, `${ f() }[1]` -- is ONE scalar, evaluated in SCALAR
    # context whatever context the element itself sits in (#3435: a
    # wantarray-aware accessor in a print / list-assignment slot returned its
    # LIST and the deref died "Not a HASH reference").  The list slice above
    # is the one exception, and it has already answered.
    return SCALAR_CTX
      if ($type eq 'a_ref_acc' || $type eq 'h_ref_acc') && $child_index == 0;

    # The SUBSCRIPT of a single-element access -- `$h{K}`, `$a[K]`, `$r->{K}`,
    # `$r->[K]` -- is ONE scalar, evaluated in SCALAR context whatever context
    # the element sits in (perl: `$h{@a[1]}` keys on the slice's LAST element,
    # `$h{@a}` on the COUNT).  Left to inherit, a slice key in a list slot or
    # in an lvalue (`$h{@$path[0]}++`, Log::Log4perl::Config) stayed a LIST
    # and the key became "ARRAY(0x...)" (#3863).  The list slice answered
    # above; slices (slice_*_acc) are other node types.  A multi-key
    # `$h{$x,$y}` is already a `join $;` node, which sets its own children.
    return SCALAR_CTX
      if $child_index == 1
      && ($type eq 'a_acc' || $type eq 'h_acc'
          || $type eq 'a_ref_acc' || $type eq 'h_ref_acc');

    # The SUBSCRIPT LIST of a slice -- `@h{LIST}`, `@a[LIST]`, `$r->@{LIST}`,
    # `%h{LIST}` -- is a LIST whatever context the slice sits in (perl: `delete
    # @h{keys %o};`, `my $x = @h{f()}` run keys / f in LIST context).  Left to
    # inherit, `delete @h{map {...} @l};` handed its map the statement's VOID
    # context, and a list builder whose value nobody reads builds none (#8114).
    return LIST_CTX if $child_index >= 1 && $type =~ /^(?:kv_)?slice_/;

    # Assignment: RHS context depends on LHS, LHS ctxt depends on lvalue type
    if ($type eq '=') {
      my $children  = $self->get_node_children($parent_id);
      my $lhs_id    = $self->thru_unary_plus($children->[0]);   # #1956
      my $lhs       = $self->get_a_node($lhs_id);
      
      if ($child_index == 0) {
        # LHS: context based on what kind of lvalue it is
        return $self->lvalue_context($lhs);
      } elsif ($child_index == 1) {
        # RHS: context based on what LHS expects
        return $self->assignment_rhs_context($lhs, $lhs_id);
      }
    }

    # Function calls: check if function imposes context
    if ($type eq 'funcall') {
      my $children  = $self->get_node_children($parent_id);
      my $func_node = $self->get_a_node($children->[0]);
      my $func_name = $func_node->content() if $func_node->can('content');
      # Is this call the BUILTIN of that name here?  A feature-gated keyword
      # that is the user's sub at this call (#4703) is not: its arguments take
      # a user sub's context, never the builtin prototype's slots.
      my $builtin_here = $func_name && $child_index >= 1
          && exists $self->known_no_of_params->{$func_name}
          && !$self->_gated_sub_here($func_name, $func_node);

      # List operators force list context on their list argument
      if ($func_name && $func_name =~ /^(map|grep|sort|keys|values|each)$/) {
        # child 0 = function name, child 1 = comparator/block (for sort/grep/map),
        # child 2+ = list to process.
        # For sort without a comparator (e.g. sort LIST, sort &f()), child 1 IS
        # the list — detect this by checking if child 1 is an inline_lambda.
        if ($func_name eq 'sort' && $child_index == 1 && @$children >= 2) {
          my $c1_node = $self->get_a_node($children->[1]);
          # inline_lambda means there IS a comparator — child 1 is NOT the list
          return LIST_CTX
              unless $self->is_internal_node_type($c1_node)
                  && $c1_node->{type} eq 'inline_lambda';
        }

        # The list: every argument after the block / EXPR (index 2 on), not
        # the first one alone -- `map {...} @a, f()` runs f in LIST context.
        return LIST_CTX
            if $child_index >= 2;

        # `map EXPR, LIST` / `grep EXPR, LIST`: the EXPR is the block -- LIST
        # context for map, one truth value for grep.  (A BLOCK is a lambda
        # whose body took its context when it was lowered.)
        return $func_name eq 'map' ? LIST_CTX : SCALAR_CTX
            if $child_index == 1 && $func_name =~ /^(?:map|grep)$/;
      }

      # A CORE BUILTIN's argument context is a fact of its PROTOTYPE, and
      # `Pl::PExpr::Config::core_arg_context` is the ONE reading of it (task
      # #2004; that sub's header has the rules and why the six hand-written
      # name regexes this replaces were wrong).  Every argument at or after
      # the first slurpy (`@`/`%`) slot is LIST context WHATEVER context the
      # call itself sits in — that is the bug this closes: `my $s =
      # sprintf("%02d:%02d", @t[2,1])` used to format the slice's LAST element
      # and `sprintf("%s", f())` used to call f in scalar context, because
      # sprintf/pack/die/warn/printf were in none of the lists and INHERITED.
      # `$`/`_`/`+`/`*` slots are SCALAR (what the named-unary and
      # filehandle-first lists said by hand); reference slots keep inheriting.
      # Gated on `known_no_of_params` — the compiler's own definition of "this
      # name is a builtin here" — so a perl keyword PCL does not treat as a
      # builtin keeps taking the user-sub paths below.
      if ($builtin_here) {
        my $bctx = Pl::PExpr::Config::core_arg_context($func_name,
                                                       $child_index - 1);
        if (defined $bctx) {
          return $bctx eq 'LIST' ? LIST_CTX : SCALAR_CTX;
        }
      }

      # return: the value expression inherits *wantarray* from the caller's
      # dynamic scope — emit no binding so context propagates through.
      if ($func_name && $func_name eq 'return') {
        return INHERIT_CTX;
      }

      # Force LIST_CTX for '..'/'...' operators in function argument position so
      # they generate a range, not a flip-flop.  Other arguments inherit the
      # parent's context — this lets prototype-forced scalar context (e.g.
      # Test::More's is($$;$)) work correctly via wantarray propagation.
      # NOTE: '..' nodes are PPI::Token::Operator (not PPIreference), so we
      # must check the PPI token content, not is_internal_node_type.
      if ($child_index >= 1) {
        my $child_id = $children->[$child_index];
        if (defined $child_id) {
          my $child_node = $self->get_a_node($child_id);
          my $cop;
          if ($self->is_internal_node_type($child_node)) {
            $cop = $child_node->{type};
          } elsif (ref($child_node) eq 'PPI::Token::Operator') {
            $cop = $child_node->content();
          }
          return LIST_CTX if defined($cop) && ($cop eq '..' || $cop eq '...');
        }
      }

      # A sub declared with an explicit prototype evaluates the arguments that
      # land in its slurpy (@/%) tail in LIST context — e.g. try (&;@) runs the
      # trailing catch/finally blocks in list context, so Try::Tiny's catch
      # (croak unless wantarray) is happy.  We act ONLY on the slurpy tail of a
      # KNOWN prototype; unprototyped subs and $-proto positions (e.g.
      # Test::More's is($$;$)) are left to inherit, matching Perl when the
      # prototype isn't known to us — this keeps is(unpack(...), ...) scalar.
      if ($func_name && $child_index >= 1) {
        my $proto = $self->call_prototype($parent_node, $func_name);
        if ($proto && $proto->{is_proto} && $proto->{params}) {
          my @p = @{$proto->{params}};
          my $slurpy_at;
          for my $j (0 .. $#p) {
            my $pt = $p[$j]{proto_type} // '';
            if ($pt eq '@' || $pt eq '%') { $slurpy_at = $j; last; }
          }
          return LIST_CTX
            if defined($slurpy_at) && ($child_index - 1) >= $slurpy_at;

          # A scalar ($) — or reference (\$, \@, \%, \&, \*) — prototype slot
          # imposes SCALAR context on that argument, even when the call sits in
          # void/list context.  This is what makes Test::More's is($$;$) /
          # ok($;$) / like($$;$) evaluate `is(try {42}, 42)` with try in scalar
          # context (so it returns 42, not undef).  Without it the arg inherits
          # the caller's context — VOID at statement level — and wantarray()
          # reports undef inside the callee.
          my $pidx = $child_index - 1;
          if (!defined($slurpy_at) || $pidx < $slurpy_at) {
            my $pt = ($pidx <= $#p) ? ($p[$pidx]{proto_type} // '') : '';
            return SCALAR_CTX if $pt eq '$' || $pt =~ /^\\/;
          }
        }
      }

      # A call to an unprototyped, non-builtin (user) function evaluates its
      # arguments in LIST context: Perl flattens the argument list into @_, so a
      # context-sensitive argument — myfunc(split /::/, $name), catfile(split …)
      # — must run as a list, not collapse to a scalar (e.g. split's field
      # count).  This is the sibling of the methodcall rule below.  It is SAFE
      # only because prototyped subs are handled by the block above: the TAP
      # assertions (is/ok/like/…) carry real ($$@)-style prototypes — extracted
      # from test.pl (require) or the Test::More shim (use) — so their leading
      # scalar slots still impose SCALAR context (keeping is(unpack(...), …)
      # scalar).  Builtins are excluded via known_no_of_params (they have their
      # own context rules above).
      if ($func_name && $child_index >= 1 && !$builtin_here) {
        return LIST_CTX;
      }
    }

    # Method-call arguments are always LIST context: a Perl method call passes
    # its args as a flat list (methods cannot have prototypes), so a
    # context-sensitive arg — `$obj->m(split /,/, $s)`, File::Spec->catfile(split
    # /::/, $name) — must run in list context.  kids[0]=invocant, kids[1]=method,
    # kids[2+]=args.
    if ($type eq 'methodcall') {
      return LIST_CTX if $child_index >= 2;
    }
    # Code-ref call arguments likewise: $f->(...) / &$f(...) ignores
    # prototypes, so every arg flattens into @_ and a context-sensitive arg
    # (1..$n, split) must run as a list — without this, `..` inherited a
    # non-list context and parsed as a FLIP-FLOP (op/signatures.t via
    # coderef).  kids[0]=the code reference, kids[1+]=args.
    if ($type eq 'ref_funcall') {
      return LIST_CTX if $child_index >= 1;
    }
    # progn -- the comma: its operands' contexts are the comma OPERATOR's
    # rule (#5460, _comma_operand_context); the LAST one is annotated LIST
    # here and given its context by gen_progn_form (#5125, #611).
    if ($type eq 'progn') {
      return $self->_comma_operand_context($parent_id, $child_index, $parent_ctx)
          // LIST_CTX;
    }
    # A parenthesised comma (a multi-child tree_val) is the same operator;
    # its last operand inherits the parent's context (the default below).
    if ($type eq 'tree_val') {
      my $c = $self->_comma_operand_context($parent_id, $child_index, $parent_ctx);
      return $c if defined $c;
    }

    # Array/hash constructors are list context
    if ($type eq 'arr_init' || $type eq 'hash_init') {
      return LIST_CTX;
    }

    # Ternary: condition is scalar, branches inherit parent
    if ($type eq 'ternary') {
      return SCALAR_CTX if $child_index == 0;  # Condition
      return $parent_ctx;  # True/false branches inherit
    }

    # Prefix operators: child[0]=op token, child[1]=operand.
    # Boolean/arithmetic ops force scalar context on their operand.
    # Without this, !!($a && $b) inside join() produces (vector ...) wrapper.
    if ($type eq 'prefix_op' && $child_index == 1) {
      my $children  = $self->get_node_children($parent_id);
      my $op_node   = $self->get_a_node($children->[0]);
      my $op        = $op_node->can('content') ? $op_node->content() : '';
      # Unary `+` is no operator (perlop: "no effect whatsoever"): its operand
      # has the context of the `+` itself -- `map +(f($_), 1), @l` runs f in
      # LIST context.  As a scalar operator it made that paren list a scalar
      # comma whose f() ran in void (s555v).
      return $parent_ctx if $op eq '+';
      # A sigil CAST's operand (`@{ f() }`, `%{ f() }`, `${ f() }`,
      # `$#{ f() }`, `&{ f() }`) is the one reference it dereferences --
      # SCALAR context, like the arrow deref's operand (#3435).
      if ($op =~ /^(!|not|~|\\|-|[\$\@%&]|\$#)$/) {
        return SCALAR_CTX;
      }
    }

    # Chained comparison (postfix_op with 5+ alternating term/op children).
    # e.g. $a == $b != $c  =>  ['postfix_op', $a, '==', $b, '!=', $c]
    # Term children (even indices 0,2,4,...) are comparison operands —
    # they must be scalar even when pl-chain-cmp appears inside join().
    if ($type eq 'postfix_op') {
      my $children = $self->get_node_children($parent_id);
      if (scalar(@$children) >= 5 && scalar(@$children) % 2 == 1) {
        return SCALAR_CTX if $child_index % 2 == 0;  # term child
      }
    }
  }

  # - - - Token operator nodes
  if ($parent_node->can('content')) {
    my $op          = $parent_node->content();

    # Assignment operator
    if ($op eq '=') {
      my $children  = $self->get_node_children($parent_id);
      # `+LHS = ...` is `LHS = ...` (#1956: `+() = LIST` is a LIST assignment)
      my $lhs_id    = $self->thru_unary_plus($children->[0]);
      my $lhs       = $self->get_a_node($lhs_id);

      if ($child_index == 0) {
        # LHS: context based on lvalue type
        return $self->lvalue_context($lhs);
      } elsif ($child_index == 1) {
        # RHS: context based on what LHS expects
        return $self->assignment_rhs_context($lhs, $lhs_id);
      }
    }

    # The BOUND OPERAND of `=~` / `!~` is always evaluated in SCALAR context,
    # whatever context the match itself is in (perlop; task #2102).  Without
    # this a context-sensitive left operand — backticks, `<$fh>`, a
    # list-returning call, `localtime`, `reverse` — inherited the LIST context
    # of an enclosing print-argument list or list assignment and handed the
    # match an ARRAY: ``print `echo hello` =~ s/\n//r`` printed `ARRAY(0x1)`
    # and ``my ($w) = `cmd` =~ /(\w+)$/`` captured nothing.  Child 0 is the
    # operand; child 1 is the pattern/substitution, which keeps the match's
    # own context so a list-context `m//g` still collects every match.
    if ($op eq '=~' || $op eq '!~') {
      return SCALAR_CTX if $child_index == 0;
    }

    # String concatenation always forces scalar context on both operands.
    # Without this, parens inside concat inherit list context from outer
    # constructs (e.g. [...]) and produce unwanted (vector ...) wrappers.
    if ($op eq '.' || $op eq '.=') {
      return SCALAR_CTX;
    }

    # THE RIGHT OPERAND OF EVERY COMPOUND ASSIGNMENT IS ONE SCALAR (#5464):
    # perl evaluates it in scalar context whatever the target and whatever
    # context the assignment itself sits in -- `$C[0] += @v[1]` adds the
    # slice's LAST element, `$h{k} += f()` and `$x ||= f()` call f in SCALAR
    # context (probed 5.40.3 for every OP=, `||=` `&&=` `//=` included).  Left
    # to inherit, an ELEMENT target's right side took its statement's void /
    # list context: the raw slice vector numified as its COUNT and f() saw an
    # undef wantarray (a raw-slot scalar target was right only because
    # Parser2 lowers that right side on its own).  `.=` answered above.
    if ($child_index == 1 && Pl::PExpr::TokenUtils::is_compound_assign($op)) {
      return SCALAR_CTX;
    }

    # Logical NOT always forces scalar context: !expr, not expr.
    # !!($a && $b) passed as join() arg must not produce (vector ...) wrapper.
    if ($op eq '!' || $op eq 'not') {
      return SCALAR_CTX;
    }

    # Short-circuit logical ops (&&, and, ||, //, or): the LHS is always
    # evaluated in scalar (boolean) context — even in list context, a true LHS
    # is returned as a scalar (`@a = (@x || @y)` yields the count of @x, not its
    # elements).  The RHS is the value returned when the LHS short-circuits, so
    # it inherits the surrounding context (`() || (1,2)` -> (1,2) in list ctx).
    if ($op eq '&&' || $op eq 'and'
        || $op eq '||' || $op eq '//' || $op eq 'or') {
      return $child_index == 0 ? SCALAR_CTX : $parent_ctx;
    }

    # xor is purely boolean — always scalar.
    if ($op eq 'xor') {
      return SCALAR_CTX;
    }

    # Comparison operators always produce scalar results.
    if ($op =~ /^(==|!=|<|>|<=|>=|eq|ne|lt|gt|le|ge|<=>|cmp)$/) {
      return SCALAR_CTX;
    }

    # Arithmetic operators produce scalar results.
    if ($op =~ /^([+\-*\/%]|\*\*|x)$/) {
      return SCALAR_CTX;
    }

    # Bit-shift and bitwise operators are numeric/string scalar operators:
    # their operands must be scalar even when the operator sits in list
    # context (e.g. an unprototyped funcall arg).  Without this,
    # `($x || 255) << 8` evaluates the `||` RHS in list context and the shift
    # yields 0.  Includes the bitwise-string variants (&. |. ^.).
    if ($op =~ /^(<<|>>|&|\||\^|&\.|\|\.|\^\.)$/) {
      return SCALAR_CTX;
    }
  }

  # Default: children inherit parent's context
  return $parent_ctx;
}


# `+EXPR` is perl's pure disambiguator and MEANS EXPR: the node ID names, seen
# through every unary-`+` wrapper, a single-child tree_val unwrapped on the way
# -- exactly the node ExprToCL's `+` arm generates (gen_prefix_op_form), so a
# rule that asks "what is this operand?" sees what the emitter emits.  Asked by
# ExprToCL::_thru_unary_plus (exists / delete / pos, s473t1) and by the
# assignment's two context rules below (#1956: `is +()=eval '++', 0, ...` --
# the `+` keeps `is ()` from being a call; the `+()` LHS read as a SCALAR
# lvalue, so the RHS took scalar context and the assignment answered its LAST
# element where perl's list assignment answers nothing / the RHS count).
sub thru_unary_plus {
  my ($self, $id) = @_;
  for (;;) {
    my $inner = $self->unary_plus_operand($id);
    last if !defined $inner;
    $id = $inner;
    my $on = $self->get_a_node($id);
    next unless $self->is_internal_node_type($on)
             && ($on->{type} // '') eq 'tree_val';
    my $tv = $self->get_node_children($id);
    $id = $tv->[0] if $tv && @$tv == 1;
  }
  return $id;
}

# The operand of the unary `+` node ID, its parentheses KEPT; undef when ID is
# no unary `+`.  The one step thru_unary_plus loops over.
sub unary_plus_operand {
  my ($self, $id) = @_;
  my $n = $self->get_a_node($id);
  return undef if !$self->is_internal_node_type($n)
               || ($n->{type} // '') ne 'prefix_op';
  my $kids = $self->get_node_children($id);
  return undef if !$kids || @$kids != 2;
  my $op = $self->get_a_node($kids->[0]);
  return undef if !ref($op) || !$op->can('content') || $op->content() ne '+';
  return $kids->[1];
}

# The PARENTHESISED LIST the node ID is -- `(LIST)`, or `+(LIST)`, whose `+`
# only keeps a list operator from taking the parentheses (#7401) -- as the
# node id of the parentheses; undef when ID is anything else.  perl's rule for
# the left operand of `x`: parentheses there make it the LIST repetition.
sub paren_list_node {
  my ($self, $id) = @_;
  while (defined(my $inner = $self->unary_plus_operand($id))) { $id = $inner }
  my $n = $self->get_a_node($id);
  return undef if !$self->is_internal_node_type($n);
  return $n->{type} eq 'tree_val' || $n->{type} eq 'progn' ? $id : undef;
}

# Determine what context an lvalue should have (indicates type of lvalue)
sub lvalue_context {
  my $self          = shift;
  my $lhs           = shift;

  # Simple variable
  if ($lhs->can('content')) {
    my $content     = $lhs->content();
    return LIST_CTX if $content =~ /^[@%]/;  # Array or hash
    return SCALAR_CTX;  # Scalar variable
  }

  # Complex lvalue - check the type
  if ($self->is_internal_node_type($lhs)) {
    my $type        = $lhs->{type};
    
    # Array operations return list context
    return LIST_CTX if $type =~ /^(a_ref_acc|a_acc|slice_a_acc)$/;
    
    # Hash operations return list context
    return LIST_CTX if $type =~ /^(h_ref_acc|h_acc|slice_h_acc|kv_slice_h_acc|kv_slice_a_acc)$/;
    
    # List of lvalues: ($a, $b, $c)
    return LIST_CTX if $type eq 'progn' || $type eq 'tree_val';
    
    # Everything else (scalar deref, etc.)
    return SCALAR_CTX;
  }

  # Default: scalar
  return SCALAR_CTX;
}


# Is the operand OPERAND_ID of a `\` a parenthesised list -- `\(...)` (the
# `backslash_paren_list` mark) or a declarator over one, `\my (...)` /
# `\our (...)` / `\state (...)` / `\local (...)`?
sub _refgen_paren_operand {
  my ($self, $id) = @_;
  return 1 if $self->node_tree->get_metadata($id, 'backslash_paren_list');
  my $n = $self->get_a_node($id);
  return 0 unless $self->is_internal_node_type($n) && ($n->{type} // '') eq 'funcall';
  my $k = $self->get_node_children($id) || [];
  return 0 unless @$k == 2;
  my $w = $self->get_a_node($k->[0]);
  return 0 unless Scalar::Util::blessed($w) && $w->isa('PPI::Token::Word')
               && $w->content =~ /\A(?:my|our|state|local)\z/;
  my $a = $self->get_a_node($k->[1]);
  return ($self->is_internal_node_type($a) && ($a->{type} // '') eq 'tree_val') ? 1 : 0;
}

# Determine RHS context based on LHS of assignment
sub assignment_rhs_context {
  my $self          = shift;
  my $lhs           = shift;
  my $lhs_id        = shift;

  # Simple variable
  if ($lhs->can('content')) {
    my $content     = $lhs->content();
    return LIST_CTX if $content =~ /^[@%]/;  # Array or hash assignment
    return SCALAR_CTX;  # Scalar assignment
  }

  # Complex lvalue - check the type
  if ($self->is_internal_node_type($lhs)) {
    my $type        = $lhs->{type};
    
    # List of lvalues: ($a, $b, $c) = ...
    return LIST_CTX if $type eq 'progn' || $type eq 'tree_val';
    
    # Array/hash slices take lists
    return LIST_CTX if $type =~ /^slice_/;

    # @{...} or %{...} deref: prefix_op with @ or % cast operator
    if ($type eq 'prefix_op') {
      my $kids   = $self->get_node_children($lhs_id);
      my $op_node = $self->get_a_node($kids->[0]) if @$kids;
      my $op = ($op_node && $op_node->can('content')) ? $op_node->content() : '';
      return LIST_CTX if $op =~ /^[@%]/;
      # `\(LIST) = ...` / `\my (LIST) = ...` -- a refgen over a PARENTHESISED
      # list is a LIST assignment (perl: each element aliased to its referent;
      # task #332's list arm).  `\$x = REF` stays scalar.
      return LIST_CTX if $op eq '\\' && @$kids == 2 && $self->_refgen_paren_operand($kids->[1]);
    }

    # Single element access is scalar
    # (even if it's an array/hash element: $arr[0] = ..., $hash{key} = ...)
    return SCALAR_CTX;
  }

  # Default: scalar context
  return SCALAR_CTX;
}


# Helper: Set context metadata on a node
sub set_node_context {
  my $self          = shift;
  my $node_id       = shift;
  my $context       = shift;

  $self->node_tree->set_metadata($node_id, 'context', $context);
}

# Helper: Get context metadata from a node
sub get_node_context {
  my $self          = shift;
  my $node_id       = shift;

  return $self->node_tree->get_metadata($node_id, 'context') // SCALAR_CTX;
}

# Like get_node_context but returns undef when no context was ever annotated
# (instead of defaulting to SCALAR_CTX).  Used where the default-scalar fallback
# would be wrong — e.g. a slice in an unannotated position is list-natural, not
# scalar, so it must not be reduced to its last element.
sub get_node_context_raw {
  my $self    = shift;
  my $node_id = shift;
  return $self->node_tree->get_metadata($node_id, 'context');
}

# Helper: Get context name for debugging
sub context_name {
  my $self          = shift;
  my $ctx           = shift;

  return 'SCALAR' if $ctx == SCALAR_CTX;
  return 'LIST'   if $ctx == LIST_CTX;
  return 'VOID'   if $ctx == VOID_CTX;
  return 'UNKNOWN';
}


# ----------------------------------------------------------------------
# Debug:

sub debug_dump_tree {
  my $self      = shift;
  my $node_id   = shift;
  my $indent    = shift // 0;

  say "Dump of parse tree:"   if $indent == 0;

  my($node)     = $self->get_nodes($node_id);
  my $kids      = $self->get_node_children($node_id);

  my $ind_str   = ". " x $indent;
  if ($self->is_internal_node_type($node)) {
    say $ind_str, $node->{type};
  } else {
    my $ref     = ref $node;
    my $text    = $node->content() // '????';
    say "${ind_str}id $node_id, Class $ref, value: $text";
  }

  $indent++;
  for my $id (@$kids) {
    $self->debug_dump_tree($id, $indent);
  }
}


# ----------------------------------------------------------------------
# Operands on item queue:






# ----------------------------------------------------------------------

sub get_nodes {
  my $self      = shift;
  my @node_ids  = @_;

  my $node_tree = $self->node_tree();
  my @out;
  for my $id (@node_ids) {
    push @out, $node_tree->node_data($id);
  }

  return @out;
}

sub get_a_node {
  my $self      = shift;
  my $node_id   = shift;

  my $node_tree = $self->node_tree();
  # say "---- get_a_node(): Before calling node_data()";
  my $node      = $node_tree->node_data($node_id);
  # say "---- get_a_node(): After calaling node_data()"; say _dd  $node;
  return  $node;
}


sub get_node_children {
  my $self      = shift;
  my $node_id   = shift;

  my $node_tree = $self->node_tree();
  return $node_tree->children_ids($node_id);
}



# Parse a subscript @ix list, handling bareword subscripts.
# In $a[bar] / $h{bar}, PPI gives a Statement::Expression wrapping a Token::Word.
# handle_subcalls would turn that into a funcall — wrong for barewords.
# We detect the pattern and return a string-literal node instead.
# Whether a lone bareword subscript should be autoquoted to a string.
# HASH subscripts ($h{bar}) always autoquote.  ARRAY subscripts ($a[bar]) are
# numeric expressions: Perl evaluates the bareword as a function/constant call
# IF one of that name is known at this point (e.g. a use-constant index like
# $self->[P_ALLOW_NONREF]); otherwise (no strict subs) an unknown bareword is
# just the string "bar" → numeric 0.  So we autoquote unless it's a known
# callable, mirroring Perl's compile-time decision.
# Is NAME something Perl already knows is callable at this point — a declared
# sub, a constant, or a prototyped/imported one?  Perl's compile-time decision
# for a bareword hangs on exactly this, so the two places that need the answer
# (bareword array subscripts, and the indirect-object pre-pass) must ask it the
# same way.
# SAME_PKG_ONLY restricts the answer to subs declared in the package the call
# sits in.  `Widget::show` is NOT visible as a bare `show` from main, so
# `[ show $w ]` there really IS indirect method syntax — probed, and the
# unqualified answer broke it.  The PROTOTYPE table cannot answer that
# question at all: it is keyed by bare name with no package, so `Widget::show`
# registers as plain `show`.  Under SAME_PKG_ONLY it is therefore not
# consulted, which makes the qualified answer conservative — an IMPORTED sub
# (`use List::Util qw(first); [ first $obj ]`) still reads as indirect method
# syntax, exactly as it did before.  Narrowing that needs the import list as a
# per-package fact, not the flat prototype table.
sub _is_known_callable {
  my ($self, $name, $same_pkg_only) = @_;
  return 0 unless $self->has_parser;
  my $env = $self->parser->environment;
  return 1 if !$same_pkg_only && $env->has_prototype($name);
  my $cur = $same_pkg_only ? ($env->current_package // 'main') : undef;
  for my $s (@{ $env->get_declared_subs || [] }) {
    next unless defined $s->{name} && $s->{name} eq $name;
    return 1 if !defined $cur;
    return 1 if defined $s->{package} && $s->{package} eq $cur;
  }
  # An IMPORT registers a prototype record (tagged from_module), never a
  # declared sub, so the same-package question must read that record too --
  # positionally (get_prototype answers at this parse site, #2871) -- or every
  # imported name followed by `$var` read as an indirect method call
  # (`reftype $o, 5` -> $o->reftype(5), #2960).  A record this package
  # declared itself counts the same way.
  if (defined $cur) {
    my $rec = $env->get_prototype($name);
    return 1 if ref($rec) eq 'HASH'
      && ($rec->{from_module} || $env->pkg_prototypes->{$name}{$cur})
      && !$env->is_builtin_seed_record($name, $rec);
  }
  return 0;
}

# Is $e->[$k] the NAME OF A PACKAGE perl knows where it stands, and no sub
# (toke.c S_intuit_method's test of the word after a method word: not a
# keyword, not a sub, a stash that exists)?  A `package` statement above, a
# loaded module's package, a qualified `sub PKG::name` or a `use` / `require`
# of the name above makes the stash; `NAME::` is a class without one.  A
# package the compiler does not see answers 0, the call's reading.
sub _is_known_class_word {
  my ($self, $e, $k) = @_;
  my $tok = $e->[$k];
  return 0 if !$self->has_environment;
  return 1 if ref($tok) ne 'PPI::Token::Word' && _class_slot_word($tok);   # `Foo::' is a class, whatever is known
  return 0 if ref($tok) ne 'PPI::Token::Word';
  my $name = $tok->content;
  return 0 if $self->is_token_operator($tok)
           || Pl::PExpr::Config::is_core_keyword($name)
           || exists $self->known_no_of_params->{$name};
  return 0 if $self->_bareword_callable_here($name, $tok) eq 'yes';
  my $env = $self->environment;
  return 1 if $env->is_package($name);
  my $site = Pl::PExpr::TokenUtils::decl_site($tok);
  return 1 if grep { ($_->{package} // '') eq $name
                     && (Pl::PExpr::TokenUtils::site_precedes($_, $site) // 1) }
                   @{ $env->get_declared_subs || [] };
  return _included_above($name, $tok, $site);
}

# Does a `use NAME' / `require NAME' stand above the token TOK in its document?
# perl makes the stash as it READS that line (toke.c yyl_require: gv_stashpvn
# with GV_ADD), whatever the file holds and whether the line has run.
sub _included_above {
  my ($name, $tok, $site) = @_;
  my $doc = $site ? $tok->top : undef;
  return 0 if !$doc || !$doc->isa('PPI::Document');
  for my $inc (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next if ($inc->module // '') ne $name;
    return Pl::PExpr::TokenUtils::site_precedes(Pl::PExpr::TokenUtils::decl_site($inc), $site) ? 1 : 0;
  }
  return 0;
}

# THE question of both indirect-object pre-passes, asked of WORD1 WORD2 at
# $e->[$i] (toke.c S_intuit_method): is WORD1 a sub here that takes WORD2 as its
# argument, and no method of a class WORD2?  UNSEEN_IS_CLASS: a second word the
# compiler knows nothing about is a class loaded where it cannot see it -- so
# `new' reads it, and only a word that IS callable here makes the call.
# A WORD1 that is no sub here is a method, but an ALL-CAPS one is the call's
# reading (a handle, a constant the compiler did not see) unless a class perl
# knows stands behind it and no handle has the name (#6636 #7870: `PRELOAD
# IO::WrapTie::Master LIST'; `print LOG Foo->name' keeps its handle; a
# qualified word nothing is known of: _is_unseen_qualified_class).
sub _head_word_calls_sub {
  my ($self, $e, $i, $unseen_is_class) = @_;
  my $name     = $e->[$i]->content;
  my $is_sub   = $self->_is_known_callable($name, 1);
  my $is_class = $self->_is_known_class_word($e, $i + 1)
              && $self->_sub_yields_to_class($name, $e, $i + 1);
  if (!$is_sub) {
    return 0 if !Pl::Environment::all_caps_shape($name);
    return 1 if !$is_class && !$self->_is_unseen_qualified_class($name, $e, $i + 1);
    return $self->environment->is_filehandle($name) ? 1 : 0;
  }
  return 0 if $is_class;
  return 1 if !$unseen_is_class;
  my $second = $e->[$i + 1]->content;
  return Pl::PExpr::Config::is_core_keyword($second)
      || $self->_is_known_callable($second, 1) ? 1 : 0;
}

# Is $e->[$k], after the all-caps NAME that is no sub here, a QUALIFIED word the
# compiler knows nothing about -- `PRELOAD My::Base LIST', the class loaded by a
# computed name (#8056)?  perl asks no more of it than that it is no sub and no
# keyword.  PCL asks more, because a SUB may be as unseen as a class and NAME a
# handle opened where the compiler does not look (`print EXT Helper "x"',
# `print EXT My::Util::fmt "x"'): a last part with a class's capital, no paren
# behind it, and an UNQUALIFIED unknown word stays the call's reading.
sub _is_unseen_qualified_class {
  my ($self, $name, $e, $k) = @_;
  my $tok = $e->[$k];
  my ($last) = ref($tok) eq 'PPI::Token::Word' ? $tok->content =~ /::(\w+)\z/ : ();
  return 0 if !Pl::Environment::class_bareword_shape($last);
  return 0 if ref($e->[$k + 1] // '') eq 'PPI::Structure::List';
  return 0 if $self->_bareword_callable_here($tok->content, $tok) ne 'no';
  return $self->_sub_yields_to_class($name, $e, $k);
}

# Does a call word that IS a sub here (NAME) give way to the known class name
# at $e->[$k] -- `NAME CLASS LIST` is CLASS->NAME(LIST)?  S_intuit_method: yes,
# unless NAME's prototype takes a handle first (`*`), or a `=>` quotes the
# class.  `NAME CLASS->m` stays the call it was: perl reads CLASS->NAME->m
# there, which no working program means.
sub _sub_yields_to_class {
  my ($self, $name, $e, $k) = @_;
  my $after = $k < $#$e ? $e->[$k + 1] : undef;
  return 0 if ref($after) eq 'PPI::Token::Operator' && $after->content =~ /\A(?:=>|->)\z/;
  my $rec = $self->environment->get_prototype($name);
  return (ref($rec) eq 'HASH' && ($rec->{proto_string} // '') =~ /\A\s*;?\s*\*/) ? 0 : 1;
}

# --- The bareword-vs-string question, asked in ONE place (task #266) --------
#
# A bare `foo` with no parens and no arguments is a CALL in Perl only if the
# name is already known to be callable where the call site is COMPILED; with no
# `strict subs` in force anything else is simply the string "foo".  Two
# branches of handle_subcalls need that answer — the binary-operator branch
# (`foo , …`, `foo . $x`) and the end-of-expression branch (`…, foo;`) — and
# each used to carry its own copy of a name test that could not answer either
# half of the question:
#
#   * a QUALIFIED name never matched.  Both the prototype table and
#     declared_subs are keyed by the BARE name (plus a package), so `Foo::init`
#     read as a string even with `sub init` in package Foo above it — perl
#     calls (probed).
#   * the answer was position-blind.  Parser2's pre-scan registers every sub in
#     the FILE before anything is lowered, so a call site ABOVE `sub foo {…}`
#     was told the name is callable; perl, compiling top-down, does not know it
#     yet and reads the string "foo" (probed).  When the name was qualified the
#     two errors compounded into a silent wrong: the tail-position branch
#     emitted a call to a sub not yet defined, which returned EMPTY.
#
# Everything the compiler cannot place in this file — a core builtin, a
# constant, a name imported by a `use` — stays callable, which is the old
# whole-file answer.  Positions from two documents (a bundled module, an eval
# string) are not comparable, and answer callable for the same reason.
# Three-valued, and the two negatives are NOT interchangeable:
#   'yes'     — callable here.
#   'not-yet' — this FILE declares it, but BELOW this point.  Positive
#               knowledge: perl, compiling top-down, has not seen it either, so
#               the bareword is the string, wherever it sits.
#   'no'      — nothing this compiler can see.  That is an ABSENCE of
#               knowledge, not evidence: the name may be a builtin missing from
#               the table, a `goto` label, or a sub from a `require`d file.
# The ALL-CAPS call guess (DIR, FILE, MAXSIZE: filehandles or constants are
# left as calls) for a name whose callable VERDICT is already known.  A GUESS
# never outranks 'not-yet', which is positive knowledge: a `use constant PI`
# BELOW this point makes `PI` here the string perl reads (#2877).  The one
# copy both bareword sites ask.
sub _all_caps_guess_here {
  my ($name, $verdict) = @_;
  return 0 if $verdict eq 'not-yet';
  return Pl::Environment::all_caps_call_guess($name) ? 1 : 0;
}

# perl's rule for `print WORD (LIST)` (#2193): the WORD is a FILEHANDLE unless
# a sub of that name is already known -- a registered handle, or a handle-shaped
# bareword the #266 callable classifier does not call `yes` (`sub FOO {…}
# print FOO ("x")` is a call; any builtin name is a call).
sub _print_handle_before_list {
  my ($self, $e, $i) = @_;
  return 0 unless $i > 0 && $self->is_list($e->[$i + 1]);
  my $prev = $e->[$i - 1];
  return 0 unless $self->is_word($prev) && $prev->content =~ /^(?:print|printf|say)$/;
  # Only `WORD (LIST)` with WHITESPACE before the paren: perl's lexer reads
  # `print WORD(LIST)` as a CALL whatever WORD is (`print STDOUT("x")` dies
  # "Undefined subroutine &main::STDOUT"; probed 5.40.3) -- and
  # `*{"main::SEEK_SET"} = sub { 7 }; print SEEK_SET(), "\n"` prints 7.
  my $gap = $e->[$i]->next_sibling;
  return 0 unless $gap && $gap->isa('PPI::Token::Whitespace');
  my $name = $e->[$i]->content;
  my $registered = $self->has_environment && $self->environment->is_filehandle($name);
  return 0 unless $registered || Pl::Environment::fh_bareword_shape($name);
  return 0 if ($self->_bareword_callable_here($name, $e->[$i]) // '') eq 'yes';
  return 1;
}

sub _bareword_callable_here {
  my ($self, $name, $tok) = @_;
  return 'yes' if exists $self->known_no_of_params->{$name};
  return 'yes' if $self->control_flow_ops->{$name};
  # `CORE::length` / `CORE::GLOBAL::foo`: the core builtin under an explicit
  # namespace, never a sub this file could have declared.
  if ((my $core = $name) =~ s/^CORE::(?:GLOBAL::)?//) {
    return 'yes' if exists $self->known_no_of_params->{$core};
  }
  return 'no' unless $self->has_environment;
  my $env = $self->environment;
  my ($pkg, $base) = $name =~ /^(.+)::([^:]+)\z/ ? ($1, $2) : (undef, $name);
  my $site = Pl::PExpr::TokenUtils::decl_site($tok);
  # An unqualified name the CURRENT package records itself (a `use constant`,
  # its own `sub`, an import into it) resolves against THAT record, which is
  # what perl resolves it against: another package's `sub X` -- above or below
  # -- neither makes it callable here nor says "declared below" (#4795: a
  # LATER `package Bar; sub X` turned `package Foo; use constant X => ...;
  # sub get { X }` into the string "X").  The prototype table asked below is
  # per-package for such a name already (#421, `Environment::_proto_record`).
  my $cur = $env->current_package // 'main';
  my $own = !defined $pkg
         && exists(($env->pkg_prototypes->{$base} // {})->{$cur});
  my $declared_below = 0;
  for my $s (@{ $env->get_declared_subs || [] }) {
    next unless defined $s->{name} && $s->{name} eq $base;
    # A qualified call site names its package; an unqualified one stays
    # package-blind, as the prototype table it replaces here always was --
    # unless the current package records the name itself (above).
    next if defined $pkg && (($s->{package} // '') ne $pkg);
    next if $own && defined $s->{package} && $s->{package} ne $cur;
    my $before = Pl::PExpr::TokenUtils::site_precedes($s, $site);
    return 'yes' if !defined $before || $before;
    $declared_below = 1;
  }
  return 'not-yet' if $declared_below;
  # Not declared in this file at all: a prototype entry means an import or a
  # constant, which perl knows at compile time.  That table cannot answer for a
  # qualified name (it is keyed bare), so a qualified unknown is a string.
  return 'yes' if !defined $pkg && $env->has_prototype($name);
  # A `use constant` / module import of this FILE, but BELOW this point
  # (task #2871): positive knowledge, exactly like a sub declared below.
  return 'not-yet' if !defined $pkg && $env->raw_prototype($name);
  return 'no';
}

# Is the `{` after the Word TOK an ANONYMOUS HASH (#1285)?  perl's toke.c,
# after the name of a sub it KNOWS at this point, expects a term, and a brace
# in term position is the hash constructor; only a prototype with a `&` slot
# makes a block-form call (the caller tested that: `has_block_arg`), and a
# `()` prototype takes no term at all.  A name perl does not know yet (`not-
# yet`, `no`) is its indirect-object guess (`NAME {BLOCK} LIST`: a method
# call on the block's value -- perl dies "Can't locate object method"), left
# as it is; so are the builtins and keywords (map grep sort do eval print …:
# their own rules) and a method name after `->`.  #266's classifier answers
# "known here"; the prototype record answers the rest.
#   AFTER is the element behind the brace group.  A COMMA there makes a name the
# classifier does not know (#7422) an import this static reading missed: the
# indirect-object call takes its LIST without a comma.  That sub is read as one
# with no prototype, so the brace is a hash.  It is a DEFAULT, not a proof: an
# import with an unseen `&' prototype and no list (`ok lives { ... }, 'n'`) looks
# the same; it was misread before too, and the #2610 detector announces it.
sub _brace_after_name_is_hash {
  my ($self, $tok, $prev, $after) = @_;
  my $name = $tok->content // '';
  return 0 if $prev && $prev->isa('PPI::Token::Operator') && $prev->content eq '->';
  # `${NAME{KEY}}` / `@{NAME{KEY}}`: a braced deref that holds exactly a word
  # and one brace is the ELEMENT / slice of %NAME (toke.c S_scan_ident,
  # _block_word_subscript's collapse, #3864), never a call -- whatever NAME is.
  {
    my $st  = $tok->parent;
    my $blk = $st && $st->parent;
    my $c   = $blk && $blk->isa('PPI::Structure::Block') && $blk->sprevious_sibling;
    return 0 if $c && $c->isa('PPI::Token::Cast')
             && $st->schildren == 2;
  }
  (my $core = $name) =~ s/^CORE::(?:GLOBAL::)?//;
  return 0 if exists $self->known_no_of_params->{$core};
  return 0 if $self->control_flow_ops->{$core};
  return 0 if Pl::PExpr::Config::is_core_keyword($core);
  return 0 unless $self->has_environment;
  my $comma = $after && ref($after) eq 'PPI::Token::Operator'
              && $after->content =~ /\A(?:,|=>)\z/;
  return 0 if !$comma && ($self->_bareword_callable_here($name, $tok) // '') ne 'yes';
  my $proto = $self->environment->get_prototype($name);
  return 0 if ref($proto) eq 'HASH'
           && ($proto->{has_block_arg}
               || ($proto->{is_proto} && !@{ $proto->{params} || [] }));
  return 1;
}

# Is the Word TOK the WHOLE content of a parenthesised list where perl reads a
# bareword as a TERM -- the argument list of a call to a sub or method
# (`foo(n)`, `foo (n)`, `$o->m(n)`, `&foo(n)`, task #2664) or a BARE list
# (`(n)[0]`, `@l = (n)`, #1594) -- and not of a builtin or a keyword?  Read
# from the PPI tree: TOK alone in the Expression of a List, and what precedes
# the List.  With ANY_ELEMENT, TOK may be any one whole comma-separated
# element of that list.
sub _is_paren_list_term {
  my ($self, $tok, $any_element) = @_;
  return 0 unless ref($tok) && $tok->isa('PPI::Token::Word');
  if ($any_element) {
    # one whole comma-separated ELEMENT: `foo(STDERR, 1)`, `foo(1, FH)`
    for my $s ($tok->sprevious_sibling, $tok->snext_sibling) {
      return 0 if $s && !($s->isa('PPI::Token::Operator') && $s->content eq ',');
    }
  }
  else {
    return 0 if $tok->sprevious_sibling || $tok->snext_sibling;
  }
  my $expr = $tok->parent;
  # PPI wraps a foreach list's content in a plain Statement (`for my $x (W)`)
  # where a call's argument list gets a Statement::Expression.
  return 0 unless $expr && ($expr->isa('PPI::Statement::Expression')
                            || ref($expr) eq 'PPI::Statement');
  return 0 if $expr->sprevious_sibling || $expr->snext_sibling;
  my $list = $expr->parent;
  return 0 unless $list && $list->isa('PPI::Structure::List');
  my $callee = $list->sprevious_sibling;
  # A BARE list -- nothing that takes the parens as ITS argument list -- reads
  # a bareword element as a TERM exactly as a user call's argument list does
  # (#1594): `(Word)[0]`, `my @l = (Word)`, `our @ISA = (Exporter)`, a
  # code-ref call's `->(Word)`, `-(Word)`, `return (Word)`, a foreach list
  # `for my $x (Word)`.  A filetest's parenthesised operand is a HANDLE slot
  # (`-t (STDIN)`), so it is not one.
  return 1 if !$callee;
  if ($callee->isa('PPI::Token::Operator')) {
    return $callee->content =~ /\A-[A-Za-z]\z/ ? 0 : 1;
  }
  return 1 if $callee->isa('PPI::Token::Symbol');            # for my $x (…)
  return 1 if $callee->isa('PPI::Token::Word')
           && $callee->content =~ /\A(?:return|for|foreach)\z/;
  return 0 unless $callee && $callee->isa('PPI::Token::Word');
  my $name = $callee->content;
  (my $core = $name) =~ s/^CORE::(?:GLOBAL::)?//;
  return 0 if exists $self->known_no_of_params->{$core};
  return 0 if $self->control_flow_ops->{$core};
  # Any perl keyword at all, asked of the running perl: `pipe(R, W)` /
  # `socketpair(…)` are builtins absent from known_no_of_params, and their
  # bareword operands are HANDLES (io/pipe.t, s510).  A METHOD name is no
  # keyword (`$o->m(zz)`), so the question is asked of a plain call only.
  my $arrow = $callee->sprevious_sibling;
  return 0 if !($arrow && $arrow->isa('PPI::Token::Operator') && $arrow->content eq '->')
              && Pl::PExpr::Config::is_core_keyword($core);
  return 0 if $core =~ /\A(?:if|elsif|unless|while|until|for|foreach|given|when
                           |return|my|our|local|state|sub|and|or|not|xor
                           |qw|eq|ne|lt|gt|le|ge|cmp|x|print|say|printf)\z/x;
  return 1;
}

# THE TWO SITES THAT READ AN UNPLACEABLE BAREWORD AS A VALUE — the
# binary-only-operator branch and the end-of-expression branch of
# handle_subcalls — mark the token HERE, so they cannot drift apart (rule 11).
#
# The default is perl's: under `no strict subs` a name that is not callable at
# this point is its own text, which is what `_bareword_string` emits.
#
# A PACKAGE-QUALIFIED name is the exception, and the reason is structural, not
# a guess: neither table this compiler consults crosses a `use`.  `declared_subs`
# holds only THIS file's subs, and the prototype table is keyed by the BARE name
# (#421) and only imports names the export scan could read plus `()`-prototypes
# (#365).  So `no` for `Foo::bar` means "this compiler cannot see into package
# Foo", never "perl would not find a sub there" — and answering the STRING made
# `my %h = (b => JSON::PP::true)` store the text "JSON::PP::true" where perl
# stores a JSON::PP::Boolean (#1996; under `use strict` the same file is
# already right, because `$strict_call_bop` below reads it as a call).
#
# The question therefore goes to the IMAGE, exactly as #266's `no` verdict
# already does for a bareword standing alone as a whole statement
# (`Parser2::_rewrite_bareword_stmt` -> `p-bareword-value`): call the sub if one
# exists at that name, else answer perl's string.  Both outcomes are perl's.
#
# An UNQUALIFIED name asks the image too, in `no strict subs` code (s552c,
# #6695): #266's measured cases -- `print "x=", nosuch;`, `@ISA = (Exporter)`
# -- still print their text (no sub of that name exists at run time), and a
# sub an import installs at BEGIN through a glob, which no table here sees
# (Types::Standard's `Bool`), is CALLED in a list element / a hash or anon
# constructor value / a call argument / `print`'s and `return`'s list / a
# binary operand, as the lone scalar position (#6148) already called it:
# `has x => (isa => Bool)` under a `use Moo` the unit cannot see turn strict
# on handed Moo the string "Bool".  Under `use strict subs` the call reading
# is unchanged (_image_answers_bareword answers no).
#
# What stays a STRING, and why:
#   * `not-yet` — POSITIVE knowledge that this file declares the name BELOW, so
#     perl provably does not know it here either;
#   * an unqualified name whose glob this unit assigns in a statement that
#     provably runs at RUN time (`*rt = \&real2;` at file scope:
#     _unit_assigns_glob_at_run_time) — the image would hold that sub when
#     the word runs, perl compiled the word before it existed;
#   * a word autoquoted by the operator to its right, `=>` and `->`, which perl
#     quotes whatever the name means;
#   * a trailing-`::` name (`Foo::Bar::`), which is always a string in perl.
#
# AND THE ONE PLACE A `no` WORD WOULD STILL BECOME A CALL (#6148).  Two guesses
# in handle_subcalls kept an unplaceable bareword a CALL because PCL's name
# knowledge is incomplete: an ALL-CAPS word ("a constant or a handle"), and a
# word with no operator before it (`my $y = Foo;`, `use M ZERO, ONE;`,
# `use M Pronk;`, `return Foo`).  A call of a sub that does not exist dies,
# where perl -- which knows every sub at that point -- reads the word as its
# own string.  So in `no strict subs` code the word asks the IMAGE, the answer
# the sole paren argument (#2664), the bare paren list (#1594) and the
# statement site (#1249(7)) already take: the sub when one exists at run time
# (an import past the export scan, a constant: still CALLED), else perl's
# string.  In a `use` import list the image is exact: the list runs at compile
# time, when only the subs above it exist.  A HANDLE slot reads the marked word
# as the handle it reads a call form as (`_bareword_slot_word`'s third shape
# here; `%p-fh-arg`'s image arm in the runtime).  Under `use strict subs` an
# undeclared bareword does not compile in perl, so the call stays (rule 9).
# Is `strict 'subs'` in force at this word?  THE ONE strict question of the
# bareword rule, read by SOURCE POSITION (#6621: a `use strict` further down
# the file, or in another block, says nothing about a word above it).  A parse
# with no parser behind it (a unit test, a tool) has no regions: no.
sub _strict_subs_here {
  my ($self, $tok) = @_;
  return 0 if !$self->has_parser;
  return Pl::Parser::lexical_region_at_token($self->parser->lex_home, $tok,
                                             '_strict_subs');
}

sub _image_answers_bareword {
  my ($self, $tok) = @_;
  # No environment, no program: a PExpr parsing a bare token list (a unit
  # test, a tool) knows neither the pragmas nor the image it would ask, so the
  # word keeps the call reading it had before #6148 (expr-01.t's zero-argument
  # paren-less call).  Every compile path hands its environment on.
  return 0 if !$self->has_environment;
  return 0 if $self->_strict_subs_here($tok);
  # Only a NAME can name a sub: PPI's one-token `-bareword` (perl's string at
  # any strictness) is decided by the emitter's own `-WORD` rule.
  return 0 if !ref($tok)
           || $tok->content !~ /\A[^\W\d]\w*(?:(?:::|')[^\W\d]\w*)*\z/;
  my $next = $tok->can('snext_sibling') ? $tok->snext_sibling : undef;
  return 0 if $next && $next->isa('PPI::Token::Operator')
           && ($next->content eq '->' || $next->content eq '=>');
  # A LABEL slot (`goto AGAIN`, `last OUTER`, `next LINE`, `redo X`): the
  # word is a label, which the loop-control lowering reads from the call form.
  my $prev = $tok->can('sprevious_sibling') ? $tok->sprevious_sibling : undef;
  return 0 if $prev && $prev->isa('PPI::Token::Word')
           && $prev->content =~ /\A(?:goto|last|next|redo|dump)\z/;
  return 1;
}

# A FRESH Word carrying the image mark, never the shared PPI token: the verdict
# is this parse's, and a later parse of the same statement (after a nested `sub
# inner` is registered) answers `yes` and must build the call from an unmarked
# Word (parser2-01.t row 164).
sub _image_bareword_token {
  my ($tok) = @_;
  my $w = PPI::Token::Word->new($tok->content);
  $w->{_bareword_runtime} = 1;
  return $w;
}

# $e->[$i] is a Word.  When it stands ALONE behind a unary minus written as a
# token of its own (`(- base, 1)`; PPI lexes `use M 1.0 -base, ...` that way
# too, an operator being due after the number), and is no sub known here, perl
# reads the string "-NAME" under strict as well: op.c clears OPpCONST_STRICT
# under OP_NEGATE.  Returns the token that says so, else undef.  A word nothing
# here can place is asked of the IMAGE (a sub installed through a glob is still
# called).  ONE site for both readers below, the word before a binary operator
# and the word at the end: each kept a CALL where its strict or ALL-CAPS guess
# won.  A `=>` / `->` after the word is the pair's / the method call's.
sub _negated_bareword_token {
  my ($self, $e, $i) = @_;
  return undef if $i < 1 || !$self->has_environment;
  return undef if ($self->is_token_operator($e->[$i - 1]) // '') ne '-';
  return undef if $i > 1 && !$self->is_token_operator($e->[$i - 2]);
  if ($i < $#$e) {
    my $next_op = $self->is_token_operator($e->[$i + 1]) // '';
    return undef if $next_op eq '=>' || $next_op eq '->'
                 || !$self->_is_binary_only_op($e->[$i + 1]);
  }
  my $tok  = $e->[$i];
  my $name = $tok->content;
  # `- -word`: the inner `-word` is its own string already.
  return undef if $name =~ /\A-/ || Pl::PExpr::Config::is_core_keyword($name);
  my $verdict = $self->_bareword_callable_here($name, $tok);
  return undef if $verdict eq 'yes';
  return _image_bareword_token($tok) if $verdict eq 'no';
  # Declared BELOW: the source token keeps its place, which that answer needs.
  $tok->{_bareword_string} = 1;
  return $tok;
}

# Does the UNIT this token sits in assign the word's glob at RUN time
# (Pl::Parser::run_time_glob_names)?  The image answers when the word RUNS,
# perl answered when it was COMPILED: `*rt = \&real2; print rt . "!"` holds a
# sub named rt by then, and perl prints "rt!".  The set is computed once per
# document and kept on it.  A token outside any document (a unit test's bare
# token list) has no unit: no.
sub _unit_assigns_glob_at_run_time {
  my ($tok) = @_;
  return 0 if !ref($tok) || !$tok->can('top');
  my $top = $tok->top;
  return 0 if !$top->isa('PPI::Document');
  $top->{_pcl_run_time_globs} //= Pl::Parser::run_time_glob_names($top);
  (my $bare = $tok->content) =~ s/\A.*(?:::|')//;
  return $top->{_pcl_run_time_globs}{$bare} ? 1 : 0;
}

sub _mark_unplaceable_bareword {
  my ($self, $tok, $name, $verdict, $next_op) = @_;
  if ($verdict eq 'no'
      && !(defined $next_op && ($next_op eq '=>' || $next_op eq '->'))
      && ($name =~ /::[^\W\d]\w*\z/
          || ($self->_image_answers_bareword($tok)
              && !_unit_assigns_glob_at_run_time($tok)))) {
    $tok->{_bareword_runtime} = 1;
    return;
  }
  $tok->{_bareword_string} = 1;
  return;
}

# THE reading of a bareword in the `*` (filehandle) slot of a prototyped call
# — `open FH, …`, `opendir DH, …`, and a user `sub fh (*) {…}` alike.
#
# perl's rule, probed against 5.40.3 — and the two halves of the `*` family do
# NOT agree, which is the whole reason this reads the prototype record and not
# just the word:
#   * for a BUILTIN handle slot the bareword is ALWAYS the handle, even when a
#     sub of that name is declared: `sub FILE1 () {42}; tell FILE1` is -1, the
#     unopened handle, not 42 (t/comp/parser.t's very shape);
#   * for a USER `(*)` sub a DECLARED name is CALLED (`sub FOO {…}; fh FOO`
#     is `fh("FOO-called")`), and any other bareword arrives as its NAME in a
#     plain string — even when the handle is open (`open(G,…); fh G` is
#     SCALAR "G", never a glob).
#
# The two also differ in what PCL must EMIT, because the consumers differ: a
# builtin slot is a runtime macro that quotes the bareword itself
# (`%p-fh-arg`), so the node stays a Word and the name is registered as a
# handle; a USER sub's argument list quotes nothing, so the bareword reached
# SBCL as an unbound variable and killed the run (#495 shape (a)) — it becomes
# the string perl passes.  The discriminator is `min_params`, which only a
# DECLARED prototype carries (Pl::Environment's builtin table has none — the
# same test `_proto_max_args` uses).
sub _read_star_slot_bareword {
  my ($self, $sub_name, $c_ids) = @_;

  my $proto = $self->environment->get_prototype($sub_name);
  return if !$proto || !$proto->{is_proto} || !@{$proto->{params}};
  return if ($proto->{params}[0]{proto_type} // '') ne '*';

  my ($name_id, $name_node, $from_funcall)
      = $self->_bareword_slot_word($c_ids->[0]);
  return if !defined $name_id;

  my $name = $name_node->content;
  # ALL-CAPS is asked of the NAME, not of the qualifier (#491) — the same
  # widening the print `:fh` site takes.  Without it `opendir main::DH, …`
  # stayed a funcall and reached the runtime as the STRING "main::DH" while
  # `readdir(main::DH)` reached it as a SYMBOL: the dirhandle was registered
  # under one key and read under another, so readdir silently returned nothing
  # (probed vs perl s443f; the PARENTHESISED `opendir(…)` spelling arrives by
  # a different route and is NOT fixed here).
  return if !Pl::Environment::fh_bareword_shape($name);

  if (defined $proto->{min_params}) {
    # perl CALLS a declared name in a USER sub's `*` slot — the builtin half
    # below must NOT ask this (see the probe in the header).
    return if $self->_bareword_callable_here($name, $name_node) eq 'yes';
    my $str = PPI::Token::Quote::Single->new("'$name'");
    $c_ids->[0] = $self->make_node($str);
  } elsif ($from_funcall) {
    # An EXPR slot — `stat` and `lstat`, the two members of this table whose
    # bareword slot is an expression — CALLS a declared sub, where every other
    # builtin here keeps the handle: `sub SPATH {"/etc/passwd"} stat SPATH` is
    # 13 elements while `sub FILE1 () {42} tell FILE1` is -1, the unopened
    # handle named "42" (probed 5.40.3 with the warning TEXT as the
    # discriminator — #1044's three-rule model).  The FACT is the table's
    # `expr_slot` flag; this consumes it generically.
    return if $proto->{expr_slot}
           && $self->_expr_slot_keeps_call($name, $name_node);
    # A builtin handle slot, and the word was classified as a CALL: unwrap it
    # to the bareword the runtime's `%p-fh-arg` quotes, and register the name.
    # An arg that is ALREADY a Word needs neither — and must not be
    # re-registered, because `add_filehandle` re-stamps the SCOPE LEVEL and a
    # `{ close WRITER; }` inside a block would then take the handle out of the
    # table when the block pops (measured: io/pipe.t's later `pipe(READER,
    # WRITER)`).
    $c_ids->[0] = $name_id;
    delete $name_node->{_bareword_runtime};
    $self->environment->add_filehandle($name);
  }
}

# THE two shapes a BAREWORD argument arrives in, unwrapped once: a plain Word
# — which happens when the name is ALREADY a registered handle, so
# `handle_subcalls` left it alone — or a zero-param funcall with exactly one
# child, the usual classification of a bareword the compiler cannot place.
# Returns (name-id, Word node, came-from-a-funcall) or the empty list.
#
# A THIRD shape counts as the funcall one: a Word `handle_subcalls` marked
# `_bareword_runtime` -- a package-QUALIFIED name it could not place (#4762:
# `my $y = Foo::nob;` is perl's string, asked of the image).  It is the same
# "unplaceable bareword" fact, so a handle slot takes it as the HANDLE exactly
# as it takes the funcall, and the taker clears the mark (`open Q::FH, ...`,
# `opendir(Q::D, ...)`, `-f Q::FH` were spelled `(p-bareword-value "Q::FH")`
# and readdir read nothing -- found by s537a's own corpus-diff).
#
# Two slots ask: the `*`-slot post-process above, and the filetest operand
# below.  They are the same two shapes for the same reason, so they share one
# unwrap rather than carrying two copies of it (CLAUDE.md rule 11).
sub _bareword_slot_word {
  my ($self, $id) = @_;
  my $first = $self->get_a_node($id);
  return ($id, $first, $first->{_bareword_runtime} ? 1 : 0)
    if ref($first) eq 'PPI::Token::Word';
  return () if !$self->is_internal_node_type($first)
            || ($first->{type} // '') ne 'funcall';
  my $kids = $self->get_node_children($id);
  return () if @$kids != 1;
  my $n = $self->get_a_node($kids->[0]);
  return () if ref($n) ne 'PPI::Token::Word';
  return ($kids->[0], $n, 1);
}

# THE reading of a BAREWORD in a FILETEST's operand slot, which is the other
# face of the `expr_slot` rule above: perl CALLS a declared sub there and
# treats anything else as a FILEHANDLE NAME (`-e NOPE` with nothing named NOPE
# is EBADF and warns "-e on unopened filehandle NOPE"; `sub SPATH {…} -e SPATH`
# calls the sub).  `stat`/`lstat` reach that answer through the `*`-prototype
# post-process because they are FUNCALLS; a filetest is an OPERATOR with no
# prototype record, so its operand asks here — the same unwrap, the same
# classifier, no second name test.
#
# WHAT IT REPLACES: the discriminator used to be "is this bareword a handle
# REGISTERED IN THIS FILE", so `-e NOPE` compiled to a CALL and died unless
# some other statement in the same file had already put NOPE in a handle slot.
# Inside a string eval there is no such statement, which is why
# `t/op/stat_errors.t` — 29 ops x 11 arguments, every argument a bareword,
# every call an `eval "$op $arg"` — could never reach the runtime at all
# (task #1231).
#
# The gate stays `fh_bareword_shape` (ALL-CAPS) although perl answers HANDLE
# for a bareword of ANY case here (probed: `-e nope` is EBADF too, even under
# `use strict`).  #266's asymmetry is the reason: PCL's compile-time name
# knowledge is INCOMPLETE, and an absence of knowledge must keep answering
# CALL, which fails loudly, rather than a handle name, which fails silently
# as EBADF.  A lower-case bareword here is the accepted residue.
#
# The value is the operand id to use — the caller's own when nothing applies.
sub _expr_slot_bareword_operand {
  my ($self, $operand_id) = @_;
  my ($name_id, $name_node, $from_funcall)
      = $self->_bareword_slot_word($operand_id);
  return $operand_id if !defined $name_id || !$from_funcall;
  my $name = $name_node->content;
  return $operand_id if !Pl::Environment::fh_bareword_shape($name);
  return $operand_id if $self->_expr_slot_keeps_call($name, $name_node);
  delete $name_node->{_bareword_runtime};
  return $name_id;
}

# THE expr-slot question, asked once by both faces of the rule (the filetest
# operand above and `_read_star_slot_bareword`'s `stat`/`lstat` half): does a
# bareword in one of these slots STAY a call?
#
# Yes when a sub of that name is callable at this point — perl's own rule.
#
# And yes in EVAL-STRING mode whatever the name looks like, because there the
# compiler's answer is not authoritative: the fragment is transpiled without
# the enclosing program's sub table, so every bareword looks unplaceable and
# reading them all as handle names would turn `eval "-e SPATH"` — a DECLARED
# sub — into an unopened handle.  The call form survives to `%p-fh-arg`'s
# `:expr-slot` arm instead, which expands INSIDE the eval, in the image where
# `pl-SPATH` either exists or does not.  ONE rule, asked at whichever moment
# can answer it.
sub _expr_slot_keeps_call {
  my ($self, $name, $name_node) = @_;
  return 1 if $self->has_parser && $self->parser->eval_mode;
  return $self->_bareword_callable_here($name, $name_node) eq 'yes' ? 1 : 0;
}

# THE reading of a lone BAREWORD as an ARRAY subscript (#5463, #246).  perl
# autoquotes a bareword in a HASH subscript only; in an array subscript the
# word is an EXPRESSION, and #266's classifier reads it there exactly as it
# reads a bare word anywhere else:
#   yes     -- a builtin (on `$_` where it defaults: `$a[length]`, `$a[shift]`
#              in a sub), a constant, a sub declared above: the CALL;
#   not-yet -- this file declares the name BELOW: perl's string ("later"
#              numifies to index 0);
#   no      -- nothing this compiler can see: the IMAGE answers
#              (`p-bareword-value`: the sub if one exists, else the string).
#              That is also the whole eval-text answer, where the enclosing
#              program's subs exist at run time and in no table here (#246:
#              `eval q{$a[two_idx] = 1}` wrote $a[0]; the ALL-CAPS call guess
#              this replaces answered constants only, and died where perl
#              reads a string).
# The old predicate quoted everything but a constant or a declared sub, so a
# BUILTIN -- `$a[length]`, `$bins[shift]`, `$a[abs]` -- read and wrote $a[0].
# A `-NAME` word is parsed: the negation machinery decides it
# (`_split_negated_call_words`: the negated call, or perl's "-NAME" string).
# Returns the node id of the string / the image's answer, or undef: parse the
# word as the expression it is.  Two sites ask, the code path
# (_parse_subscript_ix) and the interpolation path
# (StringInterpolation::_interp_reparse, "$b[length]" -- which used to parse
# every word as a call and died on "$b[nosuch]"); SITE is the token whose
# position the declaration order is read at (the string, for the latter).
sub _array_subscript_word_node {
  my ($self, $tok, $site) = @_;
  my $name = $tok->content // '';
  return undef if $name =~ /\A-/;
  # A core FUNCTION the arity table lacks (`study`, `getppid`) is still the
  # language's, never a string: parsed, as the statement site keeps it a call.
  return undef if Pl::PExpr::Config::is_core_keyword($name);
  # No environment (an analysis-only parse): the old fallback, the string.
  return $self->make_node(PPI::Token::Quote::Single->new("'$name'"))
    if !$self->has_parser;
  my $verdict = $self->_bareword_callable_here($name, $site // $tok);
  return undef if $verdict eq 'yes';
  return $self->make_node(PPI::Token::Quote::Single->new("'$name'"))
    if $verdict eq 'not-yet';
  # A FRESH token carries the mark, never the shared PPI Word (a re-parse of
  # the same statement may answer differently: `_is_paren_list_term`'s arm).
  my $w = PPI::Token::Word->new($name);
  $w->{_bareword_runtime} = 1;
  return $self->make_node($w);
}

# The ONE answer to "does this LONE subscript token autoquote, and to what
# text?" -- for a HASH subscript (an array subscript's Word is
# `_array_subscript_word_node`'s).  The expression path asks it
# (_parse_subscript_ix); the interpolation path's twin is
# StringInterpolation::_interp_hash_key.
sub _subscript_autoquote_text {
  my ($self, $tok, $is_array) = @_;
  my $ref = ref($tok);
  if ($ref eq 'PPI::Token::Word') {
    return undef if $is_array;
    # perl autoquotes an IDENTIFIER: a qualified name callable here
    # (`$h{Foo::bar}`, `$h{-Foo::bar}`) is evaluated (#4701).
    return undef if $self->_qualified_word_callable($tok);
    return $tok->content;
  }
  # `$h{-f}`: perl autoquotes a `-BAREWORD` HASH key, so this is the string
  # "-f".  A SINGLE-letter one arrives from PPI as the FILETEST operator token,
  # so the Word case never saw it and the key came out EMPTY — the filetest ran
  # on $_ instead — while `$h{-foo}` and `$h{-1}`, which tokenize differently,
  # were always right (probed).  Same root as the fat-comma case in
  # cleanup_for_parsing (task #234).  An ARRAY subscript is not autoquoted in
  # perl, so it keeps evaluating.
  return $tok->content
    if !$is_array && $ref eq 'PPI::Token::Operator'
       && $tok->content =~ /^-[A-Za-z]$/;
  return undef;
}

sub _parse_subscript_ix {
  my ($self, $ix, $is_array) = @_;
  my @sig = grep { !$_->isa('PPI::Token::Whitespace') } @$ix;
  # A native Subscript wraps its content in a Statement::Expression; a brace
  # PPI mis-tagged as a Block (re-blessed to Subscript by the implicit-arrow
  # retag, or the KV-slice Block forms) wraps it in a plain Statement.  A
  # lone bareword autoquotes in both — Perl's rule is positional.
  if (@sig == 1 && ($sig[0]->isa('PPI::Statement::Expression')
                    || ref($sig[0]) eq 'PPI::Statement')) {
    my @ekids = grep { !$_->isa('PPI::Token::Whitespace') } $sig[0]->children();
    if (@ekids == 1) {
      if ($is_array && ref($ekids[0]) eq 'PPI::Token::Word') {
        my $id = $self->_array_subscript_word_node($ekids[0]);
        return $id if defined $id;
        # else: callable here -- parse the word as the call it is, below
      } else {
        my $q = $self->_subscript_autoquote_text($ekids[0], $is_array);
        if (defined $q) {
          my $str_tok = PPI::Token::Quote::Single->new("'$q'");
          return $self->make_node($str_tok);
        }
      }
    }
  }
  return $self->parse($ix);
}

sub make_node {
  my $self      = shift;
  my $node      = shift;

  my $node_tree = $self->node_tree();
  return $node_tree->add_node($node);
}

sub add_child_to_node {
  my $self      = shift;
  my $node_id   = shift;
  my $child_id  = shift;

  die "Tried to add child to non-numeric node ID ($node_id)"
      if ! looks_like_number($node_id);
  die "Tried to add non-numeric child ($child_id) to node ID $node_id"
      if ! looks_like_number($child_id);

  my $node_tree = $self->node_tree();
  $node_tree->add_child_id($node_id, $child_id);
}

# Attach the node at $child_id under $node_id — SPLICING ITS CHILDREN IN
# instead when it is an internal node of $flat_type (a `progn` of
# comma-separated slice keys/indices; a `string_concat` of interpolation
# parts), so they become $node_id's own children.  The one copy of the
# flatten idiom the postfix-`->` loop spelled seven times (#387 family 3,
# s413); once per reduction, never per token.
sub add_child_flattening {
  my ($self, $node_id, $child_id, $flat_type) = @_;
  my $n = $self->get_a_node($child_id);
  if ($self->is_internal_node_type($n) && $n->{type} eq $flat_type) {
    $self->add_child_to_node($node_id, $_) for @{ $self->get_node_children($child_id) };
  } else {
    $self->add_child_to_node($node_id, $child_id);
  }
  return;
}

# The KV-slice node for `%X[…]` / `%X{…}` and their `%{REF}[…]` / `%{REF}{…}`
# twins: a $type node whose first child is the (already parsed) base and
# whose remaining children are the parsed indices/keys of $term (Constructor
# or Block), comma list flattened.  Returns the node; the caller splices it
# into the operand list (the splice width differs per shape).  Same family.
sub _kv_slice_node {
  my ($self, $type, $base_id, $term) = @_;
  my ($node, $id) = $self->make_node_insert($type);
  my @ix    = $term->children();
  # The lone-bareword subscript rule is POSITIONAL in perl and knows nothing
  # about the sigil: `%h{i}` autoquotes the key exactly as `$h{i}` does, and
  # `%a[i]` evaluates it exactly as `$a[i]` does.  This site used to call
  # parse() directly -- the third copy of the subscript path, and the one that
  # never got the autoquote -- so every kv-slice spelling (`%h{k}`, `%$r{k}`,
  # `%{$r}{k}`, `$r->%{k}`, `delete %h{k}`) compiled the key as a SUB CALL
  # (s473t1: perl-tests/kvhslice.t:53 `scalar %h{i}`).  The access kind is
  # already in $type, which is what is_arr_braces computed at the call site.
  my $ix_id = $self->_parse_subscript_ix(\@ix, $type eq 'kv_slice_a_acc' ? 1 : 0);
  $self->add_child_to_node($id, $base_id);
  $self->add_child_flattening($id, $ix_id, 'progn');
  return $node;
}

# A `prefix_op` node: operator token $op_tok (a PPI token — a Cast, an
# Operator, `not`) applied to the already-parsed operand at $operand_id.
# Returns the node.  The operand is parsed BEFORE the call by every caller,
# which keeps node-id allocation order — and so the emission — identical
# to the hand-rolled sites this replaced (#387 family 4, s413).
sub _prefix_op_node {
  my ($self, $op_tok, $operand_id) = @_;
  my ($node, $id) = $self->make_node_insert('prefix_op');
  $self->add_child_to_node($id, $self->make_node($op_tok));   # operator
  $self->add_child_to_node($id, $operand_id);                 # operand
  return $node;
}

# STACKED FILETESTS are the `_`-chain, not a nest (perldoc -f -X):
#
#     -f -w -x $file   ==   -x $file && -w _ && -f _
#
# The RIGHTMOST test runs first on the real operand; each earlier test then
# re-uses the stat buffer `_`, `&&`-short-circuited, so a false inner value IS
# the result.  Nesting them instead (`-f` applied to `-d`'s "1"/undef) is
# SILENT WRONG and answers the opposite of perl on the common case:
# `-e -f "/etc/passwd"` is 1 in perl, undef nested.
#
# The prefix loop above already reduces a consecutive prefix run RIGHTMOST
# first, so this is called once per outer filetest with the inner run already
# reduced.  The discriminator is a mark on the node the inner reduction left:
# only a filetest reduction of ours chains, so `-f $x` (nothing to chain to),
# `! -e $f` (the `!` node is unmarked) and `-e $t` where `$t` merely holds a
# filetest's VALUE all keep today's shape — which is what perl does too
# (probed: `my $t = -f "/etc/passwd"; -e $t` is FALSE, no stacking).
#
# Returns the chain node, or undef when this is not a stacked filetest and the
# caller should build the ordinary prefix node.
sub _filetest_prefix_node {
  my ($self, $op_tok, $op_name, $post, $operand_id) = @_;
  return undef unless ($op_name // '') =~ /^-[A-Za-z]$/;

  # A bareword operand is a FILEHANDLE NAME unless a sub of that name is
  # callable here — the EXPR-slot rule `stat`/`lstat` get from the `*`
  # prototype (task #1231; see `_expr_slot_bareword_operand`).
  $operand_id = $self->_expr_slot_bareword_operand($operand_id);

  # Innermost filetest of a run: ordinary node, but marked so an enclosing
  # filetest knows to chain onto it rather than consume its value.
  if (! $self->_is_filetest_reduction($post)) {
    my $node = $self->_prefix_op_node($op_tok, $operand_id);
    $self->node_tree->set_metadata($self->id_of_internal_node($node),
                                   'filetest_reduction', 1);
    return $node;
  }

  # `INNER && -X _` — built by re-parsing the documented spelling, so the
  # ordinary `&&` and filetest machinery lowers it (rule 11: no new emission
  # case, and `p-&&`'s value semantics already carry the false value through).
  # `_` is a PPI::Token::Magic, NOT a Word — that is how the lexer spells it
  # (`PPI::Document->new(\"-f _")` gives Operator + Magic), and it is what
  # makes the stat-cache filehandle emit as the bare symbol `_` instead of the
  # string "_" that handle_subcalls turns an unknown bareword into.
  my $chain_id = $self->parse([ $post,
                                PPI::Token::Operator->new('&&'),
                                PPI::Token::Operator->new($op_name),
                                PPI::Token::Magic->new('_') ]);
  $self->node_tree->set_metadata($chain_id, 'filetest_reduction', 1);
  return $self->make_subtree_item($chain_id);
}

sub _is_filetest_reduction {
  my ($self, $item) = @_;
  return 0 unless defined $item && $self->is_internal_node_type($item);
  return $self->node_tree->get_metadata($self->id_of_internal_node($item),
                                        'filetest_reduction') ? 1 : 0;
}

# THE reduction step of parse()'s postfix loop (#387 family 4, s413): the
# operand list element BEFORE position $$i (the PRE of `PRE -> NXT …`) is
# replaced by $node, the $width elements from $$i on are removed, and $$i
# steps back onto the new node so the loop re-examines it — a postfix chain
# (`$x->[0]->{k}->m()`) reduces one link per iteration.  The caller `next`s.
sub _reduce_pre {
  my ($e, $i, $node, $width, $start) = @_;
  # $start (#1620): the index the reduction consumed FROM — $$i-1 by default,
  # but the arrow arms pass the start of the scalar-deref cast run that
  # _arrow_invocant folded into the invocant, so those cast tokens go with it.
  $start = $$i - 1 if !defined $start;
  $e->[$start] = $node;
  splice @$e, $start + 1, ($$i - $start - 1) + $width;
  $$i = $start;
  return;
}

# `WORD BLOCK LIST…` / `sort NAME LIST…` / `sort $cmp LIST…` (#387 family 8,
# s413): everything after the two head elements at $i, $i+1 is the call's
# LIST — parsed as a comma list, each item attached to $top_id, and the whole
# run from $i replaced by $top_node; with nothing after the head the two
# elements are replaced in place.  Once per block-form call.
# Is WORD, the first thing after `sort` (bare or inside its parentheses), the
# SUBNAME comparator?  Not a builtin, not a keyword, not CORE::, and -- perl's
# rule -- not when the next token is `->`: then WORD is a CLASS that starts
# the LIST (`sort K->new->names`, #3403).  ONE predicate for both forms.
# The head of a call the COMPILER builds (an anonymous sub's attribute or
# prototype registration): it names the RUNTIME's operator, so it carries the
# same `_core_qualified` marker the `CORE::NAME` spelling leaves -- a call the
# program spells with a non-keyword name is the program's sub (#1611,
# ExprToCL::source_call_is_builtin), and this one must not become one.
sub _runtime_op_word {
  my $w = PPI::Token::Word->new($_[0]);
  $w->{_core_qualified} = 1;
  return $w;
}

sub _sort_word_is_subname {
  my ($self, $comp_name, $after) = @_;
  return 0 if exists $self->known_no_of_params->{$comp_name};
  return 0 if $comp_name =~ /^(?:CORE|my|our|local|sub|if|else|elsif|unless|while|until|for|foreach|do|return|use|package|BEGIN|END|not|and|or|eq|ne|lt|gt|le|ge|cmp|x)$/ || $comp_name =~ /^CORE::/;
  return 0 if $after && $after->isa('PPI::Token::Operator') && $after->content() eq '->';
  return 1;
}

# Is TOK, the first thing after `sort` (bare or inside its parentheses), the
# SUBREF comparator of `sort SUBREF LIST`?  perl's grammar is `LSTOP indirob
# listexpr` with `indirob: scalar`, and perl takes the scalar for the indirob
# exactly when what FOLLOWS it starts a term (toke.c, case '$': the one rule
# for every list operator's indirect-object slot, print's filehandle
# included).  An infix operator, a comma or nothing makes the scalar the
# first element of the LIST: `sort $text =~ /re/g`, `sort $n > 0 ? A : B`,
# `sort $p, $q`, `sort $x;` (#5510 -- each took the scalar as the comparator:
# a drop, a raw `NIL is undefined`, or the first element silently gone).
# ONE predicate for the two forms, and the filehandle slot's own two halves
# (_is_scalar_fh_token, _is_print_term_start) -- no second answer.
sub _sort_scalar_is_comparator {
  my ($self, $tok, $after) = @_;
  return 0 unless $self->_is_scalar_fh_token($tok);
  return 0 unless defined $after;
  return $self->_is_print_term_start($after) ? 1 : 0;
}

# The comparator node of `sort $subref LIST` (bare and parenthesised): an
# inline lambda over the sort's pair whose one child is the scalar;
# ExprToCL's scalar_cmp arm resolves it at run time.
sub _sort_scalar_comparator {
  my ($self, $sort_word, $tok) = @_;
  my($lambda_node, $lambda_id) = $self->make_node_insert('inline_lambda');
  $lambda_node->{params}     = $self->_sort_pair($sort_word);
  $lambda_node->{body_cl}    = 'nil';
  $lambda_node->{for_func}   = 'sort';
  $lambda_node->{scalar_cmp} = 1;  # flag: scalar comparator
  my $scalar_ids = $self->parse_list($self->cleanup_for_parsing([$tok]));
  $self->add_child_to_node($lambda_id, $scalar_ids->[0]) if @$scalar_ids;
  return $lambda_id;
}

sub _take_rest_as_args {
  my ($self, $e, $i, $top_id, $top_node) = @_;
  if ($i + 2 < scalar(@$e)) {
    # The argument run of a paren-less list operator (block-form grep/map/
    # sort, a (&@)-prototype sub, `sort NAME LIST`) ends where every other
    # paren-less list operator's does: before a same-level and/or/xor
    # (`grep { $_ > 1 } (1,2,3) or print` — the `or` is the STATEMENT's,
    # perl-probed; this copy used to swallow it, a silent wrong) and before
    # a ':' that closes an ENCLOSING ternary (`$c ? grep { … } @a : ()` —
    # swallowing `: ()` orphaned the colon and dropped the statement).
    # Same rule, same helper, as the operator-loop list-op path.
    my $end = $self->_listop_arg_ceiling($e, $i + 2, $#$e);
    my @rest = @$e[$i + 2 .. $end];
    my $rest_list = $self->cleanup_for_parsing(\@rest);
    my $rest_ids  = $self->parse_list($rest_list);   # usually one element
    $self->add_child_to_node($top_id, $_) for @$rest_ids;
    splice @$e, $i, $end - $i + 1, $top_node;
  } else {
    splice @$e, $i, 2, $top_node;
  }
  return;
}

# The last index of the operand of the loose prefix `not` whose operand starts
# at $s: everything up to the next operator at least as loose as `not` itself
# (and/or/xor).  A ternary's `:` ends it too, unless a `?` opened inside it:
# `$c ? not 0 : 5` is `$c ? (not 0) : 5` (#3850, YAML::PP's t/lib Test.pm) --
# `:` is a marker with no operator number, so the loose-operator test never
# stops at it.  A comma does not end it: `not $a, $b` is not($a, $b).
sub _not_operand_end {
  my ($self, $e, $s) = @_;
  my $q_nest = 0;
  my $end    = $s;
  for (; $end < $#$e; $end++) {
    my $nx = $e->[$end + 1];
    my $op = $self->is_token_operator($nx) // '';
    $q_nest++ if $op eq '?';
    last if $op eq ':' && $q_nest-- == 0;
    next if ($self->is_token_operator($e->[$end + 2] // '') // '') eq '=>';  # a key
    my $info = $self->op_info($nx);
    last if $info && $info->{no} && $info->{prec} <= $self->precedences->{not}{prec};
  }
  return $end;
}

# Is the `not` at index $i of a run whose paren groups are already tree_val
# nodes a CALL?  toke.c's KEY_not answers FUNC1 when a `(` follows and the
# loose NOTOP otherwise: `not($x) || 1` is `(not $x) || 1`, whatever comes
# after the group.
sub _is_not_call {
  my ($self, $e, $i) = @_;
  my $next = $e->[$i + 1];
  return ref($next) && $self->is_internal_node_type($next)
      && ($next->{type} // '') eq 'tree_val';
}

# Is this token an operator that can ONLY be binary — one that cannot begin a
# term?  The complement is small and fixed: the prefix-capable operators
# (`+ - ! ~ ~. \ not ++ --`), every Cast (`@ $ % & *` as a deref sigil) and the
# filetests (`-e`, `-f`, …).  ONE reading of that fact (rule 11): the
# bareword-before-an-operator classifier in handle_subcalls asks it to decide
# "zero-arg call, not a call with arguments", and _listop_arg_ceiling asks it
# to decide "the argument run ended at the previous comma".  Note `,`/`=>` ARE
# binary-only by this test — a bareword before a comma is a call — so the
# ceiling excludes the separators itself.
sub _is_binary_only_op {
  my ($self, $tok) = @_;
  my $op = $self->is_token_operator($tok);
  return 0 if !defined $op;
  return 0 if ref($tok) eq 'PPI::Token::Cast';
  state $CAN_BE_UNARY = { map { $_ => 1 }
      ('+', '-', '!', '~', '~.', '\\', 'not', '++', '--') };
  return 0 if $CAN_BE_UNARY->{$op};
  return 0 if $op =~ /\A-[A-Za-z]\z/;   # filetest
  return 1;
}

# THE argument ceiling of a paren-less list operator, over $e->[$from..$end]
# (task #343's boundary, both spellings, one copy):
#   * the run ends before the first same-level and/or/xor — perlop: those are
#     the only operators looser than the list operator's own comma;
#   * and before the first same-level ':' whose '?' is NOT within the run —
#     that ':' closes an ENCLOSING ternary, so it is the ternary's, never an
#     argument.  A nested ternary wholly inside the span keeps its ':' (the
#     depth count pairs it with its own '?').
# Returns the last argument index.  Consumers: the operator-loop list-op
# path and _take_rest_as_args (block-form grep/map/sort, (&@)-prototype
# subs, sort NAME/$scalar LIST).
sub _listop_arg_ceiling {
  my ($self, $e, $from, $end) = @_;
  my $tern_depth = 0;
  for (my $j = $from; $j <= $end; $j++) {
    my $jop = $self->is_token_operator($e->[$j]) // '';
    # A COMMA followed by an operator that cannot begin a term ends the run
    # there (task #850).  perl allows a list operator's argument list to end
    # in a comma, and then the operator applies to the CALL: `substr $x, 0,
    # 1, = "Z"` is `(substr $x,0,1,) = "Z"` and `ok f(), 'd', || _diag $!` is
    # `(ok f(),'d',) || _diag $!` (both probed 5.40.3, both real perl-suite
    # lines).  Without this the operator was swallowed INTO the argument run,
    # the comma split then handed `parse` an operator with no left operand,
    # and the reducer spliced the run down to nothing — "Fell through.
    # Missing case: []", the whole statement DROPPED.  A separator does not
    # end anything (`f(1,,2)` is `f(1,2)`; parse_list skips the empty part),
    # and a unary-capable operator is an ARGUMENT — `f 5, - 7` passes -7,
    # probed — which is exactly what _is_binary_only_op already answers.
    if ($j > $from && $jop ne ',' && $jop ne '=>'
        && $self->_is_binary_only_op($e->[$j])) {
      my $prev = $self->is_token_operator($e->[$j - 1]) // '';
      return $j - 1 if $prev eq ',' || $prev eq '=>';
    }
    if ($jop eq 'and' || $jop eq 'or' || $jop eq 'xor') {
      return $j - 1;
    }
    elsif ($jop eq '?') {
      $tern_depth++;
    }
    elsif ($jop eq ':') {
      return $j - 1 if $tern_depth == 0;
      $tern_depth--;
    }
  }
  return $end;
}


sub prepend_child_to_node {
  my $self      = shift;
  my $node_id   = shift;
  my $child_id  = shift;

  my $node_tree = $self->node_tree();
  $node_tree->unshift_child_id($node_id, $child_id);
}


sub set_top_node_id {
  my $self      = shift;
  my $top_node  = shift;

  $self->root($top_node);

  my $node_tree = $self->node_tree();
  $node_tree->node_top($top_node);
}


# (_add_tag_to_node deleted #303/s392 — its own "XXXX Needed??" answered NO.
# It was the sole writer of OpcodeTree's {xa} slot, which nothing read.)


# ----------------------------------------------------------------------
# Util:


# Removes whitespace, makes "=>" into "," and makes strings out of
# some keywords. Done to simpllify the rest of the parsing.

sub cleanup_for_parsing {
  my $self      = shift;
  my $stmts     = shift;

  # Filter out whitespace and comments
  my @no_ws     = grep {
    ref($_) !~ /Token::Whitespace/ && ref($_) ne 'PPI::Token::Comment'
  } @$stmts;

  # `K -1` after `use constant K => 5` is a subtraction, but PPI -- which
  # splits `-N` after every term end it can see (`)-1`, `$x-1`, `time -1`)
  # -- cannot know K is a term: the prototype table's half of
  # docs/ppi-upstream-bugs.md §15 / §34, split here.
  @no_ws = $self->_fix_ppi_negative_number_bug(\@no_ws);

  # PPI BUG WORKAROUND: After blocks, PPI parses <*.txt> as separate tokens
  # instead of a glob. Reconstruct glob tokens from < PATTERN > sequences.
  @no_ws = $self->_fix_ppi_glob_after_block(\@no_ws);

  # `Bareword::` = the package-name string; normalize here so EVERY parse
  # route (parse() and parse_list()) sees the string literal.
  $self->_stringify_trailing_colon_package(\@no_ws);

  for(my $i=0; $i < scalar(@no_ws); $i++) {
    my $part    = $no_ws[$i];

    # - - - Make $foo{bar} into $foo{"bar"}
    if ($self->is_hash_braces($part)) {
      my(@h_ix) = $part->children;

      # XXXX This is destructive, redo sometime.
      # Remove any whitespace:
      while(scalar(@h_ix) && ref($h_ix[0]) =~ /Token::Whitespace/) {
        shift @h_ix;
      }
      while(scalar(@h_ix) && ref($h_ix[-1]) =~ /Token::Whitespace/) {
        pop @h_ix;
      }
      if (scalar(@h_ix) == 1
          && ref($h_ix[0]) eq 'PPI::Statement::Expression') {
        my(@items)    = $h_ix[0]->children;
        # A qualified callable name is not autoquoted (#4701): perl's
        # subscript rule, like the fat comma's, quotes an IDENTIFIER --
        # `$h{Foo::bar}` / `$h{-Foo::bar}` call a declared Foo::bar.
        if (scalar(@items) == 1 && ref($items[0]) eq 'PPI::Token::Word'
            && !$self->_qualified_word_callable($items[0])) {
          my $str     = $self->_make_string_of_token_word($items[0]);
          $h_ix[0]->replace_child($items[0], $str);
        }
      }
    }
    # - - - Replace foo => "bar" with "foo" , "bar":
    if (ref($part) eq 'PPI::Token::Operator' && $part->content() eq '=>') {
      # The ONE quoting question, asked while the `=>` is still in place.
      my $quotes_prev = $i > 0 && $self->_fat_comma_quotes_word(\@no_ws, $i - 1);
      # A NEW comma token in the LOCAL array — never set_content on the
      # shared tree token.  The old destructive rewrite made this pass
      # non-idempotent: the key stringification below lives only in the
      # local array, so a SECOND parse of the same region (shadow-rename
      # re-lowering, seam retries) saw `,` + a bare Word key, which
      # strict-subs then compiled as a zero-arg CALL (E4.1 M2 residue,
      # s353: Moo's `{ no_install => 1 }` became `(pl-no_install)`).
      $no_ws[$i] = PPI::Token::Operator->new(',');

      # Need to check previous too, so it isn't a string constant
      # without quotes:
      next
          if $i == 0;
      my $prev  = $no_ws[$i-1];
      # …unless the word is a METHOD NAME.  `=>` autoquotes a BAREWORD, and a
      # word after `->` is not one — `is $csv->module => 'M'` is
      # `is($csv->module, 'M')` in perl (#481).  Quoting it here left the arrow
      # with no word at all and dropped the whole statement.
      # …and unless it is a QUALIFIED name that is callable here: perl's fat
      # comma quotes an IDENTIFIER only (toke.c scans the word without its
      # package part before it looks for `=>`), so `Foo::bar => 1` and
      # `-Foo::bar => 1` CALL a declared Foo::bar (keys 3 / -3, probed); an
      # undeclared one is the bareword string either way (#4701).
      # (_fat_comma_quotes_word, the one predicate.)
      if ($quotes_prev) {
        $no_ws[$i-1] = $self->_make_string_of_token_word($prev);
      }
      # A FILETEST letter is autoquoted by the fat comma too, and the string
      # reading WINS over the operator one: `my %h = (-f => 4)` is the key
      # "-f" in perl, not a filetest (probed).  PPI hands `-f` over as one
      # Operator token, so it never looked like a Word here; the filetest's
      # `$_` default then turned the pair into `-f($_), 4` and the result ate
      # the next element — a SILENT WRONG (task #234).  This is the one place
      # that knows "the fat comma quotes what is on its left", so the letter is
      # settled here rather than in the `$_`-default pre-pass, which by then
      # sees the element ALREADY SPLIT and has no `=>` left to key on.
      # The narrow key matters: only a letter IMMEDIATELY before `=>` is a
      # string.  `f(-e $file => 1)` is a real filetest whose RESULT the fat
      # comma follows, and perl keeps it (probed).
      elsif (ref($prev) eq 'PPI::Token::Operator'
             && $prev->content =~ /^-[A-Za-z]$/) {
        $no_ws[$i-1] = PPI::Token::Quote::Single->new("'" . $prev->content . "'");
      }
    }
  }

  $self->_split_negated_call_words(\@no_ws);
  return \@no_ws;
}

# `-NAME` where NAME is CALLABLE here is perl's unary minus applied to a CALL
# of NAME (#476 #3344 #4222 #4602): perl's lexer reads `-` and the identifier
# as TWO tokens, and the identifier is a call exactly where a bare NAME is --
# a sub declared above this point, an imported name, a builtin -- or where a
# `(` follows it; anywhere else it is the bareword, which the negation makes
# the string "-NAME".  PPI lexes `-NAME` as ONE Word, so the two perl tokens
# are restored HERE, once, and everything after -- the arity / prototype parse
# (`-U 3, 2` is `(-U(3)), 2` for `sub U ($)`), the context, the call naming --
# is the path the spaced spelling `- NAME` already takes.  A fat comma after
# the word was quoted by the loop above (`-K => 1` is "-K").  The tokens are
# NEW (the shared tree is never edited: a re-parse splits again) and carry the
# source token's location, which the call-site readers ask (line, regime).
# NAME may be package-qualified (#4701: PCL's PPI lexes `-Foo::bar` and
# `-CORE::log(...)` as ONE Word, as perl reads one word after the minus);
# `-Foo::` is the minus and the package-name bareword "Foo", never a call.
sub _split_negated_call_words {
  my ($self, $tokens) = @_;
  for (my $i = 0; $i < @$tokens; $i++) {
    my $t = $tokens->[$i];
    next unless ref($t) eq 'PPI::Token::Word';
    next unless ($t->content // '') =~ /\A-([A-Za-z_]\w*(?:::\w+)*)(::)?\z/;
    my ($name, $pkg_word) = ($1, $2);
    my $nx = $tokens->[$i + 1];
    $name .= '::' if $pkg_word;
    next unless $pkg_word
             || ($nx && ref($nx) eq 'PPI::Structure::List')
             || ($self->_bareword_callable_here($name, $t) // '') eq 'yes';
    my $minus = PPI::Token::Operator->new('-');
    my $word  = PPI::Token::Word->new($name);
    if (my $loc = $t->location) {
      $minus->{_location} = [@$loc];
      $word->{_location}  = [$loc->[0], $loc->[1] + 1, $loc->[2] + 1, @$loc[3 .. $#$loc]];
    }
    splice @$tokens, $i, 1, $minus, $word;
    $i++;
  }
  return;
}

# Is the Word TOK a package-QUALIFIED name (`Foo::bar`, `-Foo::bar`; never a
# trailing-`::` package word) that is callable here?  The fat comma's one
# question about a qualified word (#4701).
sub _qualified_word_callable {
  my ($self, $tok) = @_;
  return 0 unless ($tok->content // '') =~ /\A-?([A-Za-z_]\w*(?:::\w+)+)\z/;
  return ($self->_bareword_callable_here($1, $tok) // '') eq 'yes' ? 1 : 0;
}


# Split a negative number into the minus operator + the positive number where
# it follows a term PPI cannot see: a word that is a term by declaration (see
# cleanup_for_parsing; the `**` reading is the binding loop's, s543i).
# A PPI number token of ANY subclass (Number, ::Float, ::Exp, ::Hex, ::Octal,
# ::Binary, ::Version) — the one predicate the negative-number split and the
# `**` reading of parse() ask.
sub _is_number_token {
  my ($t) = @_;
  return ref($t) =~ /\APPI::Token::Number(?:::\w+)?\z/ ? 1 : 0;
}

# The sigil casts that are binary operators after a declared term (below).
our %OPERATOR_AFTER_DECLARED_TERM = map { $_ => 1 } qw(* % &);

sub _fix_ppi_negative_number_bug {
  my $self   = shift;
  my $tokens = shift;

  my @result;
  for (my $i = 0; $i < @$tokens; $i++) {
    my $token = $tokens->[$i];

    # Check if this is a negative number -- of ANY Number subclass (#2530,
    # s500a): PPI's Float / Exp / Hex / Octal / Binary tokenizers take a
    # following `-N` as a negative literal WITHOUT looking at the previous
    # token (`1.5-0.5` => Float<1.5> Float<-0.5>; docs/ppi-upstream-bugs.md
    # §34), and `-1.5**2` arrives as Float<-1.5> ** 2.  An exact-class test
    # here repaired only the plain-integer spelling: the Float/Exp ones
    # DROPPED the statement, and `-1.5**2` answered +2.25 (perl -2.25).
    if (_is_number_token($token) && $token->content =~ /^-(.+)$/) {
      my $positive_part = $1;

      # (`-3**2` is `-(3**2)`: the binding loop of parse() reads a signed
      # Number before `**` since s543i -- the `**` arm that split it here,
      # 5 files / 46 fires over the wide list, was a precedence rule, not a
      # PPI repair.)
      #
      # Does the previous token end an expression (where subtraction makes
      # sense)?  After a ) ] }, a symbol, a number, a quote and a builtin
      # without an operand (`time -1`, `__LINE__ -1`) PCL's PPI splits `-N`
      # itself (groups A, J, BB).  What is left is the one term end PPI cannot
      # know: a bareword that is a TERM BY DECLARATION -- a constant or a
      # `()`-prototyped sub (`K -1` after `use constant K => 5`), which only
      # PCL's prototype table knows.  After a list operator (`return -1`,
      # `chown -1, ...`, a user's `cmp_ok -1, ...`) or a named unary
      # (`chr -1`) the `-1` is the operand, and the split was a no-op for the
      # lowering (s543d: every one of its 12 population fires); narrowed to
      # the declared term, s543i.  A NEGATED word (`-K -1`, `-foo -1`: one
      # Word until _split_negated_call_words below) is a term too -- the
      # negation of a term, or perl's string "-foo".
      if ($self->_after_declared_term_word(\@result)) {
        # Split into minus operator and positive number
        my $minus_op = bless { content => '-' }, 'PPI::Token::Operator';
        my $pos_num  = bless { content => $positive_part }, ref($token);
        push @result, $minus_op, $pos_num;
        next;
      }
    }

    # THE SAME TERM, ANOTHER CHARACTER (#5509, s543w): after a word that is a
    # term by declaration a `*`, `%` or `&` is the binary operator -- `K*$z` is
    # K times $z, `K%$n` K modulo $n, `K&$m` a bitwise and (perl, after `use
    # constant K => 3`) -- where PPI, which cannot know K, makes it the sigil
    # CAST of a glob / hash / code dereference (`f *$fh` passes a glob to a
    # list operator).  `K * $z` and `K*2` were right: PPI's own term rules.
    # A perl keyword before the cast (`keys %$h`, `local *$g`) is never a
    # term by declaration, and the prototype table is not asked (every
    # question is a row of the unit's call-site table, Environment's
    # _detect_note).
    if (ref($token) eq 'PPI::Token::Cast'
        && $OPERATOR_AFTER_DECLARED_TERM{$token->content}
        && @result && ref($result[-1]) eq 'PPI::Token::Word'
        && !Pl::PExpr::Config::is_core_keyword($result[-1]->content)
        && $self->_after_declared_term_word(\@result)) {
      push @result, bless { content => $token->content }, 'PPI::Token::Operator';
      next;
    }

    push @result, $token;
  }

  return @result;
}

# Is the last token of RESULT a word that ENDS A TERM by declaration -- a
# constant or a `()`-prototyped sub, which only PCL's prototype table knows --
# or a NEGATED word (`-K`, `-foo`: the negation of a term, or perl's string
# "-foo")?  The one question both arms of _fix_ppi_negative_number_bug ask.
sub _after_declared_term_word {
  my ($self, $result) = @_;
  my $prev = @$result ? $result->[-1] : undef;
  return 0 if !$prev || ref($prev) ne 'PPI::Token::Word';
  return 1 if $prev->content =~ /\A-/;
  return $self->_is_zero_arg_func($prev->content) ? 1 : 0;
}


# PPI BUG WORKAROUND: After a block (e.g., grep { } or map { }), PPI fails to
# recognize <*.txt> as a file glob (PPI::Token::QuoteLike::Readline). Instead,
# it parses it as separate tokens: < (operator), * (operator), . (operator),
# txt (word), > (operator).
#
# This happens because PPI's tokenizer doesn't have enough context after a
# closing brace to know that < starts a glob rather than a comparison operator.
#
# Example: "grep { /a/ } <*.txt>" is misparsed as:
#   grep, {/a/}, <, *, ., txt, >
# Instead of:
#   grep, {/a/}, <*.txt>
#
# This workaround detects sequences like < TOKENS > that look like glob patterns
# and reconstructs them into a single PPI::Token::QuoteLike::Readline token.
sub _fix_ppi_glob_after_block {
  my $self   = shift;
  my $tokens = shift;

  my @result;
  my $i = 0;

  while ($i < @$tokens) {
    my $token = $tokens->[$i];

    # Look for < that might start a broken glob
    if (ref($token) eq 'PPI::Token::Operator' && $token->content eq '<') {
      # Scan ahead to find matching > and check if it looks like a glob
      my $j = $i + 1;
      my $glob_content = '';
      my $has_glob_chars = 0;
      my $found_close = 0;

      while ($j < @$tokens) {
        my $t = $tokens->[$j];
        my $c = $t->can('content') ? $t->content : '';

        # Found closing >
        if (ref($t) eq 'PPI::Token::Operator' && $c eq '>') {
          $found_close = 1;
          last;
        }
        # ... or the pattern's LAST `*` fused with it.  PCL's PPI (group P,
        # docs/ppi-upstream-bugs.md §26) lexes `*` + a punctuation character
        # where a term is expected as ONE glob Symbol -- perl's reading,
        # `*>` is the glob of `$>` -- and in a `<…*>` that §14 mis-lexed the
        # `*` IS in term position by PPI's own reading (after the operator it
        # took the `<` or `/` for).  So `<*>` and `<op/*>` arrive as
        # `< Symbol(*>)` / `< op / Symbol(*>)`: the same run, one token fewer.
        # It STAYS after s527d and s527g: PPI now lexes <...> after a BLOCK and
        # after an operator or a BUILTIN list operator (group AH, §14d), but
        # after a USER sub (`foo <op/*>`: only a declaration makes it a list
        # operator) the mis-lex and this `*>` are still here.
        if (ref($t) eq 'PPI::Token::Symbol' && $c eq '*>') {
          $glob_content .= '*';
          $has_glob_chars = 1;
          $found_close = 1;
          last;
        }

        # Accumulate content
        $glob_content .= $c;

        # Check for glob metacharacters — only count actual token content,
        # NOT the content of structure nodes (PPI::Structure::Subscript [1]
        # contains '[1]' which would falsely match \[ or \]).
        # `~` is one of them: bsd_glob expands a leading tilde, which is the
        # whole content of `<~>` (t/op/glob.t:110 `ok <~>, '~ works'`, a #415
        # census drop).  It is LESS ambiguous than the `*` already in the
        # class — a `~` can only be bitwise-not where a term is expected, and
        # the guard below already refuses to rebuild after a simple value.
        $has_glob_chars = 1
            if ref($t) !~ /^PPI::Structure/
            && $c =~ /[\*\?\[\]~]/;

        # Stop if we hit something that can't be part of a glob
        last if ref($t) eq 'PPI::Token::Operator' && $c =~ /^(==|!=|<=|>=|<=>|&&|\|\|)$/;
        last if ref($t) eq 'PPI::Token::Operator' && $c eq '->'; # $ref->[n] not a glob
        last if ref($t) eq 'PPI::Structure::List';  # Parentheses

        $j++;
      }

      # Also detect bare filehandle readline: < BAREWORD > when not preceded
      # by a value token (symbol/number/string/structure) — those indicate < is
      # the less-than operator, not the readline diamond.
      # …asked through the SAME two predicates the readline/glob whitelist
      # itself uses (rule 11): this rebuild and that decision are one question,
      # and they had drifted — these two spellings were ASCII-only, so a
      # `use utf8` handle name was rebuilt at one site and not the other.
      # `$a .= <Ạ>` (perl's own t/uni/readline.t, two census drops) reached the
      # main loop as `< Ạ >` and the whole statement was DROPPED, while the
      # very same `<Ạ>` after an `=` compiled fine.
      my $is_bare_fh = _readline_bareword_name_p($glob_content);
      # Scalar filehandle readline <$fh>: a single scalar variable between < and >.
      # PPI misparses this as `< $fh >` (two operators) whenever it follows a
      # bareword that could take an operand — print/return/scalar/sort <$fh>.
      my $is_scalar_fh = _readline_scalar_name_p($glob_content);

      # If we found a valid-looking glob pattern or bare/scalar filehandle
      # where only a declaration says a term is expected, reconstruct it --
      # from the SOURCE text between the brackets, whitespace kept
      # (`g <./a/*.t ./a/b.t>` is two patterns; a join of the contents made
      # one impossible pattern, #650).
      if ($found_close && $glob_content ne ''
          && ($has_glob_chars || $is_bare_fh || $is_scalar_fh)
          && $self->_glob_rebuild_position_p(\@result)) {
        my $inner = _angle_source_text($token, $tokens->[$j]) // $glob_content;
        # Create a proper readline token
        my $glob_token = bless {
          content => "<$inner>"
        }, 'PPI::Token::QuoteLike::Readline';
        push @result, $glob_token;
        $i = $j + 1;  # Skip past all the consumed tokens
        next;
      }
    }

    push @result, $token;
    $i++;
  }

  return @result;
}

# Where `_fix_ppi_glob_after_block` may rebuild a `<` ... `>` run as one
# glob: where only a DECLARATION says perl expects a term (§14's
# declaration half, docs/ppi-fix-at-source-s527.md §11) -- right after a
# user's word (`is <$fh>`, `ok <~>`, `print STDOUT <*.t>`: a sub or a handle
# PPI cannot know), or at the start of the run.  Everywhere else PCL's PPI
# has decided (groups AH, BJ, BK: after an operator, a builtin that takes an
# operand, `use Module`, a statement or map / grep block a closed `<...>` is
# already one Readline), and a `<` that reaches here is a LESS-THAN: after a
# subscript, a call's `)`, a dereference block, a method name, a builtin
# that takes no operand (`time`), or a declared term (`K` after `use
# constant`) -- `$a[0] < 2*$n and 3 > 1` was rebuilt as the glob
# `<2*$nand3>` and the statement dropped (s543w).
sub _glob_rebuild_position_p {
  my ($self, $result) = @_;
  my $prev = @$result ? $result->[-1] : undef;
  return 1 if !$prev;
  return 0 if ref($prev) ne 'PPI::Token::Word';
  my $before = @$result > 1 ? $result->[-2] : undef;
  return 0 if $before && ref($before) eq 'PPI::Token::Operator' && $before->content eq '->';
  (my $word = $prev->content) =~ s/\ACORE:://;
  # A builtin is PPI's to decide -- unless it is spelled like an operator
  # or a quote-like operator, which PPI reads as a user's sub (`sub y`).
  return 0 if $PPI::Singletons::KEYWORDS{$word}
           && !$PPI::Singletons::OPERATOR{$word} && !$PPI::Singletons::QUOTELIKE{$word};
  return 0 if $self->_is_zero_arg_func($prev->content);
  return 1;
}

# The source text between the `<` token $open and the token $close that
# ends the run (a `>`, or the `*>` glob Symbol whose `*` is the pattern's
# last character), whitespace included, read through the document the
# tokens still belong to.  undef when a token of the run is not in a
# document (a token another repair made), and the caller joins contents.
sub _angle_source_text {
  my ($open, $close) = @_;
  my $text = '';
  my $t = $open->can('next_token') ? $open->next_token : undef;
  my $left = 1000;    # a <...> lies on one line: never walk the whole document
  while ($t && $left--) {
    return $text . ($close->content eq '*>' ? '*' : '')
      if Scalar::Util::refaddr($t) == Scalar::Util::refaddr($close);
    $text .= $t->content;
    $t = $t->next_token;
  }
  return undef;
}


# (Expects a PPI::Token::Word object, but just use the content() method.)
sub _make_string_of_token_word {
  my $self      = shift;
  my $tokenword = shift;

  my $str       = $tokenword->content();
  # `Bareword::` is the package-name string even where autoquoting applies:
  # $h{Foo::} and (Foo:: => 1) both mean the key "Foo", not "Foo::".
  $str          =~ s/^(\w+(?:::\w+)*)::$/$1/;
  my $strobj    = PPI::Token::Quote::Double->new('"' . $str . '"');
  $strobj->{separator} = '"';      # Can't do that in the API?
  return $strobj;
}



# Util:

# Operator utilities
sub op_is_chained {
  my $self      = shift;
  my $op_info   = shift;        # The info in $self->precedences.

  return $op_info->{chained};
}

sub remove_expression_object_around {
  my $self      = shift;
  my $e_list    = shift;

  # Handle any PPI::Statement* wrapper by extracting children
  if (ref($e_list) =~ /^PPI::Statement/) {
    my @kids    = $e_list->children();
    return \@kids;
  }

  if (ref($e_list) eq "ARRAY" && scalar(@$e_list) == 1) {
    if (ref($e_list->[0]) =~ /^PPI::Statement/) {
      my @kids  = $e_list->[0]->children();
      return \@kids;
    }
  }

  return $e_list;
}

# XXXXX Extend this, to be able to see where a list ends.
# 1. Need number of expected parameters in list (if known).
# 2. Need to know precedence.

# Used by fun calls, etc. Typically used for list of parameters.
# Expects a cleaned up list w/out comments and whitespace.
sub parse_comma_separated_list {
  my $self      = shift;
  my $stmts     = shift;

  if (ref($stmts) eq 'PPI::Statement::Expression') {
    # Usually puts an exprssion object around the items in expr list.
    $stmts      = $stmts->children();
  }

  my @out;
  my $present   = [];
  for my $s (@$stmts) {
    my $comma   = $self->is_token_operator($s);
    if ($comma && $comma eq ',') {
      push @out, $present;
      $present  = [];
    } else {
      push @$present, $s;
    }
  }

  if (scalar @$present) {
    # Skip empty () — a single empty Structure::List contributes nothing to a list.
    # e.g. unshift(@a, ()) or push(@a, ()) should pass no extra arguments.
    my @non_ws = grep { ref($_) !~ /::Whitespace$/ } @$present;
    unless (scalar(@non_ws) == 1
            && ref($non_ws[0]) eq 'PPI::Structure::List'
            && !scalar($non_ws[0]->children())) {
      push @out, $present;
    }
  }

  return \@out;
}


# Instead of PPI Expr, represents a packed node tree.

# These are stored as nodes, when need to create new. Otherwise just
# data structures in our list of expression ops/data.

# These are stored as nodes, when need to create new. Otherwise just
# data structures in our list of expression ops/data.
sub make_subtree_item {
  my $self      = shift;
  my $node_id   = shift;
  my $type      = shift;

  # Make recognizable object and return. It should have tags for
  # postfix subs too.
  # Need to update is_word() etc to handle this too?

  my $tmp_node  = { id => $node_id };
  $tmp_node->{type} = $type
      if $type;
  bless $tmp_node, 'PPIreference';
  return $tmp_node;
}

# A less painful call for the previous sub:
sub make_node_insert {
  my $self      = shift;
  my $type      = shift;

  my $node      = $self->make_subtree_item(-1, $type);
  my $id        = $self->make_node( $node );
  $self->id_of_internal_node($node, $id);

  return ($node, $id);
}


sub id_of_internal_node {
  my $self      = shift;
  my $node      = shift;

  my $id        = $node->{id};
  $node->{id}   = shift
      if @_;

  return $id;
}



# The command text of a `…` / qx…  token, and whether it interpolates.
# The body comes from PPI's own section record (position/size within the
# token), so every delimiter — qx{} qx() qx[] qx// qx## qx'' — is read the same
# way and no delimiter has to be spelled here.  A `''` section is perl's
# non-interpolating form (task #369).
sub _command_body {
  my ($tok) = @_;
  if (ref($tok) eq 'PPI::Token::QuoteLike::Backtick') {
    my ($body) = $tok->content =~ /^`(.*)`\z/s;
    return ($body // '', 1);
  }
  my $sec = $tok->{sections} && $tok->{sections}[0]
    or die "PCL internal: qx token without a section: " . $tok->content . "\n";
  my $body = substr($tok->content, $sec->{position}, $sec->{size});
  return ($body, (($sec->{type} // '') eq q{''}) ? 0 : 1);
}

# THE one lowering for every command-capture spelling: `` `CMD` ``, every
# `qx` delimiter, and the command HEREDOC `` <<`TAG` `` (task #702, which used
# to reach the plain heredoc arm and hand back the un-run command TEXT).
# $origin is the PPI token the body came from — passed to the interpolation
# parser so lexical feature lookup sees the right document position.
#
# perl spells all of these `readpipe EXPR`, and `readpipe` is one of the
# builtins a package may DISPLACE with `use subs` ([perl #115330], t/op/exec.t
# rows 31-32).  When the current package has done so, the term is an ordinary
# CALL to that sub with the interpolated string as its only argument — built
# as a plain funcall node so it travels the normal user-sub path and gets
# call-site context (readpipe is list-sensitive) for free.  Everything else
# lowers to the `backtick` node, which is `p-backtick`.
sub _make_command_node {
  my ($self, $cmd, $interpolating, $origin) = @_;

  my $cmd_id;
  # A command body interpolates like a double-quoted string, except qx'…'.
  if ($interpolating && $cmd =~ /[\$\@]/) {
    say "parse(): Backtick needs interpolation"  if 1 & DEBUG;
    my $str_token = PPI::Token::Quote::Double->new(qq{"$cmd"});
    # $origin is the REAL token (task #694): the command body is RAW, so
    # `` `${\"hello"}` `` must NOT have its `\"` un-escaped, and the lexical
    # feature lookup wants the document position.
    $cmd_id = $self->str_interpol->parse_interpolated_string($self, $str_token,
                                                             $origin);
  } elsif ($interpolating) {
    $cmd_id = $self->make_node(PPI::Token::Quote::Double->new(qq{"$cmd"}));
  } else {
    # qx'…': the body is literal, so it must not travel as a double-quoted
    # token — a `$` in it would be interpolated by whoever reads it next.
    (my $esc = $cmd) =~ s/([\\'])/\\$1/g;
    $cmd_id = $self->make_node(PPI::Token::Quote::Single->new("'$esc'"));
  }

  my $pkg = $self->has_environment
          ? ($self->environment->current_package // 'main') : 'main';
  my $at  = ($origin && ref($origin) && $origin->can('location'))
          ? ($origin->location || undef) : undef;
  my $ovr_pkg = $self->has_environment
              ? $self->environment->builtin_override_target($pkg, 'readpipe',
                                                            $at ? @$at[0,1] : ())
              : undef;
  if (defined $ovr_pkg) {
    my ($cnode, $call_id) = $self->make_node_insert('funcall');
    $self->add_child_to_node($call_id,
      $self->make_node(PPI::Token::Word->new("${ovr_pkg}::readpipe")));
    $self->add_child_to_node($call_id, $cmd_id);
    say "parse(): Made overridden readpipe call $call_id" if 1 & DEBUG;
    return $call_id;
  }

  my ($node, $node_id) = $self->make_node_insert('backtick');
  $self->add_child_to_node($node_id, $cmd_id);
  say "parse(): Made backtick node $node_id"     if 1 & DEBUG;
  return $node_id;
}
1;

__END__

=head1 NAME

Pl::PExpr - Expression parser that extends PPI with operator precedence

=head1 SYNOPSIS

    use Pl::PExpr;
    use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)

    # Example 1: Parse a simple expression
    my $doc    = PPI::Document->new(\'$x + $y * 2');
    my @tokens = $doc->children->[0]->children;

    my $parser = Pl::PExpr->new(
        e        => \@tokens,
        full_PPI => $doc,    # Prevents GC of tokens during parsing
    );

    my $root_id = $parser->parse_expr_to_tree();

    # Access the AST
    my $tree      = $parser->node_tree;
    my $root_node = $tree->node_data($root_id);
    my $children  = $tree->children_ids($root_id);


    # Example 2: Extract variable declarations from expressions
    # (e.g., '$x' from 'if (my $x = foo()) { ... }')
    my ($root_id, $declarations) = $parser->parse_expr_to_tree();
    for my $decl (@$declarations) {
        say "$decl->{type} $decl->{var}";  # e.g., "my $x"
    }

=head1 DESCRIPTION

Pl::PExpr is an expression parser that extends L<PPI>. It takes PPI
token arrays as input and produces an Abstract Syntax Tree (AST)
with correct operator precedence, suitable for code generation.

PPI parses Perl source into tokens and basic structure, but does not
build expression trees with operator precedence. Pl::PExpr fills this
gap.

The parser can optionally receive information about subroutine
prototypes, filehandles, and constants (zero-parameter subs) via the
Environment object. Parsing assumes C<use strict> is in effect, so
unknown barewords are treated as subroutine names.

The original motivation was to build a Perl-to-Common-Lisp transpiler
(compiled Lisp is fast, and S-expressions are easy to transform
further). The distribution includes B<PCL> (Perl to Common Lisp), a
prototype transpiler demonstrating Pl::PExpr usage. Many tests
transpile Perl code, execute it in both Perl and SBCL, and compare the
output.

Pl::PExpr handles:

=over 4

=item * Operator precedences

=item * All Perl operators, with ternary C<?:> etc

=item * Function and method calls (C<< $obj->method() >>, C<< Class->new() >>)

=item * Array and hash access (C<$a[0]>, C<$h{key}>, slices)

=item * References and dereferences (C<\$x>, C<$$ref>, C<< $aref->[0] >>)

=item * String interpolation

=item * Anonymous subs (C<sub { ... }>)

=item * Variable declarations (C<my>, C<our>, C<state>, C<local>)

=item * Context annotation (scalar vs list)

=item * Regex: C<m//>, C<s///>, C<tr///> with modifiers

=item * Diamond operator C<< <FH> >>, C<< <$fh> >>

=back

=head1 CONSTRUCTOR

Pl::PExpr uses L<Moo> for object construction.

    my $parser = Pl::PExpr->new(
        e           => \@ppi_tokens,      # Required
        full_PPI    => $ppi_document,     # Recommended
        environment => $env_object,       # Optional
        parser      => $statement_parser, # Optional
    );

=head2 Attributes

=over 4

=item e

ArrayRef of PPI tokens representing the expression to parse.
Can also be passed directly to C<parse_expr_to_tree()>.

=item full_PPI

The L<PPI::Document> object containing the tokens. Keeping a reference
prevents PPI from garbage-collecting tokens during parsing. This is
mainly relevant for test code where the original document may go out
of scope. Without it, you may see mysterious errors when the underlying
data structures are freed.

=item environment

Optional L<Pl::Environment> object that tracks declared constants,
subroutine prototypes, and package information. When provided, the
parser recognizes functions with known parameter counts and handles
prototypes correctly.

=item parser

Optional L<Pl::Parser> object for recursive parsing of nested blocks
containing statements (e.g., C<grep { BLOCK } @list> or anonymous
subs). Required for multi-statement block support.

=item node_tree

L<Pl::OpcodeTree> object that stores the AST nodes. Created
automatically. Use this to access parsed nodes.

=item declarations

ArrayRef of variable declarations found during parsing. Each entry
is a hashref: C<< { type => 'my', var => '$x' } >>. Populated by
C<parse_expr_to_tree()>.

=back

=head1 METHODS

=head2 parse_expr_to_tree

    my $root_id = $parser->parse_expr_to_tree();
    my $root_id = $parser->parse_expr_to_tree(\@tokens);

    # List context returns declarations too
    my ($root_id, $declarations) = $parser->parse_expr_to_tree();

Main entry point. Parses the expression and returns the AST root node ID.
In list context, also returns an arrayref of variable declarations found.

The returned ID can be used with C<< $parser->node_tree >> to access
the AST structure.

=head1 CONTEXT CONSTANTS

Exported on request:

    use Pl::PExpr qw(SCALAR_CTX LIST_CTX VOID_CTX);

=over 4

=item SCALAR_CTX (0)

Expression evaluated in scalar context.

=item LIST_CTX (1)

Expression evaluated in list context.

=item VOID_CTX (2)

Expression evaluated in void context (result discarded).

=back

=head1 AST NODE TYPES

The parser produces an AST stored in L<Pl::OpcodeTree>. Each node has
a C<type> field indicating its kind.

=head2 Operators

=over 4

=item Binary operators (binop)

Binary operators like C<+>, C<*>, C<=>, C<< < >>, etc. are stored as
the raw PPI::Token::Operator object with two children (left and right
operands). The C<dump_tree> utility displays these as C<binop(op)>.

    $a + $b      -> binop(+)[$a, $b]
    $x * $y      -> binop(*)[$x, $y]
    $a = $b      -> binop(=)[$a, $b]

=item prefix_op

Prefix unary operator. Children: [operator_token, operand].

    !$x          -> prefix_op[!, $x]
    -$n          -> prefix_op[-, $n]
    \$ref        -> prefix_op[\, $ref]

=item postfix_op

Postfix unary operator. Children: [operand, operator_token].

    $x++         -> postfix_op[$x, ++]
    $y--         -> postfix_op[$y, --]

=item ternary

Ternary conditional operator. Children: [condition, if_true, if_false].

    $a ? $b : $c -> ternary[$a, $b, $c]

=item =~

Regex match/substitution. Children: [string, pattern].

    $s =~ /pat/  -> binop(=~)[$s, /pat/]

=back

=head2 Function and Method Calls

=over 4

=item funcall

Function call. First child is the function name; remaining children
are arguments.

    print("hello")   -> funcall(print, "hello")
    push @arr, $x    -> funcall(push, @arr, $x)

=item methodcall

Method call on an object. Children: [object, method_name, args...].

    $obj->method($x) -> methodcall($obj, 'method', $x)

=item ref_funcall

Call through a code reference.

    &$subref()       -> ref_funcall($subref)
    $code->($arg)    -> ref_funcall($code, $arg)

=back

=head2 Data Structures

=over 4

=item a_ref_acc

Array reference access (arrow notation).

    $arr->[0]        -> a_ref_acc($arr, 0)
    $arr->[0][1]     -> a_ref_acc(a_ref_acc($arr, 0), 1)

=item progn

Sequence of expressions (comma operator or list context).

    ($a, $b, $c)     -> progn($a, $b, $c)

=item string_concat

Interpolated strings are decomposed into parts for concatenation. Note: the
C<.> operator produces a regular binop.

    "Foo $bar baz"   -> string_concat("Foo ", $bar, " baz")

=item readline

Diamond operator for reading from a filehandle.

    <FH>             -> readline('FH')
    <$fh>            -> readline($fh)

=back

=head2 Special Forms

=over 4

=item anon_sub

Anonymous subroutine.

    sub { $x + 1 }   -> anon_sub(BLOCK)

=item func_ref

Reference to a named subroutine.

    \&mysub          -> func_ref('mysub')

=item filehandle

Filehandle argument for print/say.

    print STDERR $x  -> funcall(print, filehandle(STDERR), $x)

=back

=head1 EXPRESSION EXAMPLES

=head2 Arithmetic with Precedence

    # Input
    $a + $b * $c

    # AST (multiplication binds tighter)
    binop(+)
        $a
        binop(*)
            $b
            $c

=head2 Method Chain

    # Input
    $obj->foo->bar($x)

    # AST
    methodcall
        methodcall
            $obj
            'foo'
        'bar'
        $x

=head2 Ternary Operator

    # Input
    $x > 0 ? "positive" : "non-positive"

    # AST
    ternary
        binop(>)
            $x
            0
        "positive"
        "non-positive"

=head2 Array and Hash Access

    # Input: $data->{users}[0]{name}

    # AST (nested access)
    h_ref_acc
        a_ref_acc
            h_ref_acc
                $data
                'users'
            0
        'name'

=head2 Anonymous Sub

    # Input
    my $add = sub { $_[0] + $_[1] };

    # AST (declarations + assignment)
    # Declarations: [{type => 'my', var => '$add'}]
    binop(=)
        $add
        anon_sub(BLOCK)

=head2 Regex Match

    # Input
    $str =~ /^\d+$/

    # AST
    binop(=~)
        $str
        /^\d+$/

=head2 List Operations

    # Input
    grep { $_->is_valid } @items

    # AST
    funcall
        grep
        anon_sub(BLOCK)
        @items

=head2 Complex Expression

    # Input
    my ($x, $y) = $hash{key} // [0, 0];

    # Declarations: [{type => 'my', var => '$x'}, {type => 'my', var => '$y'}]
    # AST for assignment:
    binop(=)
        progn
            $x
            $y
        binop(//)
            gethash
                $hash
                'key'
            progn
                0
                0

=head1 DUMPING THE PARSE TREE

To inspect the AST structure, see the C<dump_tree> function in
C<examples/parse_expr.pl>. Key methods for traversing the tree:

    my $tree     = $parser->node_tree;
    my $node     = $tree->node_data($node_id);      # Get node data
    my $children = $tree->children_ids($node_id);   # Get child IDs

=head2 Example Output

For the expression C<$x + $y * 2>:

    [4] binop(+)
      [3] Token::Symbol: $x
      [2] binop(*)
        [0] Token::Symbol: $y
        [1] Token::Number: 2

For the expression C<$obj-E<gt>method($a, $b)>:

    [0] methodcall
      [4] Token::Symbol: $obj
      [3] Token::Word: method
      [1] Token::Symbol: $a
      [2] Token::Symbol: $b

For the expression C<$x ? $a : $b>:

    [3] ternary
      [0] Token::Symbol: $x
      [1] Token::Symbol: $a
      [2] Token::Symbol: $b

=head1 COMPLETE WORKING EXAMPLE

See C<examples/parse_expr.pl> in the distribution for a complete script
that parses any Perl expression and dumps the AST.

Usage:

    $ perl examples/parse_expr.pl '$x > 0 ? "yes" : "no"'
    AST for: $x > 0 ? "yes" : "no"
    [6] ternary
      [2] binop(>)
        [0] Token::Symbol: $x
        [1] Token::Number: 0
      [3] Token::Quote::Double: "yes"
      [4] Token::Quote::Double: "no"

=head1 DEPENDENCIES

=over 4

=item * L<Moo> - Object system

=item * L<PPI> - Perl parser (provides input tokens)

=item * L<Pl::OpcodeTree> - AST storage

=item * L<Pl::PExpr::Config> - Operator precedence and function specs

=item * L<Pl::PExpr::TokenUtils> - Token classification

=item * L<Pl::PExpr::StringInterpolation> - String interpolation handling

=back

=head1 SEE ALSO

=over 4

=item * L<Pl::Parser> - Statement-level parser that uses Pl::PExpr for
expressions, generates Common Lisp

=item * L<Pl::ExprToCL> - Code generator that transforms the Pl::PExpr
AST into Common Lisp

=item * L<Pl::Environment> - Tracks constants, prototypes, and packages

=item * L<PPI> - The Perl parser that provides the input tokens

=back

=head1 AUTHOR

Bernt Budde

=head1 LICENSE

This library is free software; you can redistribute it and/or modify
it under the same terms as Perl itself.

=cut
