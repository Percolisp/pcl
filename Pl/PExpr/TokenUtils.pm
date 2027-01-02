# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::PExpr::TokenUtils;

use v5.20;
use strict;
use warnings;

use Moo;
use Scalar::Util ();
use Pl::PExpr::Config ();
use Pl::InterpScan ();

sub is_atomic {
  my $self      = shift;
  my $stmt      = shift;

  return 1
      if $self->is_string($stmt) || $self->is_number($stmt)
      || $self->is_var($stmt);

  # Note: s/// and tr/// are NOT atomic - they need a target ($_)
  # They're handled by is_regexp() and wrapped with '$_ =~' if standalone

  # $#arr - array last index
  return 1 if ref($stmt) eq 'PPI::Token::ArrayIndex';

  return undef;
}

sub is_regexp {
  my $self      = shift;
  my $stmt      = shift;

  # Match, Substitute (s///), or Transliterate (tr///, y///)
  return 1
      if ref($stmt) =~ /PPI::Token::Regexp::(Match|Substitute|Transliterate)/;

  return undef;
}

sub is_string {
  my $self      = shift;
  my $stmt      = shift;

  return 1 # , $stmt->content)
      if ref($stmt) =~ /PPI::Token::Quote::Single/;

  # q{...} - literal quoting, no interpolation (like single-quoted)
  return 1
      if ref($stmt) eq 'PPI::Token::Quote::Literal';

  if (ref($stmt) =~ /PPI::Token::Quote::Double/) {
    # Check if interpolation is needed
    my $content = $stmt->content();
    # Remove quotes and check for $ or @
    my $inner = $content;
    $inner =~ s/^"//;
    $inner =~ s/"$//;

    # Return 2 if interpolation needed, 1 if plain string.
    # Strip \\ pairs first so \\$var is seen as interpolatable
    # (two backslashes = one literal backslash, $ is still a variable).
    (my $tmp = $inner) =~ s/\\\\/\x00\x00/g;
    if ($tmp =~ /(?<!\\)[\$\@]/) {
      return 2;  # Needs interpolation
    }
    return 1; # Plain double-quoted string
  }

  # Handle qq{} and other Quote::Interpolate forms
  if (ref($stmt) eq 'PPI::Token::Quote::Interpolate') {
    my $content = literal_section($stmt, 0) // '';

    # Return 2 if interpolation needed, 1 if plain
    (my $tmp = $content) =~ s/\\\\/\x00\x00/g;
    if ($tmp =~ /(?<!\\)[\$\@]/) {
      return 2;  # Needs interpolation
    }
    return 1;
  }

  return undef;
}

sub is_number {
  my $self      = shift;
  my $stmt      = shift;

  return 1 # , $stmt->content)
      if ref($stmt) =~ /PPI::Token::Number/;
  return undef;
}

sub is_var {
  my $self      = shift;
  my $stmt      = shift;

  # Handle filehandes, *foo etc too.
  # Also handle magic variables like $/, $_, $1, etc.
  return 1 # , $stmt->content)
      if ref($stmt) =~ /PPI::Token::(Symbol|Magic)/;
  return undef;
}

# "->"
sub is_arrow_op {
  my $self      = shift;
  my $stmt      = shift;

  return 1
      if ref($stmt) eq 'PPI::Token::Operator' && $stmt->content() eq '->';
  return undef;
}

# The five brace predicates (#387 family 34, s413): one line each, the same
# truth table (1 / undef), and deliberately NO shared helper — is_hash_braces
# is the hottest predicate in the compiler (92 k calls in the s413 12-file
# sample, 176 k in s411's); a call layer here is a measurable compile-time
# cost, which is also why Pl::PExpr calls these five as plain functions.
sub is_arr_or_hash_braces {
  my (undef, $stmt) = @_;
  return ref($stmt) eq 'PPI::Structure::Subscript'
      && ($stmt->start() eq '[' || $stmt->start() eq '{') ? 1 : undef;
}

sub is_arr_braces {
  my (undef, $stmt) = @_;
  return ref($stmt) eq 'PPI::Structure::Subscript' && $stmt->start() eq '[' ? 1 : undef;
}

# Not for code. :-)
sub is_hash_braces {
  my (undef, $stmt) = @_;
  return ref($stmt) eq 'PPI::Structure::Subscript' && $stmt->start() eq '{' ? 1 : undef;
}

sub is_inline_hash {
  my (undef, $stmt) = @_;
  return ref($stmt) eq 'PPI::Structure::Constructor' && $stmt->start() eq '{' ? 1 : undef;
}

sub is_inline_arr {
  my (undef, $stmt) = @_;
  return ref($stmt) eq 'PPI::Structure::Constructor' && $stmt->start() eq '[' ? 1 : undef;
}

sub is_token_operator {
  my $self      = shift;
  my $stmt      = shift;

  # Handle standard operators
  if (ref($stmt) eq 'PPI::Token::Operator') {
    return $stmt->content();
  }

  # Handle Cast tokens (deref operators: $, @, %, &, *)
  # These act as prefix operators for dereference
  if (ref($stmt) eq 'PPI::Token::Cast') {
    return $stmt->content();
  }

  # Handle word-form binary operators (PPI::Token::Word)
  # PPI tokenizes 'isa' as a Word, not an Operator.
  if (ref($stmt) eq 'PPI::Token::Word') {
    my $word = $stmt->content();
    return $word if $word eq 'isa';
  }

  return undef;
}

sub is_list {
  my $self      = shift;
  my $stmt      = shift;

  return 1
      if ref($stmt) eq 'PPI::Structure::List';
  return undef;
}

# This can be both a sub name and a bareword as a filehandle (won't
# work from v5.30!)
sub is_word {
  my $self      = shift;
  my $stmt      = shift;

  return 1
      if ref($stmt) eq 'PPI::Token::Word';
  return undef;
}

# Instead of PPI Expr, represents a packed node tree.
sub is_internal_node_type {
  my $self      = shift;
  my $node      = shift;

  return (defined $node->{type} ? $node->{type} : 1)
      if ref($node) eq 'PPIreference';
  return undef;
}

# ---- the ONE below-assignment precedence table (task #138) ----------------
#
# Plain subs, not methods: both statement parsers (Pl::Parser and
# Pl::Parser2) need this classification, and neither holds a TokenUtils
# object.  It lives here because it is token-classification knowledge, and
# because the review (docs/v2-code-review.md §2) found it hand-rolled in
# three places and MISSING from five more — each copy a separate bug.
#
# Perl parses `$x = A, B` / `$x = A or B` as `($x = A), B` / `($x = A) or B`:
# assignment (and OP=) binds TIGHTER than `,`/`=>`/`or`/`and`/`xor`.  Any
# statement handler that slices "everything after the `=`" as the initializer
# folds such a tail into the value (op/lex_assign.t: `$a = readlink 'x','y'`
# must leave $a undef).
#
# lowprec_idx: index of the first DEPTH-0 operator below assignment
# precedence at or after $from, or undef when the run is clean.  Structures
# (parens / braces / subscripts) are single PPI children, so a scan over a
# statement's schildren only ever sees depth-0 operators.
sub lowprec_idx {
  my ($toks, $from) = @_;
  for my $i (($from // 0) .. $#$toks) {
    my $t = $toks->[$i];
    return $i if $t->isa('PPI::Token::Operator')
      && $t->content =~ /^(?:,|=>|or|and|xor)$/;
  }
  return undef;
}

# May the run $toks[$from .. $idx-1] be a PARENLESS list operator whose
# argument list swallows the operator at $idx?  Only `,`/`=>` are ambiguous:
# a rightward list operator's arguments run to the closing paren, the `;`, or
# an operator BELOW list-operator precedence -- i.e. `not`/`and`/`or`/`xor`,
# which are therefore always a safe split point.  For a comma the answer is
# conservative: a bare Word not immediately followed by its own paren list may
# be a list operator eating the comma (`state $c = \substr $s, 0, 1`), so the
# split is declined.  A caller that can hand the WHOLE run to the expression
# parser should do that instead of splitting -- PExpr owns the ambiguity, and
# only a caller that must interpose code between head and tail needs to split.
#
# Two kinds of bare Word provably eat NO comma, so they do not decline (#5005,
# `local $_ = shift, return;`): a DECLARATOR (`my` `our` `local` `state` -- a
# term-taking keyword, never a list operator) and a core builtin whose CORE
# prototype takes at most ONE argument (`shift` `pop` `lc` `ref` `time` ...,
# perl's named unary and nullary operators bind tighter than the comma; asked
# of the running perl, `Pl::PExpr::Config::core_takes_one_arg`).
sub lowprec_split_safe {
  my ($toks, $from, $idx) = @_;
  return 1 if $toks->[$idx]->content =~ /^(?:or|and|xor)$/;
  for my $i ($from .. $idx - 1) {
    my $t = $toks->[$i];
    next unless $t->isa('PPI::Token::Word');
    next if $t->content =~ /\A(?:my|our|local|state)\z/;
    next if Pl::PExpr::Config::core_takes_one_arg($t->content);
    my $nx = $toks->[$i + 1];
    return 0 unless $nx && $nx->isa('PPI::Structure::List');
  }
  return 1;
}

# ---- the ONE compound-assignment operator set (task #140) -----------------
#
# Perl's `OP=` operators, complete.  This existed as FOUR hand-rolled copies
# and two of them omitted the string-bitwise trio `&.= |.= ^.=` (feature
# 'bitwise'); both omissions were live divergences (s316v):
#   - %RANGE_SPLIT_STOP (VarAnnotator): `for ($y |.= "a" .. 3)` split at the
#     `..` and ran 4 iterations — but assignment binds LOOSER than `..`, so
#     the range is the assignment's RHS and perl runs ONE;
#   - the state-decl normalization (Parser2): `state ($u) |.= "a"` never got
#     rewritten to `state $u ; $u |.= "a"`, and yielded undef.
# Order matters for text matching: longest first, so `**=` is tried before
# `*=` and `&.=` before `&=`.
my @COMPOUND_ASSIGN = sort { length($b) <=> length($a) || $a cmp $b }
  qw(+= -= *= /= %= **= x= .=
     ||= &&= //=
     <<= >>= &= |= ^= &.= |.= ^.=);
my %COMPOUND_ASSIGN = map { $_ => 1 } @COMPOUND_ASSIGN;
my $COMPOUND_ASSIGN_ALT = join '|', map { quotemeta } @COMPOUND_ASSIGN;

# The set itself, longest-first — for callers that need to build their own
# lookup table (a stop-set, a hash keyed on more than these).
sub compound_assign_ops { return @COMPOUND_ASSIGN }

# Is this token content an `OP=` operator?  (`=` itself is NOT included —
# ask is_assign_op for that.)
sub is_compound_assign { return defined $_[0] && $COMPOUND_ASSIGN{ $_[0] } ? 1 : 0 }

# Any assignment operator: `=` or an `OP=`.
sub is_assign_op {
  return 0 unless defined $_[0];
  return 1 if $_[0] eq '=';
  return is_compound_assign($_[0]);
}

# Alternation for scanning raw SOURCE TEXT (where there are no PPI tokens to
# ask).  Callers must still exclude `==` themselves with a `(?!=)` tail — an
# `OP=` never legally abuts another `=`.
sub compound_assign_text_re { return qr/(?:$COMPOUND_ASSIGN_ALT)/ }

# --- Source SITE of an element: "where does this sit, and in which file?" ----
#
# Perl's compile-time decisions are top-down: a bareword is a call only if the
# name is already known where the call site is COMPILED (task #266).  Answering
# that needs two positions and the knowledge that they are comparable at all —
# positions from two different PPI documents (a bundled module, an eval string)
# are not.  So the document's identity is part of the site.
#
# Returns undef for a synthesized or detached element with no location; every
# caller must read that as "unknown", never as "before".
#
# The site of a BODILESS sub declaration (`sub NAME;`, `sub NAME (PROTO);`)
# says so (`forward`): its prototype record does not displace an earlier one
# whose sub HAS a body -- perl warns "Prototype mismatch" and keeps the
# defined sub's prototype (Environment::_sited_record, ir-spec 5.2).
sub decl_site {
  my ($elem) = @_;
  return undef unless ref($elem) && Scalar::Util::blessed($elem)
                   && $elem->can('location') && $elem->can('top');
  my $loc = $elem->location or return undef;
  my $top = $elem->top      or return undef;
  my $site = { doc => Scalar::Util::refaddr($top), pos => [ $loc->[0], $loc->[1] ] };
  $site->{forward} = 1 if $elem->isa('PPI::Statement::Sub') && !$elem->block;
  # Where a declaration's body ENDS: its name is not known inside it (#7624).
  if ($elem->isa('PPI::Statement::Sub') && $elem->block) {
    my $l = $elem->last_element;
    $l = $l->finish if ref($l) && $l->isa('PPI::Structure') && $l->finish;
    my $e = ref($l) ? $l->location : undef;
    $site->{end} = [ $e->[0], $e->[1] ] if $e;
  }
  return $site;
}

# Is this PPI::Token::HereDoc a RAW (non-interpolating) heredoc?  THE one
# predicate — every site that asks "does this heredoc interpolate?" calls it
# (#301).  A heredoc is raw exactly when its terminator is SINGLE-quoted, and
# perl allows both `~` (indented form) and whitespace between `<<` and a
# QUOTED terminator: all of `<<'E'`, `<< 'E'`, `<<~'E'`, `<<~ 'E'` are raw.
# Four hand-written regexes used to answer this and every one of them was
# narrower than perl: PExpr's `/^<<'/` missed both `~` and the space, the three
# Parser2 copies missed the space.  A miss is SILENT-WRONG — the text is run
# through string interpolation, so `$x`/`@y` vanish and `\n` collapses to a
# newline, with no diagnostic (closure.t RT #23265's fresh_perl source).
#
# Reads `{_heredoc_content}` first: the rename passes rewrite a heredoc's
# marker there, and content() still holds the original.
sub heredoc_is_raw {
  my ($t) = @_;
  return 0 unless ref($t) && Scalar::Util::blessed($t)
               && $t->isa('PPI::Token::HereDoc');
  return (($t->{_heredoc_content} // $t->content) =~ /^<<~?\s*'/) ? 1 : 0;
}

# Is this heredoc a COMMAND heredoc (`<<`TAG``)?  Same shape question as
# heredoc_is_raw and the same spelling latitude: perl allows `~` and
# whitespace between `<<` and the quoted terminator, so `` <<`E` ``,
# `` << `E` `` and `` <<~`E` `` are all one.  A backtick-terminated heredoc is
# `readpipe` with a heredoc body: the text INTERPOLATES like `<<"E"` and is
# then RUN, and its value is the child's stdout.  PCL used to lower it exactly
# like `<<"E"` — the command line itself came back as the value, silently
# (task #702).
sub heredoc_is_command {
  my ($t) = @_;
  return 0 unless ref($t) && Scalar::Util::blessed($t)
               && $t->isa('PPI::Token::HereDoc');
  return (($t->{_heredoc_content} // $t->content) =~ /^<<~?\s*`/) ? 1 : 0;
}

# --- Can this run of code REACH a dynamic loop exit?  (task #1022, #1162) ---
#
# THE LICENCE for a dynamic-exit frame (ir-spec §6.2, Kind-A gate
# `dyn-loop-exit`), as ruled by Fable in s470.  Perl's unlabelled `last`/
# `next`/`redo` acts on the innermost DYNAMICALLY enclosing loop, so a loop
# that can reach such an exit must catch it — and a loop that cannot must be
# emitted exactly as before, because the frame costs ~4.8 MB of SBCL COMPILE
# IR per `catch` (measured, task #1162: 88 frames in one 64 KB top-level form
# took `t/op/loopctl.t` past the default 1 GB heap and it produced no rows at
# all).
#
# $SET is the compilation unit's MAY-DYN-EXIT set (Environment::dyn_exit_subs,
# computed by Pl::Parser2::_may_dyn_exit_set).  A run of code can reach a
# dynamic exit when it either CONTAINS a marked site — which, inside a loop
# body, means a nested `sub {…}` carrying one, the `{ foo(sub { …; last }) }`
# shape of t/op/rt119311.t — or names one of the set's subs, which is the
# direct-call reading: `f()`, `f $x`, `&f`.
#
# A STRING EVAL counts too (task #1244 (b)).  Its text is compiled as its own
# unit, so this compiler cannot see whether it performs a loop exit — and perl
# says it can: `for (1..3) { eval q{last} }` exits the loop on the first
# iteration, with `$@` empty (probed).  The text is not knowable at compile
# time, so the only sound answer is "it may", which costs a frame on a loop
# whose body string-evals and nothing anywhere else.
#
# AN INDIRECT CALL counts for exactly the same reason (task #1244 (c)):
# `$c->()`, `&$c`, `&{$c}`, `$o->$m` name no sub, so the callee is a run-time
# value and this walk cannot follow it.  perl exits the loop from every one of
# those spellings (probed), so "it may" is again the only sound answer.  It is
# also what makes an exit from a MODULE work when the call is indirect — the
# frame is here, and the callee's own unit emits the throw.
#
# WHAT IT DELIBERATELY DOES NOT SEE, and this is the ruled residue that
# `docs/not-supported.md` names: an exit reached by a DIRECT named call into
# ANOTHER compilation unit (`Some::Module::f()` where `f` does a bare `last`).
# That exit meets no frame and takes the perl-shaped `Can't "last" outside a
# loop block` die at its own site — LOUD, never a silently un-taken exit.
sub may_dyn_exit {
  my ($elems, $set) = @_;
  return 0 unless ref $set;
  my $have_names = %$set ? 1 : 0;
  for my $el (@$elems) {
    next unless ref($el) && Scalar::Util::blessed($el);
    for my $t ($el->isa('PPI::Token') ? ($el) : $el->tokens) {
      return 1 if is_indirect_call_token($t);
      return 1 if $have_names && grep { $set->{$_} } named_sub($t);
      next unless $t->isa('PPI::Token::Word');
      # a marked exit site sitting in a nested sub inside this run
      return 1 if defined $t->{_pcl_dyn_loop_exit};
      return 1 if is_string_eval_word($t);
    }
  }
  return 0;
}

# The name, as the exit tables key it, of a sub token T may call: a word, or
# the ONE Symbol token PPI makes of `&f' / `&P::f' (#7857).
sub named_sub {
  my ($t) = @_;
  return $t->content if $t->isa('PPI::Token::Word');
  return $t->isa('PPI::Token::Symbol') && $t->content =~ /^&(?:.*(?:::|'))?(\w+)\z/s ? $1 : ();
}

# Is this token the head of an INDIRECT call — a call whose callee is a value,
# not a name this compiler can follow (`$c->()`, `&$c`, `&{$c}`, `$o->$m`)?
# `$o->NAME` is NOT one: the bare method name is read by the name test above.
sub is_indirect_call_token {
  my ($t) = @_;
  return 0 unless ref($t) && Scalar::Util::blessed($t) && $t->isa('PPI::Token');
  return 1 if $t->isa('PPI::Token::Cast') && $t->content eq '&';
  return 0 unless $t->isa('PPI::Token::Operator') && $t->content eq '->';
  my $nx = $t->snext_sibling or return 0;
  return 1 if $nx->isa('PPI::Structure::List');    # $c->(…)
  return 1 if $nx->isa('PPI::Token::Symbol');      # $o->$m(…)
  return 0;
}

# THE ONE LIST OF EVAL WORDS (#5271, s543k): the words whose operand is perl
# TEXT compiled at run time in the caller's pad -- `eval` and `evalbytes`
# (perlfunc: "evalbytes ... behaves like eval EXPR except that it always
# parses its argument as a string of bytes"), each also spelled `CORE::`.
# Every "is a string eval here?" test asks eval_word() for the WORD (and keeps
# its own `eval BLOCK` negative), so a lexical that is promoted, frozen or
# licensed because "no eval names it" cannot miss an `evalbytes` (or a
# `CORE::eval`).  The cheap BAREWORD negatives are this predicate's own -- a
# word that is a method name (`->eval`), a fat-comma KEY (`evalbytes =>`, the
# feature tables of feature.pm / experimental.pm: counting it made
# experimental.pm's `_enable` capture refusal fire), a sub's NAME (`sub eval`)
# or an `&` call is no eval of any kind.  A user's sub named `evalbytes` called
# as a word (no feature in force) is counted: every such test is conservative
# in that direction, and only the lowering (ExprToCL) decides the keyword.
my %EVAL_WORD = map { $_ => 1 } qw(eval CORE::eval evalbytes CORE::evalbytes);
sub eval_word {
  my ($t) = @_;
  return 0 unless ref($t) && Scalar::Util::blessed($t) && $t->isa('PPI::Token::Word')
               && $EVAL_WORD{ $t->content };
  my $prev = $t->sprevious_sibling;
  return 0 if $prev && $prev->isa('PPI::Token::Operator')
              && ($prev->content eq '->' || $prev->content eq '&');
  return 0 if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
  my $nx = $t->snext_sibling;
  return 0 if $nx && $nx->isa('PPI::Token::Operator') && $nx->content eq '=>';
  return 1;
}

# How many `e` modifiers a substitution token carries: 0 for any other token,
# 2 or more = its replacement's VALUE is compiled at run time, a string eval
# (perlop "ee").  PPI's get_modifiers answers `e => 1` for `ee`, so the second
# one survives in the token's TEXT only.
sub subst_e_count {
  my ($t) = @_;
  return 0 if !$t->isa('PPI::Token::Regexp::Substitute');
  my ($mods) = $t->content =~ /([A-Za-z]*)\z/;
  return $mods =~ tr/e//;
}

# Is this Word a STRING `eval` — the one spelling whose body is compiled as a
# separate unit, so its loop-control statements cannot be seen from here?
# `eval BLOCK` is not one: its `last` is either lexical (and already right) or
# a call this unit can follow by name.  The two negatives are the cheap
# bareword ones — a method name and a fat-comma key.
sub is_string_eval_word {
  my ($t) = @_;
  return 0 unless eval_word($t);
  my $nx = $t->snext_sibling;
  return 0 if $nx && $nx->isa('PPI::Structure::Block');
  return 1;
}

# THE OPERAND OF A DECLARATOR WORD (`my` `our` `state` `local`), looking
# through ONE `\`: perl's declared-reference spelling `my \X` IS `\my X`
# (perlref "Declaring a Reference to a Variable"; task #332), so `my \$x`,
# `my \@a` and `my \($a, $b)` declare `$x`, `@a`, `$a` and `$b`.  The element
# after the word, or after its `\`; undef when there is none.  ONE reading for
# every reader of a declarator's names (the binder, Parser2's declarator scan).
sub declarator_operand {
  my ($w) = @_;
  my $nx = $w->snext_sibling or return undef;
  return $nx unless declared_ref_cast($nx);
  return $nx->snext_sibling;
}

# Is ELEM the `\` of a declared reference (`my \$x`)?
sub declared_ref_cast {
  my ($e) = @_;
  return ($e && Scalar::Util::blessed($e) && $e->isa('PPI::Token::Cast')
          && $e->content eq '\\') ? 1 : 0;
}

# Does site A sit at or before site B?  1 / 0, or undef when the two are not
# comparable (either site unknown, or they come from different documents).
sub site_precedes {
  my ($a, $b) = @_;
  return undef unless $a && $b && defined $a->{doc} && defined $b->{doc};
  return undef unless $a->{doc} == $b->{doc};
  return 1 if $a->{pos}[0] < $b->{pos}[0];
  return 0 if $a->{pos}[0] > $b->{pos}[0];
  return $a->{pos}[1] <= $b->{pos}[1] ? 1 : 0;
}


# ==========================================================================
# IS THIS OCCURRENCE WRITTEN?  (#7810 member 1; ir-spec 5.2)
# ==========================================================================
#
# ONE answerer, read off the TOKENS around the occurrence, for every variable:
# a `my', a captured `my', `$_', and `$_[N]' (FIRST = its Symbol, LAST = its
# subscript).  Asked by the callee's `writes_args' fact (Parser2), by the raw
# slot of a captured or unparsed variable (VarAnnotator) and by the raw topic
# (Parser2::_topic_raw_ok).  A write form is added HERE, once.
#
# The answer is the WAY the occurrence is written, '' for a read:
#
#   assign incdec bind   `X = ...' and every OP=, a LIST target (`(my $t, X) =
#                        ...'), `X++', `X =~ s///' / `tr///' / `m//g' (its pos)
#   match                `X =~ /re/' without /g: writes nothing, but the
#                        operator is lowered over a place
#   ref                  `\X', `\(X)', `\substr(X, ...)'
#   local                `local X'
#   alias                an element of a foreach / map / grep list whose body
#                        writes the topic
#   loop                 X is itself a plain foreach variable
#   builtin              the operand a builtin stores into (arg_writing_builtin)
#   vivify               a dereference perl stores a new reference through
#   call                 an argument of a sub: the alias travels on, and only
#                        the reader knows what it may ask about the callee
#   invocant             `X->m': the method's $_[0].  A raw slot is copied back
#                        by the call, so only the callee's own fact counts it
#   cell                 a 'call' of `substr(X, ...)' / `vec': the callee
#                        writes X through the magic value
#
# An unsure answer is a WAY: a needless one costs a slower slot, a missing one
# loses a store.

# Operators whose result is a new VALUE: no alias of an operand gets through.
# `&& || //  ? :  ,  and or' and the parens hand the operand itself on.
my %VALUE_OP = map { $_ => 1 } qw(
  + - * / % ** . x == != < > <= >= <=> eq ne lt gt le ge cmp isa ~~ .. ...
  << >> & | ^ &. |. ^. ! ~ ~. =~ !~ ^^ not xor), map { "-$_" } 'a' .. 'z', 'A' .. 'Z';

# Builtins that CONSUME values, so an operand of theirs is copied.  A callee
# not listed may write its arguments.  (map, grep, sort, reverse and scalar
# hand their operand's ALIAS on and have arms of their own.)
my %ARG_VALUE_FN = map { $_ => 1 } qw(
  defined ref exists delete wantarray return
  join sprintf printf print say die warn
  push unshift shift pop splice keys values each
  split length uc lc ucfirst lcfirst index rindex abs int
  if unless while until elsif);

# Builtins that VIVIFY the undefined reference they dereference:
# `push @{ $_[0] }, 7`, `keys %{ $_[0] }`, `exists ${ $_[0] }{k}`.
my %DEREF_VIVIFY_FN = map { $_ => 1 } qw(
  push unshift shift pop splice keys values each exists delete map grep);

sub written_by {
  my ($first, $last) = @_;
  $last //= $first;
  # `@_ = ...' stores into the container, not through its aliases.
  my $array = $first == $last && $first->content =~ /^[\@%]/ ? 1 : 0;
  if ($first->parent && $first->parent->isa('PPI::Statement::Compound')) {
    my $p = $first->sprevious_sibling;       # `for X (...)'; `for my X' is a new one
    return $p && $p->content =~ /^(?:my|our|state)\z/ ? '' : 'loop';
  }
  return 'vivify' if !$array && _deref_vivifies($first, $last);
  my $cell = 0;                              # went through substr / vec
  while (1) {
    my $way = _adjacent_way($first, $last, $array);
    if (!defined $way) {
      ($way, $first, $last) = _operand_way($first, $last, $array);
      $cell ||= $first && $first->isa('PPI::Token::Word') && $first->content =~ /(?:substr|vec)\z/;
    }
    next if !defined $way;                   # one group or call further out
    return $cell && $way eq 'call' ? 'cell' : $way;
  }
}

# The tokens right beside the operand: a way, '', or undef = nothing here
# decides.  May not be asked of a dereferenced one (`@$x').
sub _adjacent_way {
  my ($first, $last, $array) = @_;
  my $next = $last->snext_sibling;
  my $prev = $first->sprevious_sibling;
  my $nop  = $next && $next->isa('PPI::Token::Operator') ? $next->content : '';
  # `->', `++' and `--' bind tighter than a cast, every other operator looser:
  # `++X > 2' is asked its `++' before its `>'.
  return 'incdec' if grep { $_ && $_->isa('PPI::Token::Operator') && $_->content =~ /^(?:\+\+|--)\z/ } $next, $prev;
  if ($nop eq '->') {
    my $m = $next->snext_sibling;
    return $m && !$m->isa('PPI::Structure::List') && arrow_calls($next) ? 'invocant' : '';
  }
  return $prev->content eq '\\' ? 'ref' : '' if $prev && $prev->isa('PPI::Token::Cast');
  if ($nop ne '') {
    my $c = $nop;
    return $array ? '' : 'assign' if is_assign_op($c);
    return _bind_way($next->snext_sibling) if $c eq '=~' || $c eq '!~';
    # `(X) x 2' repeats the ALIAS; every other one of these makes a value.
    return '' if $c eq '?' || $VALUE_OP{$c} && !($c eq 'x' && $first->isa('PPI::Structure::List'));
    return 'assign' if $c eq ':' && !$array && _assigned_after($next);
  }
  return undef if !$prev;
  if ($prev->isa('PPI::Token::Operator')) {
    my $c = $prev->content;
    return '' if is_assign_op($c);
    return '' if $VALUE_OP{$c} && !($c eq '+' && _is_unary_plus($prev));
  }
  return 'local' if !$array && $prev->isa('PPI::Token::Word') && $prev->content eq 'local';
  return undef;
}

# A `->` that CALLS code (#6641): whatever follows it but a subscript
# (`->[0]`, `->{k}`: a deref) or a postfix deref of DATA (`->@*`, `->%*`,
# `->$*`, `->$#*`, a slice `->@[…]` / `->@{…}` / `->%[…]` / `->%{…}`).  A
# List is a code-ref call (`$c->(…)`); a Word is a METHOD name -- also one
# spelled like a keyword or an allowlisted builtin (`$o->next`, `->print`,
# `->values`), a `SUPER::` or qualified one --; a Symbol is a computed
# method (`->$m`, `->$m(…)`); any other Cast (`->${\ …}`, `->&*`) calls too.
sub arrow_calls {
  my ($arrow) = @_;
  my $nx = $arrow->snext_sibling or return 1;
  return 0 if $nx->isa('PPI::Structure::Subscript');
  if ($nx->isa('PPI::Token::Cast')) {
    my $c = $nx->content;
    return 0 if $c =~ /^(?:\$\#?|\@|%)\*\z/;
    my $sub = $nx->snext_sibling;
    return 0 if ($c eq '@' || $c eq '%') && $sub && $sub->isa('PPI::Structure::Subscript');
  }
  return 1;
}

# What `X =~ TARGET' does to X.
sub _bind_way {
  my ($t) = @_;
  return 'bind' if !$t;
  return 'match' if !$t->isa('PPI::Token::Regexp');
  my $mods = $t->get_modifiers || {};
  return $mods->{g} ? 'bind' : 'match' if $t->isa('PPI::Token::Regexp::Match');
  return $mods->{r} ? 'match' : 'bind';
}

# `C ? X : Y = V' assigns the chosen arm: is there an assignment behind the
# `:' of X's ternary, in the same operand?
sub _assigned_after {
  my ($e) = @_;
  while ($e = $e->snext_sibling) {
    next if !$e->isa('PPI::Token::Operator');
    return 1 if is_assign_op($e->content);
    return 0 if $e->content =~ /^(?:,|=>|and|or|xor)\z/;
  }
  return 0;
}

# A unary `+' is no operation: `f(+$x)' passes $x itself.
sub _is_unary_plus {
  my ($op) = @_;
  my $p = $op->sprevious_sibling or return 1;
  return $p->isa('PPI::Token::Word') || $p->isa('PPI::Token::Operator') && $p->content !~ /^(?:\+\+|--)\z/;
}

# The word whose operand the word TOK is, and the operand's number, or ():
# `close FH', `pipe(R, W)'.
sub operand_callee {
  my ($tok) = @_;
  $tok = $tok->{_src} // $tok;
  my ($w, $idx) = _list_operator_before($tok);
  return ref($w) ? ($w, $idx) : () if defined $w;
  my $up = $tok->parent;
  $up = $up->parent if $up && $up->isa('PPI::Statement');
  return () if !$up || !$up->isa('PPI::Structure::List');
  my $p = $up->sprevious_sibling;
  return () if !$p || !$p->isa('PPI::Token::Word');
  my $arrow = $p->sprevious_sibling;
  return () if $arrow && $arrow->isa('PPI::Token::Operator') && $arrow->content eq '->';   # a method
  return ($p, _comma_count($tok));
}

# Whose operand is FIRST .. LAST?  Returns (WAY), or (undef, F, L) = the
# operand is handed on as a part of F .. L, which is asked next.
sub _operand_way {
  my ($first, $last, $array) = @_;
  my ($w, $idx) = _list_operator_before($first);
  return ('') if defined $w && !ref $w;                 # the right side of an `='
  return _callee_way($w, $idx, $array) if $w;
  # Nothing at this level: the bracket around it.
  my $up = $first->parent;
  my $stmt = $up && $up->isa('PPI::Statement') ? $up : undef;
  $up = $up->parent if $stmt;
  if ($stmt && $up && $up->isa('PPI::Structure::Block') && $up->schildren == 1) {
    my $do = $up->sprevious_sibling;                    # `do { X }' is X (#1008); of more statements, a copy
    return (undef, $do, $up) if $do && $do->isa('PPI::Token::Word') && $do->content eq 'do';
  }
  return ('') if !$up || !$up->isa('PPI::Structure::List');
  my $co = $up->parent;
  return (_loop_way($co, $up)) if $co && $co->isa('PPI::Statement::Compound');
  my $n = $up->snext_sibling;                           # `(LIST)[I]'
  my $end = $n && $n->isa('PPI::Structure::Subscript') ? $n : $up;
  my $p = $up->sprevious_sibling;
  if ($p && $p->isa('PPI::Token::Word') && $p->content !~ /^(?:my|our|state|local|return|for|foreach|if|unless|while|until)\z/) {
    return _callee_way($p, _comma_count($first), $array);
  }
  return ('call') if $p && ($p->isa('PPI::Token::Symbol') || $p->isa('PPI::Structure::Subscript')
                            || $p->isa('PPI::Structure::List')
                            || $p->isa('PPI::Token::Operator') && $p->content eq '->'
                            || $p->isa('PPI::Structure::Block') && _is_code_deref($p));
  # Plain grouping, a declarator's list, a modifier's or a block call's.
  $up = $p if $p && $p->isa('PPI::Token::Word') && $p->content =~ /^(?:my|our|state)\z/;
  return (undef, $up, $end);
}

# `&{ ... }(ARGS)'
sub _is_code_deref {
  my ($b) = @_;
  my $c = $b->sprevious_sibling;
  return $c && $c->isa('PPI::Token::Cast') && $c->content eq '&';
}

# The commas in front of an operand, inside its own bracket.
sub _comma_count {
  my ($e) = @_;
  my $n = 0;
  while ($e = $e->sprevious_sibling) {
    $n++ if $e->isa('PPI::Token::Operator') && $e->content =~ /^(?:,|=>)\z/;
  }
  return $n;
}

# The paren-less list operator an operand belongs to: (WORD, the operand's
# index), ('') when the operand is on the right of an assignment, or ().
sub _list_operator_before {
  my ($first) = @_;
  my ($idx, $e) = (0, $first);
  while ($e = $e->sprevious_sibling) {
    if ($e->isa('PPI::Token::Operator')) {
      my $c = $e->content;
      if ($c eq ',' || $c eq '=>') { $idx++; next }
      return () if $c =~ /^(?:and|or|xor)\z/;
      return ('') if !$idx && is_assign_op($c);
      next;
    }
    next if !$e->isa('PPI::Token::Word');
    my $c = $e->content;
    next if $c =~ /^(?:my|our|state|local)\z/;
    my $p = $e->sprevious_sibling;
    next if $p && $p->isa('PPI::Token::Operator') && $p->content eq '->';   # a method name
    my $n = $e->snext_sibling;
    if ($n != $first) {
      next if $n->isa('PPI::Structure::List');                              # a call of its own
      next if $n->isa('PPI::Token::Operator') && $n->content !~ /^(?:-|\+|!|~|\+\+|--|not|-[A-Za-z])\z/;
      next if $n->isa('PPI::Structure::Block') && $c =~ /^(?:do|eval|sub)\z/;
      next if $idx && _takes_one_operand($c);
    }
    # `print FH X': the handle word is no callee.
    return ($p, $idx) if $p && $p->isa('PPI::Token::Word') && $p->content =~ /^(?:print|printf|say)\z/
                         && Pl::Bareword::kind($c, 'print', {}) eq 'handle';
    return ($e, $idx);
  }
  return ();
}

# Does the builtin NAME end at the first comma (a named unary, or a word that
# takes nothing)?  Asked of perl, as Config::is_core_keyword does.
my %ONE_OPERAND = map { $_ => 1 } qw(defined scalar undef exists delete);
sub _takes_one_operand {
  my ($name) = @_;
  $name =~ s/^CORE:://;
  return $ONE_OPERAND{$name} //= do {
    my $p = Pl::PExpr::Config::is_core_keyword($name) ? prototype("CORE::$name") : undef;
    defined $p && $p =~ /^;?(?:|[\$_*+]|\\.|\\\[.*\])\z/ ? 1 : 0;
  };
}

# Operand number IDX of the call of word W.  Returns as _operand_way does.
sub _callee_way {
  my ($w, $idx, $array) = @_;
  my $p = $w->sprevious_sibling;
  return ('call') if $p && $p->isa('PPI::Token::Operator') && $p->content eq '->';
  (my $n = $w->content) =~ s/^CORE:://;
  my @run = operand_run($w->snext_sibling);
  if ($n eq 'for' || $n eq 'foreach') {                   # `EXPR for X'
    my @before;
    for (my $e = $w->sprevious_sibling; $e; $e = $e->sprevious_sibling) { push @before, $e }
    return (nodes_write_var(\@before, '$_') ? 'alias' : '');
  }
  if ($n eq 'map' || $n eq 'grep') {
    my @op = call_operands(@run);
    # (PPI calls the block of `map({ ... } LIST)' a constructor)
    my $blk = $op[0] && ($op[0]->isa('PPI::Structure::Block')
                         || $op[0]->isa('PPI::Structure::Constructor') && $op[1]
                            && !($op[1]->isa('PPI::Token::Operator') && $op[1]->content =~ /^(?:,|=>)\z/));
    return ('') if !$blk && !$idx;                        # in the EXPR itself
    return ('alias') if nodes_write_var($blk ? [$op[0]] : (operand_slots(@op))[0], '$_');
    return ('') if $n eq 'map';
  }
  # These hand the operand itself on (perl's sort, reverse and grep answer
  # aliases; `scalar E' is E); the call is `W LAST'.
  my $end = @run && $run[0]->isa('PPI::Structure::List') ? $run[0]
          : @run && $run[0]->isa('PPI::Structure::Block') && @run > 1 && $run[1]->isa('PPI::Structure::List')
          ? $run[1] : $run[-1] // $w;
  return (undef, $w, $end) if $n eq 'sort' || $n eq 'reverse' || $n eq 'grep'
                              || $n eq 'scalar' && !$array;
  return ('builtin') if Pl::VarAnnotator::arg_writing_builtin($n, scalar(operand_slots(call_operands(@run))), $idx);
  return $idx ? ('') : (undef, $w, $end) if $n eq 'substr' || $n eq 'vec';
  return ($ARG_VALUE_FN{$n} || $n eq 'scalar' || Pl::VarAnnotator::arg_writing_builtin($n, 1) ? '' : 'call');
}

# An element of a foreach LIST is aliased by the loop variable (#4086), so it
# is written exactly when the body writes that variable.
sub _loop_way {
  my ($co, $list) = @_;
  my ($for, $var, @body) = (0, '$_');
  my ($before, $lexical) = (1, 0);
  for my $c ($co->schildren) {
    if    ($c == $list)                              { $before = 0 }
    elsif ($c->isa('PPI::Structure::Block'))         { push @body, $c }
    elsif ($before && $c->isa('PPI::Token::Word')) {
      $for     ||= $c->content =~ /^(?:for|foreach)\z/;
      $lexical ||= $c->content =~ /^(?:my|state)\z/;
    }
    elsif ($before && $c->isa('PPI::Token::Symbol')) { $var = $c->content }
  }
  return '' if !$for;
  return !@body || nodes_write_var(\@body, $var) || !$lexical && nodes_call_code(\@body) ? 'alias' : '';
}

# Do the elements NODES write the scalar VAR?  `$_' is also written by a
# construct that names no variable, and by any code they call: a callee sees
# the global topic, which IS the caller's element (`for (@_) { $code->() }').
sub nodes_write_var {
  my ($nodes, $var) = @_;
  return 1 if $var eq '$_' && nodes_call_code($nodes, 1);
  return each_occurrence($nodes, sub {
    my ($canon, $sym, $last) = @_;
    return 1 if !defined $canon;
    return 0 if $canon ne $var;
    my $way = written_by($sym, $last);
    return $way && $way ne 'match' ? 1 : 0;
  });
}

# Do the elements NODES run code this walk cannot read (TOPIC = or write `$_'
# without naming it)?  The code of an interpolation counts, and a text nobody
# can read.  Not seen: a tied variable, an overload handler, a signal hook.
sub nodes_call_code {
  my ($nodes, $topic) = @_;
  for my $t (map { $_->isa('PPI::Token') ? $_ : $_->tokens } @$nodes) {
    return 1 if _calls_code($t) || $topic && _implicit_topic_write($t);
    next if !$t->isa('PPI::Token::Quote') && !$t->isa('PPI::Token::QuoteLike')
         && !$t->isa('PPI::Token::Regexp') && !$t->isa('PPI::Token::HereDoc');
    my (undef, $docs) = interp_reads($t);
    return 1 if !$docs || grep { nodes_call_code([$_], $topic) } @$docs;
  }
  return 0;
}

# Is token T a call into code written elsewhere: a sub by name or by `&', a
# code reference, a method, a string eval, `do FILE', `require'?  A builtin
# runs nothing but the block written beside it, but for sort's comparator.
sub _calls_code {
  my ($t) = @_;
  return arrow_calls($t) if $t->isa('PPI::Token::Operator') && $t->content eq '->';
  my $p = $t->sprevious_sibling;
  if ($t->isa('PPI::Token::Cast') || ref($t) eq 'PPI::Token::Symbol') {
    return $t->content =~ /^&/ && !($p && $p->isa('PPI::Token::Cast') && $p->content eq '\\') ? 1 : 0;
  }
  return 0 if !$t->isa('PPI::Token::Word');
  return 1 if is_string_eval_word($t);
  (my $w = $t->content) =~ s/^CORE:://;
  my $n = $t->snext_sibling;
  return 0 if $n && $n->isa('PPI::Token::Operator') && ($n->content eq '=>' || $n->content eq '->');
  return 0 if !$p && !$n && $t->parent && $t->parent->parent
           && $t->parent->parent->isa('PPI::Structure::Subscript');                    # `$h{key}'
  return 0 if $p && ($p->isa('PPI::Token::Operator') && $p->content eq '->'            # a method: the arrow's
                     || $p->isa('PPI::Token::Word') && $p->content =~ /^(?:next|last|redo|goto|package|sub)\z/);
  return $n && $n->isa('PPI::Structure::Block') ? 0 : 1 if $w eq 'do';
  return 1 if $w eq 'require' || $w eq 'goto';
  if ($w eq 'sort') {                                          # `sort $cmp LIST'
    my @op = call_operands(operand_run($n));
    return @op > 1 && $op[0]->isa('PPI::Token::Symbol') && $op[0]->content =~ /^\$/ && !$op[1]->isa('PPI::Token::Operator')
        && !$op[1]->isa('PPI::Structure::Subscript') ? 1 : 0;
  }
  return $w =~ /^(?:STDIN|STDOUT|STDERR|__\w+__)\z/ || Pl::PExpr::Config::is_core_keyword($w) ? 0 : 1;
}

# A write to $_ that carries NO '$_' token: a bare `s///' or `tr///', a
# chomp / chop without an operand, the readline of a `while'.
sub _implicit_topic_write {
  my ($t) = @_;
  if ($t->isa('PPI::Token::QuoteLike::Readline')) {
    my $s = $t;
    $s = $s->parent while $s && !$s->sprevious_sibling && !$s->isa('PPI::Statement::Compound');
    my $p = $s && $s->sprevious_sibling;
    return $p && $p->isa('PPI::Token::Word') && $p->content =~ /^(?:while|until|for)\z/ && !$t->snext_sibling ? 1 : 0;
  }
  if ($t->isa('PPI::Token::Regexp::Substitute') || $t->isa('PPI::Token::Regexp::Transliterate')) {
    my $prev = $t->sprevious_sibling;
    return 0 if $prev && $prev->isa('PPI::Token::Operator') && $prev->content =~ /^[=!]~\z/;
    return ($t->get_modifiers || {})->{r} ? 0 : 1;
  }
  return $t->isa('PPI::Token::Word') && $t->content =~ /^(?:CORE::)?(?:chomp|chop)\z/
      && !names_operand($t) ? 1 : 0;
}

# Is WORD (shift / pop / chomp) followed by an operand?
sub names_operand {
  my ($w) = @_;
  my $n = $w->snext_sibling or return 0;
  return $n->isa('PPI::Token::Symbol') || $n->isa('PPI::Token::Cast')
      || $n->isa('PPI::Structure::List') && $n->schildren
      || $n->isa('PPI::Token::Word') && $n->content =~ /^(?:my|our|state|local)\z/ ? 1 : 0;
}

# Every occurrence of a scalar or an array under ELEMS, those in the CODE of
# an interpolation included (`"@{[ $x++ ]}"', `s/../$x = 1/e'): CB is called
# with the binder's name of the variable, the Symbol and the occurrence's last
# element, until it answers true.  A text nobody can read is CB's to judge: it
# is called with no name.  Returns CB's last answer.
sub each_occurrence {
  my ($elems, $cb) = @_;
  for my $t (map { $_->isa('PPI::Token') ? $_ : $_->tokens } @$elems) {
    if ($t->isa('PPI::Token::Symbol')) {
      my $canon = eval { Pl::Binder::_sym_canon($t) };
      if ($@) { return 1 if $cb->(); next }
      next if !defined $canon;
      my $n = $t->snext_sibling;
      my $elem = $n && $n->isa('PPI::Structure::Subscript') && $canon ne $t->content;
      $elem ||= $canon =~ /^\@/ && $n && $n->isa('PPI::Structure::Subscript');     # a slice
      return 1 if $cb->($canon, $t, $elem ? $n : $t);
      next;
    }
    next if !$t->isa('PPI::Token::Quote') && !$t->isa('PPI::Token::QuoteLike')
         && !$t->isa('PPI::Token::Regexp') && !$t->isa('PPI::Token::HereDoc');
    my (undef, $docs) = interp_reads($t);
    if (!$docs) { return 1 if $cb->(); next }
    for my $doc (@$docs) { return 1 if each_occurrence([$doc], $cb) }
  }
  return 0;
}

# Is FIRST .. LAST an argument by itself, no operator beside it?
sub _whole_argument {
  my ($first, $last) = @_;
  my ($p, $n) = ($first->sprevious_sibling, $last->snext_sibling);
  return !(grep { $_ && $_->isa('PPI::Token::Operator') && $_->content !~ /^(?:,|=>|and|or|xor)\z/ } $p, $n);
}

# The names of the subs a glob assignment under NODES may replace, without the
# package: `*f = ...', `*{"P::f"} = ...', and `local' of them.  { NAME => 1 }; a
# computed name gives its literal end, `*{$p . '::f'}' that NAME too and
# `*{"${n}_hex"}' the key '*_hex'; the key '' = any name.
sub glob_assigned_names {
  my ($nodes) = @_;
  my %name;
  for my $t (map { $_->isa('PPI::Token') ? $_ : $_->tokens } @$nodes) {
    my ($sym, $cast) = (ref($t) eq 'PPI::Token::Symbol' && $t->content =~ /^\*/,
                        $t->isa('PPI::Token::Cast') && $t->content eq '*');
    next if !$sym && !$cast;
    my $last = $sym ? $t : $t->snext_sibling or next;
    my ($p, $n) = ($t->sprevious_sibling, $last->snext_sibling);
    next if !($n && $n->isa('PPI::Token::Operator') && is_assign_op($n->content))
         && !($p && $p->isa('PPI::Token::Word') && $p->content eq 'local');
    my $full = $sym ? substr($t->content, 1)
             : $last->isa('PPI::Structure::Block') ? Pl::Parser::glob_literal_name($last) : undef;
    my $end = defined $full ? "::$full" : $sym || !$last->isa('PPI::Structure::Block') ? '' : _literal_end($last);
    $name{ $end =~ /::(\w+)\z/ ? $1 : $end =~ /(\w+)\z/ ? "*$1" : '' } = 1;
  }
  return \%name;
}

# May a glob assignment of that set (glob_assigned_names) replace the sub NAME?
sub glob_replaces {
  my ($set, $name) = @_;
  $name =~ s/^.*(?:::|')//s;
  return $set->{''} || $set->{$name}
      || (grep { /^\*(.+)/s && $name =~ /\Q$1\E\z/ } keys %$set) ? 1 : 0;
}

# The literal text the string computed in BLOCK is known to END with; '' = none.
# Read off the last operand of a plain concatenation: any other operator, or a
# word that would take the whole of it (`lc $x . "f"'), answers ''.
sub _literal_end {
  my ($block) = @_;
  my @st = $block->schildren;
  return '' if @st != 1 || !$st[0]->isa('PPI::Statement');
  my @c = grep { !($_->isa('PPI::Token::Structure') && $_->content eq ';') } $st[0]->schildren;
  my $last = pop @c or return '';
  for my $i (0 .. $#c) {
    my ($t, $n) = ($c[$i], $c[$i + 1] // $last);
    return '' if $t->isa('PPI::Token::Operator') && $t->content !~ /^(?:\.|->)\z/;
    return '' if $t->isa('PPI::Token::Word') && !$n->isa('PPI::Structure::List') && !$n->isa('PPI::Token::Operator');
  }
  return '' if @c && !($c[-1]->isa('PPI::Token::Operator') && $c[-1]->content eq '.');
  if (is_literal_text($last)) { my @v = literal_value($last); return @v == 1 ? $v[0] : '' }
  return '' if !$last->isa('PPI::Token::Quote');
  my ($piece, @more) = interp_texts($last);
  return '' if !$piece || @more || $piece->[1] ne 'dq';
  my $text = $piece->[0];
  return '' if $text =~ /\\[LUQFElu]/;                       # a case escape reaches the end
  my $evs = eval { Pl::InterpScan::scan($text, postderef_qq => 1) };
  return '' if ref($evs) ne 'ARRAY' || !@$evs;
  my $end = substr($text, $evs->[-1]{span}[1]);
  return '' if $end =~ /^'/;                                 # "$p'x" is perl's $p::x
  return Pl::ExprToCL::_apply_case_escapes($end, 0) // '';
}

# The scalars ELEMS (a closure's body, a statement no tree walk read, a loop's
# block) need a PLACE for: { '$x' => the way it is written }.  The key '' = a
# text nobody could read: any name may be.  An argument of a call, an invocant and a
# vivifying dereference are not in it: the raw slot has its own answers there
# (the copy-back of #2636, the deref bases of #2341).  The copy-back sees only
# an operand that IS the argument, so one handed on by an operator (`f($x ||
# 0)', `f(+$x)') is in it.
sub placed_names {
  my ($elems) = @_;
  my %way;
  each_occurrence($elems, sub {
    my ($canon, $sym, $last) = @_;
    if (!defined $canon) { $way{''} = 'unreadable'; return 0 }
    return 0 if $way{$canon} || $canon !~ m{^\$} || $canon ne $sym->content;
    my $way = written_by($sym, $last);
    $way = 'cell' if $way eq 'call' && !_whole_argument($sym, $last);
    $way{$canon} = $way if $way && $way !~ /^(?:call|invocant|vivify)\z/;
    return 0;
  });
  return \%way;
}

# What the interpolating texts of token T hold: ([the names], [the pieces of
# code, each as its own document]); () when one cannot be read.
sub interp_reads {
  my ($t) = @_;
  my (@name, @doc);
  for my $piece (interp_texts($t)) {
    my ($text, $mode) = @$piece;
    my $reads = $mode eq 'code' ? [[undef, undef, [0, length $text]]]
              : text_reads($t, $text, $mode eq 'regex') or return ();
    for my $one (@$reads) {
      my ($canon, undef, @code) = @$one;
      push @name, $canon if defined $canon;
      for my $sp (@code) {
        push @doc, eval { Pl::Parser::fragment_doc(substr($text, $sp->[0], $sp->[1] - $sp->[0])) } || return ();
      }
    }
  }
  return (\@name, \@doc);
}

# Does the code around a scalar DEREFERENCE it so that perl vivifies it when it
# is undefined?  The scalar runs from FIRST to LAST (`$x` alone, or `$_` with
# its `[N]`).  A vivifying dereference STORES a reference in the scalar, so for
# an alias of a caller's variable it is a write (#7090).  perl vivifies the
# container of every subscript, on a read too (`my $n = $_[0]{k}`, ir-spec
# §3.2c); a whole `@{ … }` / `%{ … }` / `${ … }` unless its value is only read
# (strict refs dies there).
sub _deref_vivifies {
  my ($first, $last) = @_;
  my $next = $last->snext_sibling;
  return 1 if $next && $next->isa('PPI::Structure::Subscript');
  if ($next && $next->isa('PPI::Token::Operator') && $next->content eq '->') {
    my $t = $next->snext_sibling;                # ->[ ->{ ->@* ->%* ->$#*
    return 1 if $t && ($t->isa('PPI::Structure::Subscript')
                       || $t->content =~ /\A[\@%\$]/ && !$t->isa('PPI::Token::Symbol'));
  }
  # The Cast over it: `@$x`, or `@{ $x }` with nothing else in the block.
  my ($cast, $end) = ($first->sprevious_sibling, $last);
  if (!$cast && (!$next || $next->isa('PPI::Token::Structure'))) {
    my $st = $first->parent;
    $end  = $st && $st->isa('PPI::Statement') ? $st->parent : undef;
    $cast = $end && $end->isa('PPI::Structure::Block') ? $end->sprevious_sibling : undef;
  }
  return 0 if !$cast || !$cast->isa('PPI::Token::Cast');
  return 0 if $cast->content !~ /\A(?:\$#?|[\@%])\z/;
  return 1 if $cast->content eq '$#';
  my $after = $end->snext_sibling;
  return 1 if $after && ($after->isa('PPI::Structure::Subscript') || $after->content eq '->');
  my $before = $cast->sprevious_sibling;
  return 1 if $before && $before->isa('PPI::Token::Cast');
  my ($w) = _list_operator_before($cast);
  if (!defined $w) {
    my $li = $cast->parent;
    $li = $li->parent if $li && $li->isa('PPI::Statement');
    if ($li && $li->isa('PPI::Structure::List')) {
      return 1 if $li->parent && $li->parent->isa('PPI::Statement::Compound');   # a foreach list
      $w = $li->sprevious_sibling;
    }
  }
  return 1 if ref $w && ($DEREF_VIVIFY_FN{ $w->content } || $w->content =~ /^for(?:each)?\z/);
  my $way = written_by($cast, $end);             # the container as a place
  return $way && $way !~ /^(?:match|invocant)\z/ ? 1 : 0;
}

# The operands of a paren-less list operator, from its first token: up to the
# statement's end, a statement modifier, a loose logical operator, or the `:' of
# a ternary the operator stands in.
sub operand_run {
  my ($t) = @_;
  my ($depth, @run) = (0);
  for (; $t; $t = $t->snext_sibling) {
    my $c = $t->content;
    last if $t->isa('PPI::Token::Structure') && $c eq ';';
    last if $t->isa('PPI::Token::Word') && $c =~ /^(?:if|unless|while|until|for|foreach)$/;
    if ($t->isa('PPI::Token::Operator')) {
      last if $c =~ /^(?:and|or|xor)$/;
      $depth++ if $c eq '?';
      last if $c eq ':' && !$depth--;
    }
    push @run, $t;
  }
  return @run;
}

# A run as a call reads it: a paren list in front IS the operands (what follows
# it is no part of the call).
sub call_operands {
  my (@run) = @_;
  return @run if !@run || !$run[0]->isa('PPI::Structure::List');
  return Pl::Parser::_foreach_list_unwrap([$run[0]]);
}

# Operands cut at their commas: one [elements] each.
sub operand_slots {
  my (@run) = @_;
  my @slot = ([]);
  for my $e (@run) {
    if ($e->isa('PPI::Token::Operator') && $e->content =~ /^(?:,|=>)$/) { push @slot, [] }
    else                                                                { push @{ $slot[-1] }, $e }
  }
  return grep { @$_ } @slot;
}

# Section I of a quote-like token (the pattern of m// qr// s///, a replacement,
# a tr/// list, the body of qq{} qx{}) as perl reads it -- the delimiters are
# PPI's section record, the rule is Pl::InterpScan::undelimit.  undef when the
# token has no such section.
sub literal_section { return (_section_read(@_))[0] }

# The same, and the PLACE of the text in the token's content (see interp_texts).
sub _section_read {
  my ($t, $i) = @_;
  my $sec = ($t->{sections} || [])->[$i] or return undef;
  my ($c, $from, $size) = ($t->content, $sec->{position}, $sec->{size});
  my $pattern = $i == 0 && ($t->isa('PPI::Token::Regexp') || $t->isa('PPI::Token::QuoteLike::Regexp'))
             && !$t->isa('PPI::Token::Regexp::Transliterate');
  return _placed($from, Pl::InterpScan::undelimit_places(
    substr($c, $from, $size), substr($c, $from - 1, 1), substr($c, $from + $size, 1), keep_brackets => $pattern));
}

# (the text read, its PLACE): a place is [BASE, [POS, N]...] -- the text starts
# at BASE of the source, and N source characters are no part of it before its
# character POS (a dropped backslash, a here-doc's indentation, a here-doc body
# in the middle of a token's text).
sub _placed {
  my ($base, $text, $cuts) = @_;
  return ($text, [$base, map { [$_, 1] } @$cuts]);
}

# How many lines below the token T the line stands on which its interpolating
# text begins (I: the section, 1 = a replacement), and how many below it the
# character AT of that TEXT (as read: reading drops no newline).  What a
# fragment lifted out of the text is given as its place (fragment_doc's `at').
sub text_lines_down {
  my ($t, $i, $text, $at) = @_;
  my $down = substr($text, 0, $at) =~ tr/\n//;
  return $down + _heredoc_lines_down($t) if $t->isa('PPI::Token::HereDoc');
  my (undef, $place) = _section_read($t, $i);       # none: a "...", its text starts on its own line
  return $place ? $down + (substr($t->content, 0, $place->[0]) =~ tr/\n//) : $down;
}

# Does the literal T stand in a replacement whose code is ONE statement, with no
# block between?  perl runs the cast blocks in such a literal at the line of
# the statement that holds the s///, as it does those of a plain replacement
# (probed 5.40.3, #9290).
sub in_lone_replacement {
  my ($t) = @_;
  while ($t) {
    for (my $p = $t->parent; $p; $p = $p->parent) { return 0 if $p->isa('PPI::Structure::Block') }
    my $doc = $t->top;
    my $at  = $doc->{pcl_at} or return 0;
    return 0 if 1 < grep { $_->isa('PPI::Statement') } $doc->children;
    return 1 if $at->[2];
    $t = $at->[0];
  }
  return 0;
}

# A here-doc's body starts on the line after its token's, below the bodies of
# the here-docs opened before it on that line (one inside a quote included).
sub _heredoc_lines_down {
  my ($t) = @_;
  my $down = 1;
  for (my $p = $t->previous_token; $p; $p = $p->previous_token) {
    $down += $p->isa('PPI::Token::HereDoc') ? $p->heredoc + 1 : @{ $p->{_heredoc_lines} || [] };
    last if $p->content =~ /\n/;
  }
  return $down;
}

# The source position of character I of a text with that place.
sub _source_at {
  my ($place, $i) = @_;
  my ($at, @cuts) = @$place;
  $at += $i;
  for my $c (@cuts) { last if $c->[0] > $i; $at += $c->[1] }
  return $at;
}

# A use found in a text, its place moved into the source of that text.
sub _moved_use {
  my ($u, $place) = @_;
  my ($at, $len, @what) = @$u;
  my $from = _source_at($place, $at);
  return [$from, _source_at($place, $at + $len - 1) + 1 - $from, @what];
}

# The SOURCE of an interpolating token, which its places count in and a rename
# writes to: its content, a here-doc's joined body lines.  undef when the token
# does not interpolate: a single-quoted literal, qw, tr///, a raw here-doc.
sub interp_source {
  my ($t) = @_;
  if ($t->isa('PPI::Token::HereDoc')) {
    return undef if heredoc_is_raw($t);                       # #301: THE shared predicate
    return join '', $t->heredoc;
  }
  return $t->content
    if $t->isa('PPI::Token::Quote::Double')
    || $t->isa('PPI::Token::Quote::Interpolate')
    || $t->isa('PPI::Token::QuoteLike::Backtick')
    || $t->isa('PPI::Token::QuoteLike::Command')
    || $t->isa('PPI::Token::QuoteLike::Regexp')      # qr/$x/
    || $t->isa('PPI::Token::QuoteLike::Readline')    # <$fh>
    || $t->isa('PPI::Token::Regexp::Match')
    || $t->isa('PPI::Token::Regexp::Substitute');
  return undef;
}

# The interpolating texts of a token: [text, 'dq'|'regex'|'code', PLACE], the
# place (_placed) in the token's source (interp_source).  Raw heredocs,
# single-quote delimiters (m'' s''' qr'' qx'') and tr/// do not interpolate.
# An s///e replacement is CODE.
sub interp_texts {
  my ($t) = @_;
  my $src = interp_source($t);
  return () if !defined $src;
  my $piece = sub { my ($mode, $text, $place) = @_; return [$text, $mode, $place] };
  return $piece->('dq', $src, [0]) if $t->isa('PPI::Token::HereDoc');
  return $piece->('dq', _section_read($t, 0)) if $t->isa('PPI::Token::Quote::Interpolate');
  return $piece->('dq', _placed(1, Pl::InterpScan::undelimit_places($t->string, '"', '"')))
    if $t->isa('PPI::Token::Quote::Double');
  if ($t->isa('PPI::Token::QuoteLike::Readline')) {
    (my $s = $src) =~ s/^<|>\z//g;
    return $piece->('dq', $s, [1]);
  }
  if ($t->isa('PPI::Token::QuoteLike::Backtick')) {
    (my $s = $src) =~ s/^`|`\z//g;
    return $piece->('dq', _placed(1, Pl::InterpScan::undelimit_places($s, '`', '`')));
  }
  my $secs = $t->{sections} || [];
  return () unless @$secs;
  return () if ($secs->[0]{type} // '') eq "''";
  my @out = $piece->($t->isa('PPI::Token::QuoteLike::Command') ? 'dq' : 'regex', _section_read($t, 0));
  if ($t->isa('PPI::Token::Regexp::Substitute') && $secs->[1]) {
    my %mod = %{ $t->get_modifiers || {} };
    push @out, $piece->($mod{e} ? 'code' : 'dq', _section_read($t, 1))
      unless ($secs->[1]{type} // '') eq "''" && !$mod{e};
  }
  return @out;
}

# What one interpolating TEXT of token T reads, one entry per interpolation:
# [CANON or undef, the [start, end) of the variable's NAME, the [start, end) of
# each piece of source perl compiles there] (a bareword hash key,
# `"$h{name}"', is a string and no code).  undef when the scanner refuses it.
sub text_reads {
  my ($t, $text, $in_regex) = @_;
  return [] unless $text =~ /[\$\@]/;
  # A pattern's EXTENDED flag (the token's trailing /x) decides its `#`
  # comments, which hold no references (task #3856).
  my $x = ($in_regex && $t->can('get_modifiers') && ($t->get_modifiers || {})->{x}) ? 1 : 0;
  my $evs = eval { Pl::InterpScan::scan($text, in_regex => $in_regex ? 1 : 0, x => $x,
                                        postderef_qq => 1) } or return undef;
  my @out;
  for my $ev (@$evs) {
    my $canon = $ev->{canon};
    if (!defined $canon && $ev->{form} eq 'magic' && defined $ev->{name}) {
      $canon = ($ev->{sigil} eq '$#' ? '@' : $ev->{sigil}) . $ev->{name};
    }
    # `"$x::."': the colons are part of the name (perl reads the package variable
    # `$x::'), so it is no use of $x -- the code spelling's canon (#5640).
    $canon .= '::' if defined $canon && $ev->{form} =~ /^(?:plain|deref)\z/
                   && $ev->{name_span} && substr($text, $ev->{name_span}[1], 2) eq '::';
    my %key = map { ($_->{guts_span}[0] => 1) }
              grep { $_->{open} eq '{' && $_->{guts_span} } @{ $ev->{chain} || [] };
    push @out, [$canon, $ev->{name_span},
                grep { !($key{ $_->[0] }
                         && substr($text, $_->[0], $_->[1] - $_->[0]) =~ /^\s*-?[^\W\d]\w*\s*\z/) }
                     map { _whole_element($text, $_) } Pl::InterpScan::code_spans($ev)];
  }
  return \@out;
}

# The code span SP of TEXT, with the sigil and the braces around it when it is a
# name with a subscript: `h{k}' alone is a call, in `"${h{k}}"' it is an element
# of %h, and the reading of that is brace_name_of's (#9270).
sub _whole_element {
  my ($text, $sp) = @_;
  my ($s, $e) = @$sp;
  return $s >= 2 && substr($text, $s - 2, 2) =~ /\A[\$\@]\{/ && substr($text, $s, $e - $s) =~ /\A\s*[^\W\d]\w*\s*[\[\{]/
       ? [$s - 2, $e + 1] : $sp;
}

# THE VARIABLES A LITERAL USES, EACH WITH ITS PLACE (#8536, docs/interp-readers-design-s557.md):
# ([uses], UNREAD).  A use is [AT, LENGTH, CANON, VIA]: where the variable's
# NAME -- no sigil, no braces -- stands in the token's source (interp_source),
# the container it reads (`$x[0]' => @x), and `interp' or, in code, `interp-code'.
# In text, in a pattern and in code, at any depth.  The ONE reading: the binder
# takes its refs from it (Binder::_token) and a rename writes at its places
# (Parser2::_fix_interp_token), so a use the one has is a place the other writes.
# UNREAD = a piece of the source nobody could read (undef: none): a caller that
# needs every use must not take the list for whole.
sub interp_uses {
  my ($t) = @_;
  my $src = interp_source($t);
  return ([], undef) if !defined $src || $src !~ /[\$\@%]/;
  my $memo = $t->{pcl_interp_uses};
  return @$memo[1, 2] if $memo && $memo->[0] eq $src;
  my (@uses, $unread);
  for my $piece (interp_texts($t)) {
    my ($text, $mode, $place) = @$piece;
    my ($in, $bad) = $mode eq 'code' ? code_uses($text) : _text_uses($t, $text, $mode eq 'regex');
    push @uses, map { _moved_use($_, $place) } @$in;
    $unread //= $bad;
  }
  $t->{pcl_interp_uses} = [$src, \@uses, $unread];
  return (\@uses, $unread);
}

# The uses of one interpolating text of token T, places in that text.
sub _text_uses {
  my ($t, $text, $in_regex) = @_;
  my $reads = text_reads($t, $text, $in_regex) or return ([], $text);
  my (@uses, $unread);
  for my $one (@$reads) {
    my ($canon, $name, @code) = @$one;
    push @uses, [$name->[0], $name->[1] - $name->[0], $canon, 'interp'] if defined $canon;
    for my $sp (@code) {
      my $code = substr($text, $sp->[0], $sp->[1] - $sp->[0]);
      if ($code =~ /^\s*\$(\w+)\s*\z/) {                     # a subscript `[$i]': no parse
        push @uses, [$sp->[0] + $-[1], length $1, "\$$1", 'interp'];
        next;
      }
      my ($in, $bad) = code_uses($code);
      push @uses, map { _moved_use($_, [$sp->[0]]) } @$in;
      $unread //= $bad;
    }
  }
  return (\@uses, $unread);
}

# The uses of a piece of CODE (`@{[ ... ]}', `${\ ...}', a subscript, an s///e
# replacement, a signature's default), places in that piece: read as a fragment
# (Pl::Parser::fragment_doc), token by token; a literal in it has a reading of
# its own (a `'...'' gives nothing, a pattern is a pattern).
sub code_uses {
  my ($code) = @_;
  return ([], undef) if $code !~ /[\$\@%]/;
  my $frag = eval { Pl::Parser::fragment_doc($code) } or return ([], $code);
  my %brace = map { (Scalar::Util::refaddr($_->[0]) => $_->[1]) }
              @{ defined &Pl::Parser2::_brace_name_refs ? Pl::Parser2::_brace_name_refs($frag) : [] };
  my ($at, $unread, @uses, @bodies) = (0);
  for my $ft ($frag->tokens) {
    my $c     = $ft->{pcl_spelled} // $ft->content;
    my $place = [$at];
    my $nl    = @bodies ? index($c, "\n") + 1 : 0;
    # The here-doc bodies owed stand behind the first newline.
    if ($nl) {
      my $body = 0;
      for my $h (splice @bodies) {
        my ($len, $in, $bad) = _heredoc_uses($h, $code, $at + $nl + $body);
        push @uses, @$in;
        $unread //= $bad;
        $body += $len;
      }
      push @$place, [$nl, $body];
    }
    my $len = length $c;
    my $end = $len ? _source_at($place, $len) : $at;
    $unread //= $code if !_stands_at($code, $at, substr($c, 0, $nl))
                      || !_stands_at($code, $end - ($len - $nl), substr($c, $nl));
    push @uses, map { _moved_use($_, $place) } _code_token_uses($ft, $c, \%brace);
    if ($ft->isa('PPI::Token::HereDoc')) { push @bodies, $ft }
    else {
      my ($in, $bad) = interp_uses($ft);
      push @uses, map { _moved_use($_, $place) } @$in;
      $unread //= $bad;
    }
    $at = $end;
  }
  $unread //= $code if $at != length $code || grep { $_->heredoc } @bodies;
  return (\@uses, $unread);
}

sub _stands_at {
  my ($code, $at, $what) = @_;
  return $at <= length $code && substr($code, $at, length $what) eq $what ? 1 : 0;
}

# The variable a token of CODE is, its place in the token's text C as written.
sub _code_token_uses {
  my ($ft, $c, $brace) = @_;
  if ($ft->isa('PPI::Token::Word')) {
    my $canon = $brace->{ Scalar::Util::refaddr($ft) };
    return defined $canon ? [0, length $c, $canon, 'interp-code'] : ();
  }
  if ($ft->isa('PPI::Token::Symbol')) {
    my $canon = Pl::Binder::_sym_canon($ft);
    return () if !defined $canon;
    my $n = $c =~ /^(?:\$#(?=[+-]\z)|[\$\@%]\{\s*(?=[^\w\s]\s*\}\z)|[\$\@%]\s*)/ ? $+[0] : 1;   # (the sigil, `$ x', `@{+}')
    return [$n, $c =~ /\}\z/ && $n > 1 ? 1 : length($c) - $n, $canon, 'interp-code'];
  }
  return [2, length($1), "\@$1", 'interp-code'] if $ft->isa('PPI::Token::ArrayIndex') && $c =~ /^\$#(.+)\z/s;
  return ();
}

# A here-doc inside CODE whose body stands at position AT of it: (the length of
# the body with its terminator line, its uses in CODE, UNREAD).  PPI has taken
# the indentation of a `<<~' off the lines; the code still has it.
sub _heredoc_uses {
  my ($h, $code, $at) = @_;
  my $indent = $h->{_indentation} // '';
  my ($pos, $src, $unread, @place) = (0, $at, undef, $at);
  for my $line ($h->heredoc, $h->{_terminator_line} // ()) {
    if (length $indent && _stands_at($code, $src, $indent . $line)) {
      push @place, [$pos, length $indent];
      $src += length $indent;
    }
    $unread //= $line if !_stands_at($code, $src, $line);
    $pos += length $line;
    $src += length $line;
  }
  my ($in, $bad) = interp_uses($h);
  return ($src - $at, [map { _moved_use($_, \@place) } @$in], $unread // $bad);
}

# ==========================================================================
# THE CONSTANT TEXT OF A LITERAL TOKEN  (#7810 member 2)
# ==========================================================================
#
# Is token T a text the compiler can read: a qw, a `<a b>' word list, a quote
# or here-document that names no variable?  The one test of "does it
# interpolate" is the scanner's reading, so an escaped sigil (`"\$x"') and a
# lone one (`"5 $"') are text in every quote.
sub is_literal_text {
  my ($t) = @_;
  return 1 if $t->isa('PPI::Token::QuoteLike::Words');
  return Pl::Parser::word_list_glob_words($t) ? 1 : 0 if $t->isa('PPI::Token::QuoteLike::Readline');
  if ($t->isa('PPI::Token::HereDoc')) { return 0 if heredoc_is_command($t) }
  elsif (!$t->isa('PPI::Token::Quote')) { return 0 }
  for my $piece (interp_texts($t)) {
    my $names = text_reads($t, $piece->[0], 0);
    return 0 if !$names || @$names;
  }
  return 1;
}

# The VALUE of such a token, escapes decoded: the words of a word list, one
# string for a quote or here-document; () for any other token, a computed
# string included.
sub literal_value {
  my ($t) = @_;
  return () if !is_literal_text($t);
  return $t->literal if $t->isa('PPI::Token::QuoteLike::Words');
  return Pl::Parser::word_list_glob_words($t) if $t->isa('PPI::Token::QuoteLike::Readline');
  if ($t->isa('PPI::Token::HereDoc')) {
    my $body = join '', $t->heredoc;
    return heredoc_is_raw($t) ? $body : Pl::ExprToCL::_apply_case_escapes($body, 0);
  }
  my $text = Pl::ExprToCL::quote_text($t->content);
  return defined $text ? $text : ();
}

1;
