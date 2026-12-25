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
    # ->string, not a hand-strip: `qq {…}` (whitespace before the delimiter)
    # made the old `s/^qq.//` take the SPACE as the delimiter and leave the
    # braces in the content — see the note in StringInterpolation.pm.
    my $content = $stmt->can('string') ? $stmt->string : do {
      my $c = $stmt->content();
      $c =~ s/^qq.//;
      $c =~ s/.$//;
      $c;
    };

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
      next unless $t->isa('PPI::Token::Word');
      # a marked exit site sitting in a nested sub inside this run
      return 1 if defined $t->{_pcl_dyn_loop_exit};
      return 1 if $have_names && $set->{ $t->content };
      return 1 if is_string_eval_word($t);
    }
  }
  return 0;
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


# The interpolating texts of a token: [text, 'dq'|'regex'|'code'].  Raw
# heredocs, single-quote delimiters (m'' s''' qr'' qx'') and tr/// do not
# interpolate.  An s///e replacement is CODE.
sub interp_texts {
  my ($t) = @_;
  if ($t->isa('PPI::Token::HereDoc')) {
    return () if heredoc_is_raw($t);
    return ([join('', $t->heredoc), 'dq']);
  }
  if ($t->isa('PPI::Token::Quote::Double') || $t->isa('PPI::Token::Quote::Interpolate')) {
    return ([$t->string, 'dq']);
  }
  if ($t->isa('PPI::Token::QuoteLike::Readline')) {
    (my $s = $t->content) =~ s/^<|>\z//g;
    return ([$s, 'dq']);
  }
  if ($t->isa('PPI::Token::QuoteLike::Backtick')) {
    (my $s = $t->content) =~ s/^`|`\z//g;
    return ([$s, 'dq']);
  }
  if ($t->isa('PPI::Token::QuoteLike::Command')
      || $t->isa('PPI::Token::QuoteLike::Regexp') || $t->isa('PPI::Token::Regexp::Match')
      || $t->isa('PPI::Token::Regexp::Substitute')) {
    my $secs = $t->{sections} || [];
    return () unless @$secs;
    return () if ($secs->[0]{type} // '') eq "''";
    my $regex = !$t->isa('PPI::Token::QuoteLike::Backtick') && !$t->isa('PPI::Token::QuoteLike::Command');
    my $content = $t->content;
    my @out = ([substr($content, $secs->[0]{position}, $secs->[0]{size}), $regex ? 'regex' : 'dq']);
    if ($t->isa('PPI::Token::Regexp::Substitute') && $secs->[1]) {
      my %mod = %{ $t->get_modifiers || {} };
      my $rep = substr($content, $secs->[1]{position}, $secs->[1]{size});
      push @out, [$rep, $mod{e} ? 'code' : 'dq'] unless ($secs->[1]{type} // '') eq "''" && !$mod{e};
    }
    return @out;
  }
  return ();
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
  require Pl::Binder;
  for my $piece (interp_texts($t)) {
    my $names = Pl::Binder::interp_names($t, $piece->[0], 0);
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
