# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::Parser2;

# Parser2 (prototype) — the v2 statement-level pipeline: structured emission
# (Pl::CLForm) instead of an interleaved text stream.  SAME external API as
# Pl::Parser (parse_file / parse_code / parse → CL text with the
# "(in-package :pcl)" marker pl2cl rewrites), so the two pipelines are
# switchable: pl2cl picks this class when PCL_V2=1.
#
# Division of labour while v2 is being written:
#   - statement/scope/sub STRUCTURE is lowered natively to forms here —
#     nested `let`s at declaration sites (scoping by construction), real
#     lambda lists for `my (LIST) = @_` subs, no VOID `*wantarray*` wraps,
#     VarAnnotator-gated unboxed scalars;
#   - every EXPRESSION is parsed ONCE by PExpr and generated ONCE by
#     ExprToCL (the one expression compiler since s411, Phase A of
#     docs/plan-one-compiler-s411.md), reached through the v1 Pl::Parser
#     instance (`fallback_parser`) whose `_parse_expression_form` owns the
#     parse-error handling; the result is a CLForm tree whose raw residue is
#     only the genuinely-declining subtrees.  The two per-scope facts the
#     generator's Kind-A rules read (sub_info, let-bound lexicals) travel
#     with the call.
#
# Prototype boundary: unsupported statement kinds die with "Parser2 TODO:".

use v5.30;
use strict;
use warnings;
use Scalar::Util qw(refaddr weaken);
use Moo;
use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use Pl::Parser;
use Pl::Environment;
use Pl::PExpr;
use Pl::InterpScan ();
use Pl::VarAnnotator;
use Pl::Passes ();
use Pl::Manifest ();   # needs_of_form -- the per-sub obligation classes (#1214)
use Pl::ClassicSort ();   # registers the Kind-B pass `classic-sort' (task #996)
use Pl::CLForm qw(raw raw_wrap cl_sym cl_pkg);
use Pl::GlobalPartition qw(global_decl_form);
use Pl::Stmt ();      # THE statement classifier (s533a, C1): statement SHAPE is read there

# Statement-shape readers MOVED to Pl::Stmt (s533a); the old names stay for
# their many callers outside the lowering (the pre-passes, VarAnnotator).
BEGIN {
  *_strip_semi               = \&Pl::Stmt::strip_semi;
  *_split_modifier           = \&Pl::Stmt::split_modifier;
  *_modifier_needs_fallback  = \&Pl::Stmt::modifier_needs_fallback;
  *_lead_decl_with_expr_tail = \&Pl::Stmt::lead_decl_with_expr_tail;
  *_is_empty_my_decl         = \&Pl::Stmt::is_empty_my_decl;
  *_is_no_name_my_decl       = \&Pl::Stmt::is_no_name_my_decl;
}
sub _is_local_stmt      { Pl::Stmt::is_local_stmt($_[1]) }
sub _single_scalar_decl { Pl::Stmt::single_scalar_decl($_[1]) }
sub _multi_decl         { Pl::Stmt::multi_decl(@_[1 .. $#_]) }
sub _proto_or_sig_str   { Pl::Stmt::proto_or_sig_str($_[1]) }

# The REFUSAL fact Pl::Stmt::classify takes (kind `refused`): a statement PPI
# builds only under a feature PCL does not lower (Pl::Parser::
# feature_statement_refusal: `defer`, the class syntax, `format NAME =`), else
# a statement holding a `local` term no lowering reaches (#3370).  The why
# text, or undef.
sub _stmt_refusal {
  my ($self, $stmt) = @_;
  if (my $r = $self->fallback_parser->feature_statement_refusal($stmt)) { return $r }
  # A declared reference after `state` / `local` (`state \$x = REF`, `local
  # \$x = REF`; task #332): perl's `\state $x` / `\local $x`, which the state
  # and local machineries own in that spelling only -- refused here rather
  # than lowered as a plain state / local of the WRONG thing (`local \$x`
  # stored the reference in $x).  docs/not-supported.md ns-declared-refs.
  my @k = Pl::Stmt::strip_semi($stmt->schildren);
  return "a declared reference after `" . $k[0]->content . "` is not supported "
       . "(write `\\" . $k[0]->content . " ...`; #332)"
    if @k >= 2 && $k[0]->isa('PPI::Token::Word')
    && $k[0]->content =~ /\A(?:state|local)\z/
    && Pl::PExpr::TokenUtils::declared_ref_cast($k[1]);
  my $t = $self->{_local_term_refusal}{ refaddr $stmt };
  return $t ? $t->[1] : undef;
}

# The `use re` hints a string eval inherits from its site, bound by parse()
# for one unit's compile (#4101; _eval_re_seed / re_pragma_at below).
our $RE_SEED;

has filename => (is => 'ro', predicate => 1);
# The name the PROGRAM calls this source (`pl2cl --as NAME`, tasks #2460/#2461):
# what __FILE__, a die/warn location and the drop announcement say.  `pcl -e`
# transpiles a temp file AS "-e", and a file run with -M prefixes a temp copy
# AS the script the user named.  Absent = the file name itself.
has source_name => (is => 'ro', predicate => 1);
has code     => (is => 'ro', predicate => 1);

# E3 eval-mode (docs/v2-opus48-execution-plan.md §E3): set when transpiling a
# string for runtime `eval "..."` (pl2cl --eval-pkg / --server).  Free
# variables become p-eval-thunk lambda params instead of forward-decl defvars
# (docs/eval-lexical-capture.md); eval_pkg seeds the package so __PACKAGE__
# resolves to the call site's package.  Multi-segment eval strings (top-level
# `package` statements) die → the per-eval v1 retry (kept until E4).
has eval_mode => (is => 'ro', default => sub { 0 });
has eval_pkg  => (is => 'ro', default => sub { undef });
# #2633: this FILE is not the program — a module-mode unit (`pl2cl --module`,
# a `use`/`require`d file; `--extension`, the checked-in artifacts).  ONE fact,
# read by _program_unit; the emission is otherwise a program file's.
has module_unit => (is => 'ro', default => sub { 0 });
# #296-B1: the names of the caller's in-scope lexicals (the capture alist's
# keys, sent by p-transpile-string).  Read by exactly one pass —
# _rename_free_eval_captures — which needs to know whether a free `$a` in this
# eval string is the caller's `my $a` (compile it as that captured lexical) or
# the package's dynamic `$a` (leave today's special path alone).  perl draws
# the line in the same place, so the list is a FACT about the eval site, not a
# heuristic.  Empty/absent = "no captures known", i.e. today's behaviour.
has eval_captures => (is => 'ro', default => sub { [] });

# #364: the perl FEATURES in effect at the eval SITE.  perl's feature pragmas
# are lexical and a string eval inherits them, but PCL compiles the eval text
# in a separate process on the bare string — so `use feature 'try'; eval q{try
# {…} catch ($e) {…}}` parsed with no features at all and the construct became
# one swallowing statement.  The site knows the answer (PPI's
# ->presumed_features, fed by the #360 table), so it rides the server request
# next to eval_captures and seeds PPI's lexer here.  Like eval_captures, this
# is compiler INPUT and therefore part of the eval CACHE key (s387).
has eval_features => (is => 'ro', default => sub { [] });

# #2870: the `NAME=PROTO` pairs of the prototyped subs visible at the eval
# SITE (the runtime's %p-eval-visible-protos): perl parses an eval's text
# against the live stash, so a `sub un ($)` of the enclosing program makes
# `un 1, 2` un(1), 2 inside it.  Compiler input, keyed into the eval cache.
has eval_protos => (is => 'ro', default => sub { [] });

# #6154 face 1b (s550c): the SECOND attempt at a unit whose first attempt the
# run-form gate refused -- top-level bare blocks are then SPLIT (see
# _split_block_p).  Set only by _parse_split_retry, never by a caller.
has split_oversized_blocks => (is => 'ro', default => 0);

# Pre-pass result, keyed by package: { pkg => { perl sub name →
# { cl_name, insensitive } } } (read by ExprToCL's `insensitive-call` rule).
# Bareword sub resolution is package-scoped in Perl, so ExprToCL/VarAnnotator
# only ever see the CURRENT package's slice (_cur_sub_info).
has sub_info => (is => 'rw', default => sub { {} });

# Package of the segment currently being lowered (see parse()'s segment split).
has cur_pkg => (is => 'rw', default => 'main');

sub _cur_sub_info {
  my $self = shift;
  return $self->sub_info->{ $self->cur_pkg } //= {};
}

has environment => (is => 'lazy');
sub _build_environment {
  my $self = shift;
  return Pl::Environment->new(
    source_file => $self->has_source_name ? $self->source_name
                 : $self->has_filename    ? $self->filename : '-');
}

# The original parser, used purely as the expression-codegen engine.
has fallback_parser => (is => 'lazy');
sub _build_fallback_parser {
  my $self = shift;
  my $p = Pl::Parser->new(
    ($self->has_filename ? (filename => $self->filename) : ()),
    ($self->has_code     ? (code     => $self->code)     : ()),
    environment => $self->environment,
    # E3: mirror v1's eval-mode error contract in the expression seam — e.g.
    # assignment to a non-lvalue sub must DIE (failing the whole eval, the
    # CMM lvalue-probe idiom) instead of degrading to a PARSE ERROR comment.
    ($self->eval_mode         ? (eval_mode => 1)               : ()),
    (defined $self->eval_pkg  ? (eval_pkg  => $self->eval_pkg) : ()),
  );
  # The lexical registry lives HERE, on the owner (#153 chunk 0); the seam
  # parser reads it through lex_home.
  $self->{_let_bound_vars} //= {};
  # original-name → state-cell pairs for eval-site capture alists (s418,
  # #401): populated when a state DECL statement lowers, scoped by
  # _lower_sub's save/restore, read by _eval_lexical_alist.
  $self->{_eval_state_captures} //= {};
  # The seam's emission state and its (weak) owner back-reference are set by
  # the parser itself (Pl::Parser::become_seam): v1 text is produced on it only
  # inside capture_v1, whose drain hands the lines back by bucket name —
  # Parser2 never touches the sections.
  return $p->become_seam($self);
}

# EVAL MODE: the features the SITE told us about, in PPI's own shape, ready to
# seed the lexer (PPI::Lexer consults the document's feature_mods before the
# first token).  Empty in file mode — a file's own pragmas are in its text.
sub _eval_feature_seed {
  my ($self) = @_;
  my @feats = grep { $_ ne 'strict_refs' && $_ ne 'unicode_strings'
                      && $_ ne 'use_integer' && $_ ne 'postderef_qq'
                      && $_ ne 'current_sub' && $_ ne 'utf8'
                      && $_ ne 'unicode_eval' && $_ ne 'use_bytes'
                      && !/\Are-/ && !/\Aour:/ }
                 @{ $self->eval_features // [] }
    or return ();
  return (feature_mods => { map +($_ => 'perl'), @feats });
}

# The features in effect AT each string-eval site in this document, recorded
# against every enclosing statement so the lowering can look one up by the
# statement it is handed (refaddr, O(1)).  One find + one walk per eval; eval
# sites are rare, and nothing here runs per token (the #184 lesson).
#
# perl's answer is exact and lexical — a `no feature 'try'` in an inner block
# turns it off for an eval there and back on after — and PPI's
# ->presumed_features gives exactly that, now that the #360 table teaches it
# every spelling.  Only ENABLED features are recorded: they are what changes
# how the eval TEXT lexes, and carrying the disabled ones would put noise in
# the request and the cache key.
#
# The same walk records the STRING-eval WORDS (#2630, s543h): every one in
# document order, and per enclosing statement, so the lowering can hand the
# eval site's alist builder the words of the statement it is lowering and the
# promoter can publish a file cell for exactly the words whose pad sees it
# (_publish_eval_cell).  Returns (features by stmt, words by stmt, words).
#
# $inherited: an eval unit's OWN site features (undef for a file) -- the
# lexical state its text starts in, so a NESTED eval site inherits every
# region pseudo-feature through it (#5860; a nested eval lost strict refs and
# `use integer` before: `use integer; eval q{ eval "7/2" }` was 3.5).
sub _scan_eval_site_features {
  my ($doc, $bd, $inherited, $import_u8) = @_;
  my (%by_stmt, %words_by_stmt, @words);
  my %from_site = map +($_ => 1), @{ $inherited // [] };
  my $whole_doc = sub {    # an explicit region over the whole text
    my ($regions, $name) = @_;
    unshift @$regions, [[0, 0], [1e9, 1e9], 1, 1] if $from_site{$name};
    return $regions;
  };
  # #2103: `strict 'refs'` is inherited by the eval'd code exactly as a
  # feature is, so it rides the same list as the pseudo-feature `strict_refs`
  # (never handed to PPI — _eval_feature_seed filters it).
  my $sr = $whole_doc->(Pl::Parser::strict_refs_regions_of($doc), 'strict_refs');
  # #2092: `unicode_strings` rides the same list, for the same reason (the
  # eval'd code's case mapping inherits the site's regime); never PPI's either.
  my $us = $whole_doc->(Pl::Parser::unicode_strings_regions_of($doc), 'unicode_strings');
  # #2691: `current_sub` too -- the eval text's unowned __SUB__ is undef
  # under the feature and an ordinary bareword without it.
  my $cs = $whole_doc->(Pl::Parser::feature_regions_of($doc, 'current_sub'), 'current_sub');
  # #3781: `use integer` -- perl compiles the eval text with the site's hints,
  # so the integer ops reach it; pseudo-feature `use_integer`, never PPI's.
  my $ui = $whole_doc->(Pl::Parser::integer_regions_of($doc), 'use_integer');
  # #5642: `use bytes` the same way -- `length` / `substr` in the eval text
  # count octets; pseudo-feature `use_bytes`, never PPI's.
  my $ub = $whole_doc->(Pl::Parser::pragma_regions_of($doc, 'bytes'), 'use_bytes');
  # #5860: the LEXICAL `use utf8` / `no utf8` regions (a `no utf8` block of a
  # use-utf8 file is not under it), and the feature `unicode_eval` (on in
  # every `use v5.16`+ bundle: perl then reads the text as characters and
  # ignores the utf8 hint -- LEX_IGNORE_UTF8_HINTS).  Both start from the
  # unit's own site state, so a nested eval inherits them.
  # #6638: a `use MODULE` whose import turns utf8 on opens a region too (asked
  # lazily, at the first eval word: $IMPORT_U8 resolves the modules).
  my $u8_regions;
  my $u8 = sub {
    $u8_regions //= do {
      my $r = $whole_doc->(Pl::Parser::pragma_regions_of($doc, 'utf8'), 'utf8');
      push @$r, @{ $import_u8->() } if $import_u8;
      $r;
    };
  };
  my $ue = $whole_doc->(Pl::Parser::feature_regions_of($doc, 'unicode_eval'),
                        'unicode_eval');
  for my $w (@{ $doc->find(sub {
                  Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] }) {
    my $nx = $w->snext_sibling;
    if (_is_string_eval_word($w)) {                         # eval { } has no alist
      push @words, $w;
      for (my $p = $w->parent; $p; $p = $p->parent) {
        push @{ $words_by_stmt{ refaddr $p } }, $w if $p->isa('PPI::Statement');
      }
    }
    my $f = eval { $w->presumed_features } // {};
    my @on = sort grep { $f->{$_} } keys %$f;
    push @on, 'strict_refs'
      if Pl::Parser::strict_refs_at($sr, $w->location);
    push @on, 'unicode_strings'
      if Pl::Parser::unicode_strings_at($us, $w->location);
    push @on, 'current_sub'
      if Pl::Parser::feature_at($cs, $w->location);
    push @on, 'use_integer'
      if Pl::Parser::integer_at($ui, $w->location);
    push @on, 'use_bytes'
      if Pl::Parser::pragma_at($ub, $w->location);
    # #5645 (s543y): `use utf8` -- perl compiles the eval text with the site's
    # HINT_UTF8: its octets are UTF-8 and its names Unicode identifiers.
    # Pseudo-feature `utf8` (never PPI's), asked of the lexical regions at the
    # eval word (#5860; it was the unit's file-wide answer).  `unicode_eval`
    # rides beside it (never PPI's): parse() then reads the text unchanged.
    push @on, 'utf8'
      if Pl::Parser::pragma_at($u8->(), $w->location);
    push @on, 'unicode_eval'
      if Pl::Parser::feature_at($ue, $w->location);
    # #5252 (s543k): `postderef_qq` -- the eval text's `"$r->$*"` and
    # `s/A/$r->$*/` interpolate the dereference under the site's feature;
    # pseudo-feature `postderef_qq` (never PPI's), read by the ONE reader.
    push @on, 'postderef_qq'
      if Pl::PExpr::StringInterpolation::postderef_qq_active_for($w);
    # #4101: the `use re` hints too -- perl compiles the eval text with the
    # site's %^H, so `use re '/FLAGS'`'s default modifiers and `use re 'eval'`
    # reach its patterns.  Pseudo-features `re-flags:LETTERS` / `re-eval`
    # (never PPI's: _eval_feature_seed filters them); the eval's own compile
    # starts re_pragma_at from them ($RE_SEED).  Read off the ONE scope walk.
    my $re = re_pragma_at($w);
    push @on, "re-flags:$re->{flags}" if $re->{flags} ne '';
    push @on, 're-eval' if $re->{eval};
    # #2557 (s543h): the `our` ALIASES the eval's pad sees -- an `our` is a
    # lexically scoped name for its DECLARING package's variable, and the
    # eval text is compiled in this scope, so a bare `$o` there is that
    # variable whatever `package` the text (or the file around the site)
    # switches to.  Pseudo-feature `our:CANON=PKG` (never PPI's), for the
    # aliases the operand may spell (a literal text that never names one
    # leaves it out; a dynamic operand takes them all): the binder's answer
    # at the word, so an inner `my` or a closed block hides one.
    push @on, _eval_site_our_aliases($bd, $w, $nx) if $bd && _is_string_eval_word($w);
    next if !@on;
    for (my $p = $w->parent; $p; $p = $p->parent) {
      next if !$p->isa('PPI::Statement');
      # Union when one statement holds two eval sites with different answers:
      # the alternative is to pick one, and enabling is the direction that
      # keeps a program working.  No real code does this.
      my %seen = map +($_ => 1), @{ $by_stmt{ refaddr $p } || [] }, @on;
      $by_stmt{ refaddr $p } = [sort keys %seen];
    }
  }
  return (\%by_stmt, \%words_by_stmt, \@words);
}

# #2557: the `our:CANON=PKG` pseudo-features of one string-eval WORD -- every
# `our` binding the binder resolves the canon to there, the declaring package
# its record holds (a site inside an eval text sees the text's own `our`s and
# the outer site's, which the eval's binder holds as outer `our` records).
# $nx is the operand's first token: a literal text that never spells the name
# (_eval_operand_may_name, the one reading) needs no entry.
sub _eval_site_our_aliases {
  my ($bd, $w, $nx) = @_;
  my @out;
  for my $b ($bd->ours_visible_at($w)) {
    (my $bare = $b->{canon}) =~ s/^[\$\@\%]//;
    next if $nx && !_eval_operand_may_name($nx, $bare);
    push @out, "our:$b->{canon}=" . ($b->{perl_package} // 'main');
  }
  return @out;
}

# #2103: publish whether `strict 'refs'` is in force at STMT, for the deref
# sites ExprToCL cannot place by their own token (a fragment re-parse — an
# interpolated string — has no location in this document).  Set on every
# statement, like _eval_site_features, so a site only ever sees its OWN
# statement's answer.
sub _publish_strict_refs {
  my ($self, $stmt) = @_;
  my $lh  = $self->fallback_parser->lex_home;
  my $loc = (ref $stmt && $stmt->can('location')) ? $stmt->location : undef;
  $lh->{_strict_refs_stmt} =
    Pl::Parser::strict_refs_at($lh->{_strict_refs_regions}, $loc);
  $lh->{_strict_subs_stmt} =
    Pl::Parser::strict_refs_at($lh->{_strict_subs_regions}, $loc);
  # #2092: the case-mapping regime, the same way and for the same reason.
  $lh->{_unicode_strings_stmt} =
    Pl::Parser::unicode_strings_at($lh->{_unicode_strings_regions}, $loc);
  # #3781: `use integer`, the same way (a raw-slot compound and a fragment
  # site ask the statement).
  $lh->{_use_integer_stmt} =
    Pl::Parser::integer_at($lh->{_use_integer_regions}, $loc);
  # #5642: `use bytes`, the same way.
  $lh->{_use_bytes_stmt} =
    Pl::Parser::pragma_at($lh->{_use_bytes_regions}, $loc);
  # #2871: the PARSE CLOCK the prototype lookup compares a record's site with
  # (perl applies a prototype only to calls parsed after its declaration).
  $self->environment->parse_site(Pl::PExpr::TokenUtils::decl_site($stmt))
    if $self->environment;
}

# `text`: the file's program text as the DRIVER's switches and its own #! line
# made it (pl2cl's PCLSwitches::expand_program, s506f).  The file is still
# the source of record -- its name is what __FILE__ and every location say --
# but the bytes compiled are these.  Absent = the file's own bytes.
sub parse_file {
  my ($class, $fn, %opts) = @_;
  return _parse_split_retry($class, filename => $fn,
                     (defined $opts{source_name} ? (source_name => $opts{source_name}) : ()),
                     ($opts{module_unit} ? (module_unit => 1) : ()),
                     (defined $opts{text} ? (code => $opts{text}) : ()),
                    );
}
sub parse_code {
  my ($class, $code, %opts) = @_;
  return _parse_split_retry($class,
    code => $code,
    map { $_ => $opts{$_} } grep { defined $opts{$_} }
      qw(eval_mode eval_pkg eval_captures eval_features eval_protos),
  );
}

# ONE RETRY, CHOSEN BY MEASUREMENT (#6154 face 1b, s550c).  A top-level form
# past $RUN_FORM_MAX is refused (_gate_oversized_run_form); when the unit holds
# a bare block that could be split into top-level forms (_split_block_p), the
# gate throws a Pl::Parser2::SplitRetry instead and the unit is compiled once
# more from its text with split_oversized_blocks set.  So a block is split
# exactly when the unit would otherwise be refused -- every unit that compiles
# today keeps its emission byte for byte -- and the second attempt's gate dies
# with the ordinary refusal if splitting was not enough.
sub _parse_split_retry {
  my ($class, %args) = @_;
  my $out = eval { $class->new(%args)->parse };
  return $out if !$@;
  my $err = $@;
  die $err unless ref $err && ref($err) eq 'Pl::Parser2::SplitRetry';
  return $class->new(%args, split_oversized_blocks => 1)->parse;
}

{
  package Pl::Parser2::SplitRetry;
  # stringifies to the refusal it stands for, should anything print it
  use overload '""' => sub { $_[0]{msg} }, fallback => 1;
}

# Pre-pass: `goto LABEL` (plain-word label form) whose nearest sub-like
# barrier — named sub body, anon `sub {}` block, or a `sort {}` comparator
# block — contains NO such label can never reach it: Perl raises the runtime
# error "Can't find label LABEL" (a sort block additionally forbids the jump
# outright).  Rewrite the two tokens to `die "Can't find label LABEL"` —
# byte-equivalent Perl semantics (the " at FILE line N" suffix is documented
# not-supported) that every lowering path consumes without special cases.
# map/grep/eval blocks are NOT barriers: Perl allows goto to leave those, so
# such gotos are genuine (the standalone-label pass gates the forward ones).
# Only the v2 PPI document is touched; a later gate re-parses the source.
sub _rewrite_unreachable_gotos {
  my ($self, $doc) = @_;
  for my $w (@{ $doc->find(sub { $_[1]->isa('PPI::Token::Word')
                                 && $_[1]->content eq 'goto' }) || [] }) {
    my $nx = $w->snext_sibling or next;
    next unless $nx->isa('PPI::Token::Word')
      && $nx->content =~ /^\w+$/ && $nx->content ne 'sub';
    my $lbl = $nx->content;
    my $barrier;
    for (my $p = $w->parent; $p; $p = $p->parent) {
      if ($p->isa('PPI::Statement::Sub')) { $barrier = $p; last }
      if ($p->isa('PPI::Structure::Block')) {
        my $prev = $p->sprevious_sibling;
        if ($prev && $prev->isa('PPI::Token::Word')
            && $prev->content =~ /^(?:sub|sort)$/) { $barrier = $p; last }
      }
    }
    next unless $barrier;
    next if $barrier->find_any(sub { $_[1]->isa('PPI::Token::Label')
                                     && $_[1]->content =~ /^\Q$lbl\E\s*:/ });
    $w->set_content('die');
    $nx->insert_before(PPI::Token::Quote::Double->new(qq{"Can't find label $lbl"}));
    $nx->delete;
  }
}

# Pre-pass (#1747): `goto LABEL` whose label sits in a NESTED block -- below
# the lowest block that holds both the goto and the label, inside an
# if/elsif/else/unless branch or a bare block.  perl finds such a label
# dynamically and takes the jump (it refuses only a construct that needs
# initialisation); the expression machinery alone would lower the goto to a
# lexical `(go :LABEL)` with no tag in scope -- an SBCL compile-time error
# that loses the whole top-level form.  Classify every such goto ONCE, here:
#   - supported: record it under the common block (refaddr), consumed by
#     _lower_block_1's _goto_nested_fire / _goto_dispatch_hook and the
#     if-clause steering in _lower_compound;
#   - a jump into a foreach (or a C-style for / while / until body, a
#     do/eval/map block, or past a declaration on the way) is REWRITTEN to the
#     equivalent run-time die: perl's own text for foreach, a `PCL:` text for
#     what PCL does not lower (rule 12: never a CL compile error).
# Normative: docs/ir-spec.md "goto into a nested block".
sub _classify_nested_gotos {
  my ($self, $doc) = @_;
  $self->{_nested_goto} = {};
  for my $w (@{ $doc->find(sub { $_[1]->isa('PPI::Token::Word')
                                 && $_[1]->content eq 'goto' }) || [] }) {
    my $nx = $w->snext_sibling or next;
    next unless $nx->isa('PPI::Token::Word')
      && $nx->content =~ /^\w+$/ && $nx->content !~ /^(?:sub|do|state|my|our|local)$/;
    # A word followed by a block or a list is an EXPRESSION, not a label:
    # `goto state $f = …` reaches here rewritten as `goto do { … }` (state.t).
    my $after = $nx->snext_sibling;
    next if $after && $after->isa('PPI::Structure');
    my $lbl = $nx->content;
    my ($A, $lab, $at_doc);
    for (my $p = $w->parent; $p; $p = $p->parent) {
      if ($p->isa('PPI::Structure::Block') || $p->isa('PPI::Document')) {
        $lab = _find_own_label($p, $lbl);
        if ($lab) { $A = $p; last }
        $at_doc = 1 if $p->isa('PPI::Document');
      }
      last if $p->isa('PPI::Statement::Sub');
      if ($p->isa('PPI::Structure::Block')) {
        my $prev = $p->sprevious_sibling;
        last if $prev && $prev->isa('PPI::Token::Word')
          && $prev->content =~ /^(?:sub|sort)$/;
      }
    }
    # A goto at FILE level whose label exists only inside a sub body (or
    # nowhere): no enclosing scope can find it -- perl dies "Can't find label
    # L" at run time (review s517a, g6.pl: `goto H6; sub s6 { H6: … }`).  The
    # sub-barrier half is _rewrite_unreachable_gotos'; a string eval's own
    # file level may still reach a label of its caller, so it is left alone.
    if (!$A && $at_doc && !$self->eval_mode) {
      $w->set_content('die');
      $nx->insert_before(PPI::Token::Quote::Double->new(qq{"Can't find label $lbl"}));
      $nx->delete;
      next;
    }
    next unless $A;
    my $T = $lab->parent;
    next if $T->parent == $A;    # a statement of the common list: the classic
                                 # tagbody / #63 / #252 machinery owns it
    my (@branches, @skips);
    my $why = $self->_goto_nested_path($A, $T, \@branches, \@skips);
    my @kids = $A->schildren;
    my $kid = _child_of($A, $w);
    my $k   = _child_of($A, $T);
    my ($gi) = grep { $kid && $kids[$_] == $kid } 0 .. $#kids;
    my ($ki) = grep { $kids[$_] == $k } 0 .. $#kids;
    my $forward = defined $gi && $gi < $ki;
    $why //= 'PCL: unsupported goto into a nested block past a declaration'
      if $forward
      && grep { $_->isa('PPI::Statement::Variable') || $self->_is_local_stmt($_) }
         @kids[$gi .. $ki - 1];   # the goto statement itself too
    if ($why) {
      (my $q = $why) =~ s/(["\\\$\@])/\\$1/g;
      $w->set_content('die');
      $nx->insert_before(PPI::Token::Quote::Double->new(qq{"$q"}));
      $nx->delete;
      next;
    }
    my $e = $self->{_nested_goto}{ refaddr $A }{ refaddr $T } //= {
      label => $lbl, k => $k, T => $T, branches => \@branches,
      skips => \@skips, forward => 0, inner => 0 };
    $e->{ $forward ? 'forward' : 'inner' } = 1;
  }
}

# The label token NAME inside NODE and not inside a nested sub (a goto cannot
# enter one), or undef.
sub _find_own_label {
  my ($node, $lbl) = @_;
  my $hit = $node->find_first(sub {
    return 0 unless $_[1]->isa('PPI::Token::Label')
      && $_[1]->content =~ /^\Q$lbl\E\s*:/;
    for (my $p = $_[1]->parent; $p && $p != $node; $p = $p->parent) {
      return 0 if $p->isa('PPI::Statement::Sub');
      if ($p->isa('PPI::Structure::Block')) {
        my $prev = $p->sprevious_sibling;
        return 0 if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
      }
    }
    return 1;
  });
  return $hit || undef;
}

# The significant child of LIST that contains NODE (or is NODE), or undef.
sub _child_of {
  my ($list, $node) = @_;
  for (my $p = $node; $p; $p = $p->parent) {
    return $p if $p->parent && $p->parent == $list;
  }
  return undef;
}

# Walk from the label's statement T up to the child of A, collecting what the
# entry dispatch steers: the if/unless clause BLOCKS on the path (@$br) and
# the path statements that are not first in their list (@$sk -- their earlier
# siblings are skipped on entry).  Returns the run-time die text for a shape
# the jump cannot take, else undef.
sub _goto_nested_path {
  my ($self, $A, $T, $br, $sk) = @_;
  for (my $n = $T; $n->parent != $A; ) {
    my $blk = $n->parent;
    return 'PCL: unsupported goto into a nested block'
      unless $blk && $blk->isa('PPI::Structure::Block');
    my @sib = $blk->schildren;
    my ($i) = grep { $sib[$_] == $n } 0 .. $#sib;
    if ($i) {
      return 'PCL: unsupported goto into a nested block past a declaration'
        if grep { $_->isa('PPI::Statement::Variable') || $self->_is_local_stmt($_) }
           @sib[0 .. $i - 1];
      push @$sk, $n;
    }
    my $own = $blk->parent;
    return 'PCL: unsupported goto into a nested block'
      unless $own && $own->isa('PPI::Statement::Compound');
    my ($head) = grep { !$_->isa('PPI::Token::Label') } $own->schildren;
    my $type = $own->type // '';
    if ($head && $head->isa('PPI::Structure::Block')) {
      # a bare block: entered as it stands
    }
    elsif ($type eq 'if') {
      push @$br, $blk;
    }
    elsif ($type eq 'foreach') {
      return q{Can't "goto" into the middle of a foreach loop};
    }
    else {
      return "PCL: unsupported goto into a $type loop";
    }
    $n = $own;
  }
  return undef;
}

# Pre-pass (#63/t183): Perl's `our @a` binds the bare name to the variable of
# the package CURRENT AT THE DECLARATION, for the rest of the enclosing
# lexical scope — a later `package` statement in the same block does NOT
# re-home it.  The emission resolves bare names by section package, so a use
# after an in-block package switch would silently read the wrong package's
# variable (array.t #8910 block: `package tmp; (\our @a)->$#*++;
# package main; my @b = @a;` must copy tmp::a).  Requalify the uses in the
# switched region to the declaring package's Perl spelling (`@a` → `@tmp::a`,
# `$a[0]` → `$tmp::a[0]`, `$#a` → `$#tmp::a`), reusing the rename passes'
# family-aware rewriter.  Narrow activation — everything else keeps today's
# behavior: the our-decl must sit inside a Structure::Block, AFTER an
# in-block `package` statement (an our that inherits the block's outer
# package is out of scope here), with a later same-block package switch.
# Conservative dies (→ whole-file v1) on shapes the flat rewrite cannot
# honor: a re-declaration of the name, or a nested package statement, in the
# switched region.
sub _requalify_block_our_after_pkg_switch {
  my ($self, $doc) = @_;
  for my $w (@{ $doc->find(sub { $_[1]->isa('PPI::Token::Word')
                                 && $_[1]->content eq 'our' }) || [] }) {
    my $stmt = $w->statement or next;
    # An our embedded in a subexpression — `(\our @a)->$#*++` — reports the
    # INNER Statement::Expression; climb to the statement whose parent is
    # the enclosing block/document.
    while ($stmt->parent && !($stmt->parent->isa('PPI::Structure::Block')
                              || $stmt->parent->isa('PPI::Document'))) {
      my $up = $stmt->parent->statement or last;
      last if $up == $stmt;
      $stmt = $up;
    }
    my $blk = $stmt->parent;
    next unless $blk && $blk->isa('PPI::Structure::Block');
    my $nx = $w->snext_sibling or next;
    my @names = $nx->isa('PPI::Token::Symbol') ? ($nx->content)
              : $nx->isa('PPI::Structure::List')
                ? (map  { $_->content }
                   grep { $_->isa('PPI::Token::Symbol') } map { $_->tokens } $nx)
              : ();
    next unless @names && !grep { !/^[\$\@\%]\w+$/ } @names;
    my $decl_pkg;
    for (my $p = $stmt->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
      next unless ref $p;
      if ($p->isa('PPI::Statement::Package')) { $decl_pkg = $p->namespace; last }
    }
    next unless defined $decl_pkg && $decl_pkg =~ /^\w+(?:::\w+)*$/;
    my ($cur, @switched) = ($decl_pkg);
    for (my $p = $stmt->snext_sibling; $p; $p = $p->snext_sibling) {
      next unless ref $p;
      if ($p->isa('PPI::Statement::Package')) { $cur = $p->namespace; next }
      next if $cur eq $decl_pkg;
      # RULED REFUSAL (M7 residue, #251; rephrased at the E4.1 flip, #242).
      # docs/not-supported.md: 'An our-alias whose requalified region contains
      # a nested package statement or an inner-scope re-declaration'.
      die "PCL: unsupported: `our` alias followed by a nested package"
        . " statement in the same block\n"
        if $p->isa('PPI::Node')
        && $p->find_any(sub { $_[1]->isa('PPI::Statement::Package') });
      push @switched, $p;
    }
    next unless @switched;
    for my $canon (@names) {
      my $sig = substr($canon, 0, 1);
      (my $bare = $canon) =~ s/^[\$\@\%]//;
      # An alias runs to the end of the block OR to the next declaration of
      # the same name, whichever comes first (M7, s355).  So a block-level
      # re-declaration does not defeat the requalification — it ENDS it: the
      # statements before it still belong to this alias, and the ones after
      # belong to the new binding, which gets its own turn in the outer loop
      # with its own decl_pkg.  Truncate rather than refuse.  (Role-Tiny's
      # subclass.t is the shape: one bare block declaring `our @ISA` in each
      # of four successive packages — ordinary Perl, and the whole file was
      # routing to v1 for it.)
      #
      # local is deliberately NOT a re-binder: it never re-binds the bare
      # name lexically — `local $a[3]` in the switched region still operates
      # on the requalified `@tmp::a` element (probe-verified vs perl), so the
      # flat rewrite stays correct.  Only my/our/state create new bindings.
      my @region;
      for my $s (@switched) {
        last if _block_level_redecl($s, $canon);
        # Any OTHER re-declaring shape keeps the conservative die, because
        # its binding ENDS before the block does and the outer alias then
        # resumes — a truncation would silently stop requalifying uses that
        # still belong to this alias.  Two live examples: a Compound HEAD
        # (`foreach my $a (…) {…}`, scoped to the loop) and an embedded decl
        # (`(\our @a)->$#*++`, not a Statement::Variable at all).
        #
        # SIGIL-EXACT (M7, s355 — the same lesson as M4): only a declaration
        # of THIS canonical variable re-binds it.  `foreach my $d (…)` binds
        # the SCALAR $d and leaves the `@d` alias alone, so the old
        # sigil-blind `[\$\@\%]` refused a requalification that was never
        # ambiguous — and the v1 fallback it dropped into then produced the
        # empty list where perl gives (1,2), probe-verified.
        # RULED REFUSAL (M7 residue, #251; rephrased at the E4.1 flip, #242).
        # docs/not-supported.md: 'An our-alias whose requalified region
        # contains a nested package statement or an inner-scope
        # re-declaration'.
        die "PCL: unsupported: `our` alias for '$sig$bare' re-declared in an"
          . " inner scope of the same block\n"
          if $s->isa('PPI::Node')
          && $s->content =~ /\b(?:my|our|state)\b[^;=]*\Q$sig$bare\E\b/;
        push @region, $s;
      }
      next unless @region;
      $self->_rewrite_var_uses(\@region, $canon, "${decl_pkg}::${bare}");
    }
  }
}

# Is $stmt a plain block-level `my`/`our`/`state` declaration STATEMENT that
# (re)binds $canon?  This is the one re-declaration shape
# _requalify_block_our_after_pkg_switch can honour by truncating: such a
# binding runs from here to the end of the enclosing block, so it cleanly
# partitions the block into "before = the old alias, after = this one".
# Every other shape (a Compound head, an embedded `our`, a decl nested in an
# inner block or sub) binds for a SHORTER extent than the rest of the block,
# which a truncation cannot express — those keep the caller's die.
sub _block_level_redecl {
  my ($stmt, $canon) = @_;
  return 0 unless ref $stmt && $stmt->isa('PPI::Statement::Variable');
  my $kw = ($stmt->schildren)[0];
  return 0 unless $kw && $kw->isa('PPI::Token::Word')
               && $kw->content =~ /^(?:my|our|state)$/;
  my @k = _strip_semi($stmt->schildren);
  return 0 unless @k >= 2;
  my @declared = $k[1]->isa('PPI::Token::Symbol') ? ($k[1]->content)
               : $k[1]->isa('PPI::Structure::List')
                 ? (map  { $_->content }
                    grep { $_->isa('PPI::Token::Symbol') } map { $_->tokens } $k[1])
               : ();
  return scalar grep { $_ eq $canon } @declared;
}

# Variables an in-block `package X;` must NOT re-home: perl itself keeps these
# in main whatever package is in effect, so a switch cannot move them ($_, @_,
# @ARGV/$ARGV/@ARGVOUT, %ENV, @INC/%INC, %SIG; %_args is PCL's own arg vector,
# same status).  This answers a DIFFERENT question from
# _forward_global_decls's %runtime_vars ("does this name need a defvar?"),
# which is why the two lists are separate and neither is derived from the
# other — keep them in step by cause, not by copy.
#
# `$a`/`$b` are NOT here (#287, s380).  They were, between s378 and s380, for
# a reason that has since been fixed at its own layer: the sort lowering used
# to hard-code `(lambda ($a $b) …)`, i.e. the SECTION's two symbols, so
# requalifying a `sort { $a <=> $b }` inside a switched region left the body
# reading X::$a while the lambda still bound the section's $a — a working sort
# turned silently wrong.  The lowering now binds the pair the comparator block
# actually reads (Pl::PExpr::_sort_pair, keyed on _pkg_region_at below), which
# is also what perl does: sort sets the $a/$b of the package the sort was
# COMPILED in.  @a/@b are ordinary globals and were never in this set.
# `%_` is the third forced-main `_` (task #4843): perl keeps it in main beside
# `$_` and `@_`.
my %PKG_SWITCH_IMMUNE_VARS = map { $_ => 1 }
  qw($_ @_ %_ %_args @ARGV $ARGV @ARGVOUT @INC %ENV %INC %SIG);

# (#239) Perl's `package X;` inside a BLOCK re-homes every unqualified
# package variable for the REST OF THAT BLOCK — the switch is lexical, ends
# with the block, and reaches nested blocks and nested sub bodies inside the
# region exactly as a file-level `package X;` reaches the rest of the file.
#
# v2 emits a block as ONE top-level CL form, and CL's reader interns every
# symbol in a top-level form BEFORE evaluation, so an `(in-package :X)`
# nested inside that form cannot change how the symbols around it were read:
# every bare `$z` in the region had already been interned in the ENCLOSING
# package.  A file-level `package X;` works precisely because D1-lite splits
# it into SEPARATE top-level forms — which is also why the plain bare block,
# the one shape D1-lite splits, was the only one measuring correct: probed
# s378 across nine block kinds, eval/do/sub/BEGIN/if/while/label/sort all
# wrote the ENCLOSING package's variable where perl writes X's.
#
# So requalify the region's bare names to X's Perl spelling up front, reusing
# the `our` trigger's family-aware rewriter ($z → $X::z, @a → @X::a,
# $a[0] → $X::a[0], $#a → $#X::a, and every interpolated spelling of those).
# Each bare name is classified four ways (RULED s377,
# docs/fable-answers-s376.md §7), from the scope walk below rather than a
# fresh regex walk:
#   (a) lexical — a my/state binding in scope, or an `our` ALIAS in scope,
#       whose home is the DECLARING package, never X and never the enclosing
#       one.  A my/state is left alone; an `our` is requalified to ITS home,
#       because leaving it alone would let the section package answer (the
#       s377 §9.1 finding: `our $x; { package Bar; $x = "X" }` wrote Bar::x
#       where perl writes main::x — the same family diverging in the
#       OPPOSITE direction in the bare-block path this pass now also covers);
#   (b) magic/special — %PKG_SWITCH_IMMUNE_VARS above, plus every name that
#       is not word-shaped ($1, $@, ${^WARNING_BITS}, …);
#   (c) already qualified — including a name _requalify_block_our_after_
#       pkg_switch has already rewritten, which is why this pass runs AFTER
#       it, and a name an inner switched region already claimed, which is
#       why the blocks are processed deepest-first;
#   (d) none of the above → a global of X → requalify, sigil-family-aware.
# A name whose declarator the resolver cannot READ dies (rule 12) rather
# than receiving a silently-wrong package home.
#
# SCOPE: variable symbols only.  Sub definitions, `*glob` installs and
# bareword CALLS inside such a region were probed s378 and are ALREADY homed
# to X correctly — they resolve through the package stack at lowering time,
# not through the CL reader, so they never had this bug.
sub _requalify_block_globals_after_pkg_switch {
  my ($self, $doc) = @_;
  my @blocks;
  for my $blk (@{ $doc->find('PPI::Structure::Block') || [] }) {
    # `package X { … }` (the block form) does not switch its ENCLOSING
    # scope, so it is not a region opener; its body is an ordinary section.
    next unless grep { $_->isa("PPI::Statement::Package") && !_pkg_stmt_has_block($_) }
                $blk->schildren;
    my $depth = 0;
    $depth++ for _ancestors($blk);
    push @blocks, [$depth, $blk];
  }
  for my $e (sort { $b->[0] <=> $a->[0] } @blocks) {
    $self->_requalify_switched_regions($e->[1]);
  }
  return;
}

# `package NAME { … }` (the block form) confines its package to the block and
# does NOT switch the enclosing scope, so it opens no region.  PPI 1.291's
# Statement::Package has no ->block accessor — ask the children.
sub _pkg_stmt_has_block {
  my ($stmt) = @_;
  return scalar grep { $_->isa('PPI::Structure::Block') } $stmt->schildren;
}

sub _ancestors {
  my ($node) = @_;
  my @a;
  for (my $p = $node->parent; $p; $p = $p->parent) { push @a, $p }
  return @a;
}

# Split one block into its package-switched regions and requalify each.  A
# region runs from a `package X;` statement to the next one (or the end of
# the block); the statements BEFORE the first switch keep the enclosing
# package and are never touched.
sub _requalify_switched_regions {
  my ($self, $blk) = @_;
  my ($pkg, @region, @regions);
  for my $s ($blk->schildren) {
    if ($s->isa("PPI::Statement::Package") && !_pkg_stmt_has_block($s)) {
      push @regions, [$pkg, [@region]] if defined $pkg && @region;
      ($pkg, @region) = ($s->namespace);
      next;
    }
    push @region, $s if defined $pkg;
  }
  push @regions, [$pkg, [@region]] if defined $pkg && @region;
  for my $r (@regions) {
    my ($p, $stmts) = @$r;
    next unless defined $p && $p =~ /^\w+(?:::\w+)*$/;
    $self->_requalify_region($stmts, $p);
  }
  return;
}

# #4421: the region opener for a block-form `package NAME { BLOCK }` that is
# lowered IN PLACE.  A block form at the top level (or directly in a flattened
# top-level bare block) is its own section, whose (in-package NAME) homes the
# bare names at read time; anywhere else -- a sub body, an `if` block, another
# package block, a string eval's collapsed region -- the reader is still in
# the enclosing package, and `sub run { package P { $x = 5 } }` wrote
# $main::x.  The block's statements are a region of NAME, requalified like a
# `package NAME;` region (the binder's positional package homes a global to
# NAME, an `our` to its declaring package; deepest block first).
sub _requalify_inplace_pkg_blocks {
  my ($self, $doc, $segments) = @_;
  my %section = map { (refaddr($_->{pkg_stmt}) => 1) }
                grep { $_->{blockform} && $_->{pkg_stmt} } @$segments;
  my @todo;
  for my $st (@{ $doc->find('PPI::Statement::Package') || [] }) {
    next if $section{ refaddr $st };
    my ($blk) = grep { $_->isa('PPI::Structure::Block') } $st->schildren;
    next unless $blk;
    next if $self->fallback_parser->feature_statement_refusal($st);   # `class NAME { }`
    my $ns = $st->namespace;
    next unless defined $ns && $ns =~ /^\w+(?:::\w+)*$/;
    push @todo, [scalar(_ancestors($blk)), $blk, $ns];
  }
  for my $e (sort { $b->[0] <=> $a->[0] } @todo) {
    $self->_requalify_region([ $e->[1]->schildren ], $e->[2]);
  }
  return;
}

# $keep (optional, s543h): ($tok, $canon, $home) -> true leaves that token as
# written although the binder gives it a home; $only (optional): the only
# canons worth offering -- the eval-text pass (_requalify_eval_text).
sub _requalify_region {
  my ($self, $stmts, $pkg, $keep, $only) = @_;
  # Candidate names: every variable the region MENTIONS, in any of the four
  # spellings a name can reach the emitter through — a Symbol token, an
  # ArrayIndex ($#a), a brace name in code (`${v}` `@{v}` `$#{v}` `${v}[0]`:
  # a Word in a Cast's Block, the spelling _rewrite_var_uses already rewrites
  # through _brace_name_refs), or interpolating text with no token of its own
  # ("$v" inside a string is the only appearance some globals have).  s543h:
  # a name spelled ONLY in braces was never a candidate, so `sub f { package
  # Bar; ${s} }` read $main::s -- and once an eval text's free names stopped
  # being region-bound parameters (#2091), so did `eval 'package Bar; ${s}'`.
  my %cand;
  for my $stmt (@$stmts) {
    next unless ref $stmt && $stmt->isa('PPI::Node');
    $cand{ $_->symbol } = 1 for @{ $stmt->find('PPI::Token::Symbol') || [] };
    for my $ai (@{ $stmt->find('PPI::Token::ArrayIndex') || [] }) {
      $cand{ '@' . substr($ai->content, 2) } = 1 if $ai->content =~ /^\$\#\w+$/;
    }
    $cand{ $_->[1] } = 1 for @{ _brace_name_refs($stmt) };
    # Interpolating text: the variables the BINDER reads there -- each
    # reference Pl::InterpScan reports, with the container it reads as its
    # canon (`"$$r{k}"` and `"@$r[0,1]"` read the scalar $r), the code of
    # `@{[ ... ]}` included; the SAME table the rewrite below asks per token
    # (#6151: a private regex collector named %r / @r there, which the binder
    # rightly holds no record of, and the compile died; and it never named $r,
    # so a global $r read only through such a deref kept the enclosing
    # package's home).
    for my $t (@{ $stmt->find('PPI::Token') || [] }) {
      my $txt = _interp_token_text($t);
      next unless defined $txt && $txt =~ /[\$\@]/;
      my $bd = Pl::Binder::for_node($self, $t);
      die "PCL internal: no binder holds `" . $t->content . "` at line "
        . ($t->line_number // '?') . " (no-binder) -- the block-package requalifier"
        . " cannot read its interpolation\n" unless $bd;
      $cand{$_} = 1 for $bd->use_canons($t);
    }
    # #5310: a one-token signature's DEFAULTS are code the binder records as
    # uses at the token -- `package Q; sub n ($x, $y = $g)` reads $Q::g, and
    # a name read only there was never offered.  Its text is not matched.
    for my $p (@{ $stmt->find('PPI::Token::Prototype') || [] }) {
      my $bd = Pl::Binder::for_node($self, $p) or next;
      $cand{$_} = 1 for $bd->use_canons($p);
    }
  }
  for my $canon (sort keys %cand) {
    next if $only && !$only->{$canon};
    my $sig = substr($canon, 0, 1);
    (my $bare = $canon) =~ s/^[\$\@\%]//;
    next unless $sig =~ /^[\$\@\%]$/;          # &sub / *glob: not this axis
    next if $bare =~ /::/;                     # (c) already qualified
    # (b) $1, $@, ${^X}, … — the WORD-SHAPED name class, and it is UNICODE
    # (#1741): under `use utf8` a source name is a decoded string, so
    # `{ package X; $ㄅĽuṞfⳐ = 5 }` inside a bare block must requalify to
    # `$X::ㄅĽuṞfⳐ` exactly as its ASCII twin does.  With the ASCII-only
    # `[A-Za-z_]` the write stayed UNQUALIFIED while every read of the same
    # global came out qualified — a silent wrong, because `in-package` is
    # read-time and cannot re-home a symbol inside a nested form
    # (reference_in_package_is_read_time).  `[^\W\d]` is the spelling
    # $VAR_TOKEN_RX's pipe-quoted alternative already uses, and it is a strict
    # superset of the old class on ASCII.  An all-DIGIT container name (#1650)
    # stays out, as it always was.
    next unless $bare =~ /^[^\W\d]\w*\z/;
    next if $PKG_SWITCH_IMMUNE_VARS{$canon};   # (b)
    my %homes;                                 # homes seen, ne $pkg -> pass 2
    # The rewriter offers EVERY ArrayIndex token of the region to $skip; one
    # that does not spell this name (`$#b`, or the qualified `$#a::x` whose
    # `$#a` prefix the rewriter's own `\b` would match) is not a use of it.
    my $not_this = sub {
      $_[0]->isa('PPI::Token::ArrayIndex')
        && $_[0]->content !~ /^\$\#\Q$bare\E\b(?!::)/;
    };
    $self->_rewrite_var_uses($stmts, $canon, "${pkg}::${bare}", undef, sub {
      return 1 if $not_this->($_[0]);
      my $h = $self->_requalify_home($_[0], $canon);
      return 1 if !defined $h;                 # (a) a lexical / its declarator
      return 1 if $keep && $keep->($_[0], $canon, $h);
      return 0 if $h eq $pkg;                  # (d) a global of X, an `our` of X
      $homes{$h} = 1;                          # an `our` / special / nested
      return 1;                                #   `package Y { }` home: pass 2
    });
    # Pass 2 -- every other home, each to its own package.  It runs second
    # because pass 1's $skip is what discovers them: every token that could
    # match this canon is offered to it exactly once.
    for my $home (sort keys %homes) {
      $self->_rewrite_var_uses($stmts, $canon, "${home}::${bare}", undef, sub {
        return 1 if $not_this->($_[0]);
        my $h = $self->_requalify_home($_[0], $canon);
        return 1 if $keep && defined($h) && $keep->($_[0], $canon, $h);
        return defined($h) && $h eq $home ? 0 : 1;
      });
    }
  }
  return;
}

# (s543h) In an EVAL text every name that is not a lexical -- the text's own
# or the caller's (a capture) -- is a PACKAGE variable read through its cell
# (#2091: _assemble_eval_mode no longer makes it a parameter), and the text is
# READ in the eval's package.  So a use the binder homes elsewhere takes the
# qualified spelling, exactly as a switched block region's does:
#   an `our` -- the caller's alias (#2557: the site's `our:CANON=PKG` list,
#     outer `our` records) or one the text declares -- its DECLARING package
#     (`our $o` in main, `eval 'package Foo; $o'` reads `$main::o`; so does
#     `eval '$o'` from a `package Other;` section of the file);
#   a global inside a leading `package X;` region -- X (it was looked up in X
#     at eval entry by p-eval-thunk's region binding, a snapshot);
#   a forced-main name -- main.
# `$a` / `$b` keep their sort pairing (the region's bare pair, #287).  A block
# region inside the text is the block requalifier's, which asked the same
# binder before this runs.
# COST: only the names the binder homes away from the eval's package can move
# (Binder::homed_away: an `our` of another package, a global of a leading
# `package X;` region, a forced-main name), so only those are offered, with
# or without a region (#5272, s543k) -- the requalifier walks the statements
# once per candidate name, and a 300-line eval text of 900 globals cost +68 %
# compile time when every name was a candidate.
sub _requalify_eval_text {
  my ($self, $doc) = @_;
  my @top = grep { $_->isa('PPI::Statement') } $doc->schildren;
  return unless @top;
  my $epkg = $self->eval_pkg // 'main';
  my $region = grep { $_->isa('PPI::Statement::Package') && !_pkg_stmt_has_block($_) } @top;
  my $only;
  # #5272 (s543k): the candidate filter holds WITH a leading region too (a
  # global of the region is homed away from the eval's package), so a 300-line
  # text of 900 globals behind `package Foo;` no longer walks the statements
  # once per name (+68 % compile time); emission unchanged by construction.
  if (my $bd = $self->{_binder}) {
    $only = { map { ($_ => 1) } $bd->homed_away($epkg) };
    return unless %$only;
  }
  elsif (!$region) { return }
  $self->_requalify_region(\@top, $epkg, sub {
    my ($tok, $canon, $home) = @_;
    return $home eq $epkg || $canon eq '$a' || $canon eq '$b';
  }, $only);
  return;
}

# The package whose spelling the requalifier gives $canon at this token, or
# undef to leave it as written -- the BINDER's answer (s533b, parser program
# 1c port 1; docs/binder-dual-run-s525.md §6 item 1), perl's pad model:
#   a my / state / param / lexsub, or the caller's lexical of a string eval
#   (`outer`, ir-spec §2b), or the token's OWN declaration  -> undef (leave);
#   an `our` alias -> the package in force at the DECLARATION (#475's rule);
#   a global -> the POSITIONAL package at the use (a `package Y { }` block
#   inside the region homes to Y); a forced-main name (gv.c S_gv_is_in_main:
#   `$STDOUT`, `@ENV`) -> main.
# `local` binds nothing, so `local $v` in the region localizes the
# requalified global.  It replaced a private scope walk (`_binding_at` and
# four helpers) that disagreed with perl in four shapes: #3800 (a `my` inside
# an EARLIER sibling anon sub), #3801 (the second `my` of `my $S = my $F`),
# #3804 (`tie my($x), CLASS`), #4423 (a C-style `for (my $i ...)`'s condition
# and step) -- and two homes (#4424).  RULE 12: a token the binder holds no
# record for DIES -- a guess here is a silently mis-homed value.
sub _requalify_home {
  my ($self, $tok, $canon) = @_;
  my $b = Pl::Binder::for_node($self, $tok);
  my ($home, $why) = $b ? $b->requalify_home($tok, $canon) : (undef, 'no-binder');
  die "PCL internal: the binder holds no record of $canon in `" . $tok->content
    . "` at line " . ($tok->line_number // '?') . " ($why) -- the block-package"
    . " requalifier cannot home it\n" if $why =~ /^no-/;
  return $home;
}

# The package a `package NAME;` statement has put in effect at this node:
# the nearest one that PRECEDES it in its own scope or any enclosing one.
# A `package` inside a preceding sibling BLOCK never leaks out of it, which
# is exactly why the walk looks at siblings and never inside them.
sub _pkg_in_effect_at {
  my ($node) = @_;
  my $stmt = _pkg_stmt_in_effect_at($node);
  return $stmt ? $stmt->namespace : 'main';
}

# The `package NAME;` STATEMENT itself, or undef when none is in effect.  ONE
# walk with two readers — the namespace above and the switched-region test
# below (rule 11: do not grow a third package-in-effect resolver).
sub _pkg_stmt_in_effect_at {
  my ($node) = @_;
  my $child = $node;
  for (my $p = $node->parent; $p; $child = $p, $p = $p->parent) {
    for (my $s = $child->sprevious_sibling; $s; $s = $s->sprevious_sibling) {
      return $s
        if $s->isa("PPI::Statement::Package") && !_pkg_stmt_has_block($s);
    }
  }
  return undef;
}

# The package of the BLOCK-LEVEL switched region this node sits in, or undef.
#
# The distinction matters to every consumer that has to know whether the CL
# READER already interned the surrounding bare names in this package or in
# the enclosing one.  A FILE-level `package X;` is split by D1-lite into its
# own top-level form, so a bare `$a` there is read as X's `$a` and nothing
# needs rewriting; a BLOCK-level one is not, which is the whole reason
# _requalify_block_globals_after_pkg_switch rewrites the region's source
# spellings.  So "undef" here means exactly "this node's bare names were NOT
# requalified", and the qualifying condition is deliberately the same one
# that pass uses: a `package X;` STATEMENT (never the `package X { … }` block
# form) whose parent is a Block, with a word-shaped namespace.
sub _pkg_region_at {
  my ($node) = @_;
  my $stmt = _pkg_stmt_in_effect_at($node) or return undef;
  my $par  = $stmt->parent                 or return undef;
  return undef unless $par->isa('PPI::Structure::Block');
  my $ns = $stmt->namespace;
  return undef unless defined $ns && $ns =~ /^\w+(?:::\w+)*$/;
  return $ns;
}

# Merge prototypes declared by every use/require in the document (nested ones
# included — pack.t's `BEGIN { require './test.pl' }`) into the shared
# Environment, mirroring v1's statement-time extraction (use →
# _extract_module_prototypes with the import list; require → module form, or
# literal non-interpolating file path via _extract_file_prototypes).  See the
# parse() call-site comment for why this must run before expression parsing.
# E4.1 M1 (RULED s353, fable-answers-s352.md §1.2): may segment 0's leading
# statements be swept INTO the eval package region?  True only when every
# one is a single-scalar `my` declaration whose initializer is built from
# WHITELISTED material: scalars declared by an EARLIER leading `my`, magic
# variables (`$_[1]`, `@_`, `$_` — runtime-special, never *package*-interned),
# literals with no live sigil, operators/casts/subscripts/parens over those.
# The swept-in statements then run inside the region thunk, i.e. under
# `*package*` = X; the whitelist exists precisely to make that binding
# unobservable — a free package name, an interpolated global, or a bareword
# call would resolve in X where perl resolves it in the CALLER's package
# (the #240 silent-wrong, one statement earlier).  WHITELIST, never a
# blacklist: anything unrecognized refuses (rule 12; the residue risk is a
# scanner missing a spelling — the s332 §9 lesson).  This is Sub::Quote's
# accessor/constructor shape, Moo's code generator:
#   { my $x = ${$_[1]->{"\$x"}}; …; package X; sub NAME { … } }
sub _eval_safe_leading_stmts {
  my ($self, $stmts) = @_;
  my %own;   # scalars declared by earlier leading statements
  for my $stmt (@$stmts) {
    return 0 unless $stmt->isa('PPI::Statement::Variable');
    my @k = grep { $_->significant } $stmt->children;
    pop @k if @k && $k[-1]->isa('PPI::Token::Structure')
                 && $k[-1]->content eq ';';
    return 0 unless @k >= 2
      && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'my'
      && $k[1]->isa('PPI::Token::Symbol')
      && $k[1]->content =~ /^\$\w+$/;
    my $target = $k[1]->content;
    # Shape: `my $x;` or `my $x = INIT;` — attributes, declarator
    # modifiers, list targets all refuse.
    my @init;
    if (@k > 2) {
      return 0 unless $k[2]->isa('PPI::Token::Operator')
        && $k[2]->content eq '=';
      @init = @k[3 .. $#k];
      return 0 unless @init;
    }
    for my $el (@init) {
      for my $t ($el->isa('PPI::Node') ? $el->tokens : ($el)) {
        next unless $t->significant;
        next if $t->isa('PPI::Token::Magic');    # BEFORE Symbol: Magic ISA Symbol
        if ($t->isa('PPI::Token::Symbol')) {
          return 0 unless $own{ $t->content };   # own target NOT allowed: in
          next;                                  # `my $x = $x` the RHS is the
        }                                        # caller's — unknowable here
        next if $t->isa('PPI::Token::Number');
        next if $t->isa('PPI::Token::Quote::Single')
             || $t->isa('PPI::Token::Quote::Literal');
        if ($t->isa('PPI::Token::Quote::Double')
            || $t->isa('PPI::Token::Quote::Interpolate')) {
          # Interpolation resolves free names too — allow only when no LIVE
          # sigil survives escape stripping ("\$x" is literal text).
          (my $body = $t->content) =~ s/\\.//g;
          return 0 if $body =~ /[\$\@]/;
          next;
        }
        next if $t->isa('PPI::Token::Operator');
        next if $t->isa('PPI::Token::Cast');
        next if $t->isa('PPI::Token::Structure');
        return 0;   # Words (bareword calls), heredocs, ArrayIndex, anything new
      }
    }
    $own{$target} = 1;
  }
  return 1;
}

# M1's companion for the TRAILING statements of the flattened-block shape:
# true when every statement is built from literals/operators/structure only
# (`1;` — the routine eval-truth tail).  No symbols, no words: a trailing
# expression with a name in it would resolve in the region package X where
# perl, back outside the block, resolves it in the CALLER's package.
sub _eval_literal_only_stmts {
  my ($stmts) = @_;
  for my $stmt (@$stmts) {
    return 0 unless $stmt->isa('PPI::Statement');
    for my $t ($stmt->tokens) {
      next unless $t->significant;
      next if $t->isa('PPI::Token::Number');
      next if $t->isa('PPI::Token::Quote::Single')
           || $t->isa('PPI::Token::Quote::Literal');
      next if $t->isa('PPI::Token::Operator');
      next if $t->isa('PPI::Token::Structure');
      return 0;
    }
  }
  return 1;
}

# Is SEG a STATEMENT-FORM package switch — `package X;`, the shape whose effect
# runs to the end of its enclosing scope?  ONE reading, because the eval
# collapse asks it four times and the answer decides both "is this the switch I
# can collapse" and "is this segment free of a switch" (task #1587).  A
# BLOCK-form segment carries `pkg_stmt` too (it has one) but is NOT a switch:
# it is self-contained, and the code after it is back in the outer package.
sub _seg_is_pkg_switch {
  my ($seg) = @_;
  return $seg->{pkg_stmt} && !$seg->{blockform} ? 1 : 0;
}


# Register `*NAME = sub () { ... }` glob-installed constant subs as zero-arg
# prototypes (see the parse() call site).  Only the EXPLICIT empty prototype
# registers — a plain `*NAME = sub {...}` or `*NAME = \&other` has no arity
# contract to learn.  `local *NAME = ...` is skipped (temporary rebind, not a
# declaration).  Package-qualified targets register under the bare name too:
# PExpr's known-word checks look up the spelling at the call site.
# A file's OWN `use constant` names, registered as zero-arg prototypes before
# any body is lowered (see the parse() call site) — the same service
# _premerge_glob_const_prototypes performs for the `*NAME = sub () {…}` idiom,
# and needed for the same reason: a named sub's BODY is lowered before the
# in-stream `use constant` statement reaches v1's _emit_constant, so inside a
# sub the name was not known to be zero-arg and swallowed the rest of the
# expression as ARGUMENTS.  Measured (task #711):
#
#     use constant K => 4;
#     sub p { substr($_[0], $_[1] - K + 1, K) }     # perl: 4 chars
#
# emitted `(p-substr $s (p-- $start (pl-K 1 (pl-K))))` — K(+1, K), so substr
# got TWO arguments and answered 5 characters.  That is what made
# `File::Temp::tempfile(OPEN => 0)` die "The template must end with at least 4
# 'X' characters" on a template ending in ten X.
#
# The `use` statements are the collection every file-level `use` feeds
# (Pl::Parser::use_statements_of), so a literal `BEGIN { eval "use constant
# PI4 => 4; 1" }` declares PI4 from its BEGIN statement too (s551a; ANCHOR =
# the statement that gives the site and the package).
sub _premerge_use_constant_prototypes {
  my ($self, $doc) = @_;
  my $fp = $self->fallback_parser;
  for my $u (Pl::Parser::use_statements_of($doc)) {
    my ($inc, $at) = @$u;
    next unless ($inc->type // '') eq 'use' && ($inc->module // '') eq 'constant';
    local $self->environment->{reg_site} = Pl::Parser::use_reg_site($at);  # #2871
    # ... in the PACKAGE the `use` compiles in (task #3870), the way the
    # include pre-merge positions an import (#3143).  Registered under `main`,
    # a constant of `package A` lost to the record a later `require` of a
    # module declaring the SAME name merged into A (positioned at the
    # require): every call above the require read the name as unknown -- the
    # string "_INTERNAL_DEBUG" in Log::Log4perl::Appender::new, true.
    local $fp->environment->package_stack->[-1] = _package_of_element($at);
    # ... with a literal scalar's FOLD (task #4982), so a sub body lowered
    # before the in-stream statement folds its uses too.  A COMPUTED list's
    # known names (#6147) get the record without a fold: the value is the
    # run-time import's.
    my $r = Pl::Parser::use_constant_read($inc);
    if ($r->{static}) {
      $fp->register_constant_prototype($_->[0], $fp->constant_fold_cl($_->[1]))
        for @{ $r->{pairs} };
    }
    else { $fp->register_constant_prototype($_) for @{ $r->{names} } }
  }
}

sub _premerge_glob_const_prototypes {
  my ($self, $doc) = @_;
  for my $stmt (@{ $doc->find('PPI::Statement') || [] }) {
    my @k = grep { $_->significant } $stmt->children;
    next if @k < 4;
    next if !($k[0]->isa('PPI::Token::Symbol')
              && $k[0]->content =~ /^\*(?:\w+(?:::\w+)*::)?(\w+)$/);
    my $name = $1;
    next if !($k[1]->isa('PPI::Token::Operator') && $k[1]->content eq '=');
    # `*NAME = \&OTHER` inside BEGIN (task #83): the glob alias runs during
    # compilation, so perl treats a later bare `NAME` as a sub CALL, not a
    # string.  Register NAME with the default prototype-less signature (the
    # same shape the sub pre-pass gives a plain `sub NAME`); the runtime
    # glob-assign installs the function the call resolves to.  BEGIN-gated
    # on purpose: a plain runtime `*NAME = \&OTHER` leaves later barewords
    # as strings in perl too (no compile-time knowledge) — current behavior
    # is already correct there.
    my $in_begin = _inside_begin_block($stmt);
    if ($k[2]->isa('PPI::Token::Cast') && $k[2]->content eq '\\'
        && $k[3]->isa('PPI::Token::Symbol') && $k[3]->content =~ /^&/) {
      next unless $in_begin;
      $self->environment->add_prototype($name,
        { params => [], min_params => -1, is_proto => 0 }, undef,
        Pl::PExpr::TokenUtils::decl_site($stmt));
      next;
    }
    next if !($k[2]->isa('PPI::Token::Word') && $k[2]->content eq 'sub');
    next if !($k[3]->isa('PPI::Token::Prototype') && $k[3]->content eq '()');
    my $site = Pl::Parser::use_reg_site($stmt);   # #2871: unknown above it
    # Outside a BEGIN body the assignment runs at RUN time: perl's parse never
    # sees it, so the record is only PCL's arity hint for a name nothing else
    # declares -- it never displaces an earlier fact of the name
    # (Environment::_site_chain): `use constant PI => 3; *PI = sub () { 9 };
    # print PI` folds 3, as perl inlined it (s551a).
    $site->{runtime} = 1 if $site && !$in_begin;
    $self->environment->add_prototype($name, {
      params     => [],
      min_params => 0,
      max_params => 0,
      is_proto   => 1,
      proto_string => '',
    }, undef, $site);
  }
}

# Which package does this element compile in?  A `package NAME;` statement
# governs its following siblings; a `package NAME { … }` block governs its
# contents.  Walk out through the enclosing nodes, checking the preceding
# siblings at each level and then the parent itself.
sub _package_of_element {
  my ($el) = @_;
  for (my $n = $el; $n; $n = $n->parent) {
    for (my $p = $n->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
      # A `package NAME { ... }` BLOCK governs only its own contents, never
      # the statements after it (task #3870: index.t's `package o { use
      # overload ... }` put the file's later `use constant`s in `o`).
      next if ref $p && $p->isa('PPI::Statement::Package')
              && grep { $_->isa('PPI::Structure::Block') } $p->schildren;
      return $p->namespace
        if ref $p && $p->isa('PPI::Statement::Package') && $p->namespace;
    }
    my $par = $n->parent or last;
    return $par->namespace
      if $par->isa('PPI::Statement::Package') && $par->namespace;
  }
  return 'main';
}

# `use subs LIST` PREDECLARES the names in the package it appears in, and that
# predeclaration is the ONLY thing that lets a name displace a core builtin
# there — a plain `sub readpipe {…}` does not (probed 5.40.3, task #703).  The
# effect is PACKAGE-scoped, not lexical: `package Other;` in the same scope
# stops seeing it and re-entering the declaring package brings it back.
#
# Records the SOURCE POSITION too, because perl decides this at each use site's
# parse: a backtick BEFORE the `use subs` is still the builtin.  See
# Pl::Environment::builtin_is_overridden.
# The LANGUAGE pragmas: `use` statements that configure the compiler and
# install no subs in the using package.  ONE reading — the prototype pre-merge
# never reads their files (v1's use-branch short-circuits before its extraction
# call) and the builtin-override recorder never reads their argument list as a
# list of imported names (`use feature qw(fc)` imports nothing, and `fc` is an
# overridable keyword).  A module NOT listed here may install subs, which is
# why `autodie` and `constant` are absent: perl lets both displace a builtin.
our $PRAGMA_INCLUDES = qr/^(?:overload|base|parent|lib|strict|warnings|warnings::register|
                             feature|utf8|open|bytes|locale|integer|builtin|overloading|
                             XSLoader|DynaLoader|re)$/x;

sub _premerge_builtin_overrides {
  my ($self, $doc) = @_;
  $self->_record_use_overrides($doc);
  $self->_record_glob_overrides($doc);
}

# `use subs LIST` and `use Module LIST`: both PREDECLARE names in the package
# the statement appears in.  perl's own rule is ONE rule — a weak keyword is
# displaced by a sub that was IMPORTED into the package (the glob's
# IMPORTED_CV flag) or predeclared with `use subs` — so both spellings feed
# the SAME registry (task #1870/#1992).  `use Time::HiRes qw(time sleep)` is
# the everyday case; the import list is the only static evidence of what the
# module installs, and a name it does not export dies at the import anyway.
sub _record_use_overrides {
  my ($self, $doc) = @_;
  my $fp  = $self->fallback_parser;
  my $env = $self->environment;
  # #3184: a literal `BEGIN { eval q{ use M LIST } }` imports too, at the
  # BEGIN statement's package and site (Pl::Parser::use_statements_of).
  for my $u (Pl::Parser::use_statements_of($doc)) {
    my ($inc, $at) = @$u;
    my $type = $inc->type // '';
    next if $type ne 'use' && $type ne 'no';
    my $mod = $inc->module // '';
    next if $mod eq '';
    my $pkg = _package_of_element($at);
    my $loc = $at->location || [0, 0];
    if ($type eq 'no') {
      $self->_record_no_override_end($inc, $mod, $pkg, $loc);
      next;
    }
    if ($mod eq 'subs') {
      # bare_quote: every argument of `use subs` IS a name, so the
      # unparenthesised `use subs "readpipe";` spelling counts here — which it
      # must not for a general module (see _parse_use_import_list's note).
      $env->add_builtin_override($pkg, $_, $loc->[0], $loc->[1])
        for $fp->_parse_use_import_list($inc, bare_quote => 1);
      next;
    }
    next if $mod =~ $PRAGMA_INCLUDES;
    # A fat comma in the argument list means the arguments are a KEY => VALUE
    # CONFIGURATION, not a list of names to import, so nothing there names an
    # imported sub.
    next if grep { $_->isa('PPI::Token::Operator') && $_->content eq '=>' }
                 @{ $inc->find('PPI::Token::Operator') || [] };
    # A general module's import list: only the names perl would let displace a
    # builtin at all (Environment::builtin_is_overridable, Perl_keyword()'s
    # weak half) are recorded, so `use POSIX qw(floor)` and `use Fcntl qw(:flock)`
    # leave the registry untouched.
    for my $name ($self->_use_imported_names($inc, $mod)) {
      next if $name !~ /\A\w+\z/;
      next if !$env->builtin_is_overridable($name);
      $env->add_builtin_override($pkg, $name, $loc->[0], $loc->[1]);
    }
  }
}

# The names a `use MODULE ...` / `no MODULE ...` statement imports, as perl's
# Exporter reads them (task #2873): the explicit list, a `:tag` in it expanded
# through the module's %EXPORT_TAGS, and NO list at all = the module's
# @EXPORT (an empty `()` imports nothing).  The module's lists are the literal
# ones Parser::module_import_sets read when its prototypes were extracted.
sub _use_imported_names {
  my ($self, $inc, $mod) = @_;
  my $fp    = $self->fallback_parser;
  my @names = $fp->_parse_use_import_list($inc);
  my $has_args = grep {
      !($_->isa('PPI::Token::Word') && ($_->content eq ($inc->type // '') || $_->content eq $mod))
      && !$_->isa('PPI::Token::Number') && !($_->isa('PPI::Token::Structure') && $_->content eq ';')
  } $inc->schildren;
  my ($menv, $looked);
  my $module_env = sub {
    return $menv if $looked++;
    local $!;
    return $menv = $fp->_extract_module_prototypes($mod);
  };
  if (!$has_args) {
    my $m = $module_env->();
    return @{ ($m ? $m->import_sets->{''} : undef) || [] };
  }
  # An unparenthesised quoted list (`use File::Glob ':bsd_glob'`) is read the
  # way the prototype merge reads it (#2879): ONE reading, Parser's.
  @names = $fp->bare_quote_import_names($inc, $module_env->(), $mod) if !@names;
  return @names if !grep { /\A:/ } @names;
  my $m = $module_env->() or return grep { !/\A:/ } @names;
  return Pl::Parser::_expand_import_tags($m, \@names);
}

# `no MODULE LIST`: a module that defines an `unimport` takes its imports
# back from here (task #2873: `no autodie;`), so the override of each name
# ENDS at this statement.  A module without one leaves the override alone,
# which is what perl's `no` does for it.
sub _record_no_override_end {
  my ($self, $inc, $mod, $pkg, $loc) = @_;
  return if $mod =~ $PRAGMA_INCLUDES || $mod eq 'subs';
  my $env  = $self->environment;
  local $!;
  my $menv = $self->fallback_parser->_extract_module_prototypes($mod) or return;
  return if !$menv->raw_prototype('unimport');
  for my $name ($self->_use_imported_names($inc, $mod)) {
    next if $name !~ /\A\w+\z/;
    $env->end_builtin_override($pkg, $name, $loc->[0], $loc->[1]);
  }
}

# A COMPILE-TIME glob assignment `*PKG::NAME = <a sub>` displaces the builtin
# NAME — for PKG, or for EVERY package when PKG is `CORE::GLOBAL` (perlsub,
# "Overriding Built-in Functions"; task #1870).  Three conditions, each probed
# against 5.40.3 (scratch probes ovr-perlrule.pl):
#   * it must run at COMPILE time — a run-time `*P::umask = sub {…}` does NOT
#     displace the builtin (probe row 4);
#   * the CV must come from another package — `package P; BEGIN { *P::getppid
#     = sub {…} }` keeps the builtin (row 2), which is perl's IMPORTED_CV rule
#     and the same reason a plain `sub readpipe {…}` does not override;
#   * `CORE::GLOBAL` is exempt from that second condition: it displaces the
#     keyword globally and its sub is called QUALIFIED there.
sub _record_glob_overrides {
  my ($self, $doc) = @_;
  my $env = $self->environment;
  for my $sym (@{ $doc->find('PPI::Token::Symbol') || [] }) {
    my $content = $sym->content;
    next if $content !~ /\A\*([A-Za-z_]\w*(?:::[A-Za-z_]\w*)*)::(\w+)\z/;
    my ($target, $name) = ($1, $2);
    next if !$env->builtin_is_overridable($name);
    next if !_is_assigned_glob($sym);
    next if !_inside_begin_block($sym);
    my $loc = $sym->location || [0, 0];
    if ($target eq 'CORE::GLOBAL') {
      $env->add_global_builtin_override($name, $loc->[0], $loc->[1]);
      next;
    }
    next if _package_of_element($sym) eq $target;
    $env->add_builtin_override($target, $name, $loc->[0], $loc->[1]);
  }
}

# `*X = …` — the glob must be the assignment's TARGET; `my $r = \*X::name` and
# `local *X::name` (without a value) install nothing.
sub _is_assigned_glob {
  my ($sym) = @_;
  my $next = $sym->snext_sibling or return 0;
  return $next->isa('PPI::Token::Operator') && $next->content eq '=';
}

sub _inside_begin_block {
  my ($el) = @_;
  for (my $n = $el; $n; $n = $n->parent) {
    return 1
      if $n->isa('PPI::Statement::Scheduled') && ($n->type // '') eq 'BEGIN';
  }
  return 0;
}

sub _premerge_include_prototypes {
  my ($self, $doc) = @_;
  # A MISSING MODULE FILE IS NORMAL CONTROL FLOW HERE — most `use`d modules
  # have no shim to read — but `_find_module_file`'s failed probes leave errno
  # set, and perl's `die` takes its EXIT STATUS from errno when it is nonzero.
  # So the exit code of a ruled refusal downstream depended on whether this
  # pass had probed for a file: measured at #484, moving this call before the
  # token repairs turned t/op/lvref.t's `Parser2 TODO:` refusal from rc 255
  # into rc 2 (ENOENT) with byte-identical output and an identical message.
  # Contain it where the noise is made.
  local $!;
  # Modules v1's use-branch short-circuits BEFORE its extraction call —
  # never extract these (v1 order: version pragma / overload / base+parent /
  # the pragma list / lib).  `use feature` in particular reaches PPI shapes
  # the module transpiler warns about ("Handle single node of unknown
  # type") — and pl2cl's stderr must stay clean: test harnesses capture it.
  # ($PRAGMA_INCLUDES, read by _premerge_one_include.)
  $self->_seed_use_lib($doc);
  $self->_premerge_one_include($_) for Pl::Parser::use_statements_of($doc);
  # A call that IS a `use` for the parse (#4881) -- read AFTER the loop above,
  # because whether a name carries the import-directive fact is itself an
  # imported fact (`use Test::More` brings `use_ok`'s record).
  $self->_premerge_one_include($_) for $self->_import_directive_uses($doc);
  # The module's OWN unit reads its facts overlay at its `package` statement
  # (task #2878, Pl::Parser::register_unit_overlay).
  return if !$self->has_filename;
  my $fp = $self->fallback_parser;
  for my $pkg (@{ $doc->find('PPI::Statement::Package') || [] }) {
    my $name = $pkg->namespace or next;
    $fp->register_unit_overlay($name, $self->filename,
                               Pl::Parser::use_reg_site($pkg));
  }
}

sub _seed_use_lib {
  my ($self, $doc) = @_;
  local $!;   # a failed probe's errno (see _premerge_include_prototypes)
  my $fp = $self->fallback_parser;
  # `use lib "dir"` paths must reach the TRANSPILE-TIME search list before
  # the extraction loop (_premerge_include_prototypes), or a module the file
  # itself puts on @INC is never found and its prototypes (block-form `(&@)`
  # etc.) are silently lost.  v1 got this for free from statement ORDER (its use-lib branch
  # unshifts onto inc_paths as it walks); this pre-pass runs before any
  # statement, so seed it here.  Literal strings and qw() only — an
  # interpolated path is runtime-computed (the #235 family) and stays out.
  # A path already on the list is SKIPPED, which is what makes this sub safe
  # to call again (#484 runs the pre-merge before the token repairs as well;
  # #6638 seeds the list before asking a module whether it turns utf8 on).
  my $seed = sub {
    my %have = map { $_ => 1 } @{ $fp->inc_paths };
    unshift @{ $fp->inc_paths }, grep { !$have{$_} } @_;
  };
  for my $inc (@{ $doc->find('PPI::Statement::Include') || [] }) {
    next unless ($inc->type // '') eq 'use' && ($inc->module // '') eq 'lib';
    $seed->(@$_) for Pl::Parser::use_lib_literal_dirs($inc);
  }
}

# One [INCLUDE, ANCHOR, ...] of _premerge_include_prototypes: the include's
# prototype facts merged at ANCHOR's site and package.
sub _premerge_one_include {
  my ($self, $u) = @_;
  my ($inc, $at) = @$u;
  my $fp   = $self->fallback_parser;
  my $type = $inc->type // '';
  # #2871: what this statement imports is in force from HERE (#3184: a
  # BEGIN-eval'd `use` from its BEGIN statement).
  local $self->environment->{reg_site} = Pl::Parser::use_reg_site($at);
  # ... and in the PACKAGE it compiles in (task #3143): an import lands in
  # that package's stash, and the in-parse re-merge registers it there --
  # registered under `main` here, the re-merge of a later `require` became
  # the package's FIRST record and hid every call above it.
  local $fp->environment->package_stack->[-1] = _package_of_element($at);
  if ($type eq 'use') {
    my $module = $inc->module or return;
    return $fp->merge_re_import($inc) if $module eq 're';
    return if $module =~ $PRAGMA_INCLUDES;
    $fp->merge_use_facts($inc, $at);   # the ONE merge of a `use` line (s552a)
  } elsif ($type eq 'require') {
    if (my $module = $inc->module) {
      my $menv = $fp->_extract_module_prototypes($module) or return;
      $fp->_merge_module_prototypes($menv, undef, $module);
      return;
    }
    my ($q) = grep { $_->isa('PPI::Token::Quote') } $inc->schildren;
    return unless $q;
    my $interpolating = $q->isa('PPI::Token::Quote::Double')
                     || $q->isa('PPI::Token::Quote::Interpolate');
    my $path = $q->string;
    return if $interpolating && $path =~ /[\$\@]/;   # runtime-computed → v1 rule: skip
    my $fenv = $fp->_extract_file_prototypes($path) or return;
    $fp->_merge_module_prototypes($fenv, undef);
  }
  return;
}

# THE IMPORT-DIRECTIVE MECHANISM (task #4881, ruled s541): a call, as a
# statement directly in a BEGIN block's body, of a sub whose record carries the
# import-directive fact (Pl::Parser::_with_import_directive -- data a shim or
# a facts overlay declares, never a name here), with a LITERAL module name as
# its first argument, is `use MODULE LIST` at that statement FOR THE PARSE
# FACTS ONLY: `BEGIN { use_ok('M') }` imports M's `()` constants and
# prototypes at BEGIN time in perl, so a later `CONST + 1 .. N` is a term
# there.  The call itself still runs and loads M; nothing is emitted from
# this.  Outside a BEGIN the call runs after the parse and imports nothing
# the parse could see -- no effect, as in perl.  Shapes (the 146-file census,
# s539a): `NAME(LIT, ...)` alone or followed by `||` / `or` / `&&` / `and`
# (the call is the expression's first operand, always run), and the
# paren-less `NAME LIT, ...` to the statement's end.  A non-literal first
# argument (`use_ok($class)`) is computed: no effect, no die.  Returns
# [INCLUDE, ANCHOR, KEEP] triples like Pl::Parser::use_statements_of.
my %DIRECTIVE_TAIL_OPS = map { $_ => 1 } qw(|| or && and);

sub _import_directive_uses {
  my ($self, $doc) = @_;
  my $env = $self->environment;
  my @out;
  for my $pair (Pl::Parser::begin_body_statements($doc)) {
    my $st = $pair->[1];
    next if ref $st ne 'PPI::Statement';
    my ($word, @rest) = $st->schildren;
    next if !$word || !$word->isa('PPI::Token::Word');
    local $env->package_stack->[-1] = _package_of_element($st);
    my $rec = $env->raw_prototype($word->content);
    next if ref($rec) ne 'HASH' || !$rec->{import_directive};
    my $text = _directive_use_text(\@rest) // next;
    my $frag = Pl::Parser::fragment_doc($text) or next;
    my @fs = $frag->schildren;
    next if @fs != 1 || !$fs[0]->isa('PPI::Statement::Include');
    push @out, [$fs[0], $st, $frag];
  }
  return @out;
}

# The `use MODULE LIST;` text a directive call's argument tokens (everything
# after the sub's name) spell, or undef when they are not one of the shapes
# above.
sub _directive_use_text {
  my ($rest) = @_;
  my @r = @$rest;
  pop @r if @r && $r[-1]->isa('PPI::Token::Structure') && $r[-1]->content eq ';';
  return undef if !@r;
  my @args;
  if ($r[0]->isa('PPI::Structure::List')) {
    return undef if @r > 1 && !($r[1]->isa('PPI::Token::Operator')
                                && $DIRECTIVE_TAIL_OPS{ $r[1]->content });
    my @in = $r[0]->schildren;
    return undef if @in != 1 || !$in[0]->isa('PPI::Statement::Expression');
    @args = $in[0]->schildren;
  } else {
    return undef if grep { $_->isa('PPI::Token::Operator')
                           && $DIRECTIVE_TAIL_OPS{ $_->content } } @r;
    @args = @r;
  }
  my $mod = shift @args;
  return undef if !$mod->isa('PPI::Token::Quote');
  return undef if !($mod->isa('PPI::Token::Quote::Single')
                    || $mod->isa('PPI::Token::Quote::Literal'))
                  && $mod->string =~ /[\$\@\\]/;
  my $name = $mod->string;
  return undef if $name !~ /\A[A-Za-z_]\w*(?:::\w+)*\z/;
  return "use $name;" if !@args;
  my $comma = shift @args;
  return undef if !($comma->isa('PPI::Token::Operator')
                    && ($comma->content eq ',' || $comma->content eq '=>'));
  return @args ? 'use ' . $name . ' ' . join(' ', map { $_->content } @args) . ';'
               : "use $name;";
}

sub _source {
  my $self = shift;
  return $self->code if $self->has_code;
  open my $fh, '<', $self->filename or die "Parser2: cannot read " . $self->filename . ": $!";
  local $/;
  return scalar <$fh>;
}

# FILE-PRIVATE CELLS (#2633, ir-spec §2b).  The PROGRAM is the one unit that
# owns the identity spelling of a promoted file lexical; every other unit — a
# string eval or `do FILE` (eval mode), a `use`/`require`d file (module mode) —
# shares its packages with the program and with each other, so its cells must
# not be named by the lexical's own name.
sub _program_unit {
  my $self = shift;
  return !$self->eval_mode && !$self->module_unit;
}

# The FIRST number a unit's `$name__file__N` cells take.  The program counts
# from 0 (unchanged); a non-program unit counts from a base derived from a
# digest of its SOURCE TEXT — never a path: an eval has none, and the emission
# must be the same on every machine — so two units compiled into one package
# never mint the same cell, while one text always emits the same names (the
# eval / module caches stay keyed by text).  Every cell of a unit shares the
# base, so the `__file__N` ordering rules inside a unit are unchanged.
#
# WIDTH (Fable ruling s505/s506): 52 digest bits.  Two units compiled into one
# package that promote a same-named lexical and draw the same base would share
# that cell SILENTLY, and code generators (Sub::Quote, Moo accessors) mint
# thousands of eval texts capturing the same names: 10,000 units collide with
# ~5 % odds at 30 bits, ~1e-8 at 52.  The number is built from two hex() calls
# of at most 7 digits (one hex() of more than 8 raises perl's `portable`
# warning) in INTEGER arithmetic; 1000 * (1 + n) < 2^62 is exact in a 64-bit
# IV.  A perl whose IV is narrower keeps the 30-bit base, which is exact in an
# NV there — narrower odds, never a wrong number.
sub _unit_cell_base {
  my ($self, $src) = @_;
  return 0 if $self->_program_unit;
  require Digest::MD5;
  my $bytes = $src;
  utf8::encode($bytes) if utf8::is_utf8($bytes);
  my $md5 = Digest::MD5::md5_hex($bytes);
  if (~0 > 0xFFFFFFFF) {
    my $n = (hex(substr($md5, 0, 6)) << 28) | hex(substr($md5, 6, 7));
    return 1000 * (1 + $n);
  }
  my $n = hex(substr($md5, 0, 8)) % 1_000_000_000;
  return 1000 * (1 + $n);
}

# PCL_FILECELL_LOG=PATH: append one line per promotion DECISION about an
# identity-eligible file lexical (#2633's measurement) — a FILE, never stderr
# (a sweep child's stderr is part of what it is compared on); env-gated, never
# on by default.
sub _filecell_note {
  my ($self, $site, $canon, $what) = @_;
  my $log = $ENV{PCL_FILECELL_LOG} or return;
  my $kind = $self->eval_mode ? 'eval' : $self->_program_unit ? 'program' : 'module';
  my $src = $self->has_filename ? $self->filename : '-';
  open my $fh, '>>', $log or return;
  print $fh join("\t", $kind, $site, $canon, $what, $src), "\n";
  close $fh;
  return;
}

# D7 (extended): a PExpr parse mutates shared PPI state in TWO ways — token
# CONTENT (the fat-comma `=>` → `,` rewrite) and ad-hoc parse-state keys
# stored on the PPI elements themselves.  `_bareword_string` is the toxic
# one: it means "this word was UNKNOWN at parse time, emit it as a string",
# so an analysis parse that runs BEFORE a `use constant`/sub registration
# poisons the later real parse (found via split.t: `my $w = nought;` after
# `use constant nought => 0;` emitted `(pl-"nought")`).  Snapshot both;
# restore puts back the exact prior state, deleting keys that did not exist.
# Used by _lower_expr's native attempt AND VarAnnotator's analysis parses.
our @PPI_ADHOC_KEYS = qw(_bareword_string _bareword_runtime
                         _has_match_context _pcl_decl_list
                         _pcl_dyn_loop_exit
                         _core_qualified);

sub _ppi_state_snapshot {
  my @parts = grep { ref $_ } @_;
  my @elems = map { $_->isa('PPI::Node') ? ($_, @{ $_->find(sub { 1 }) || [] }) : $_ }
              @parts;
  return [ map {
    my $el = $_;
    [ $el,
      $el->isa('PPI::Node') ? undef : $el->content,
      { map { exists $el->{$_} ? ($_ => $el->{$_}) : () } @PPI_ADHOC_KEYS } ]
  } @elems ];
}

sub _ppi_state_restore {
  my ($snap) = @_;
  for my $s (@$snap) {
    my ($el, $content, $keys) = @$s;
    $el->set_content($content) if defined $content;
    for my $k (@PPI_ADHOC_KEYS) {
      if (exists $keys->{$k}) { $el->{$k} = $keys->{$k} }
      else                    { delete $el->{$k} }
    }
  }
}

# The unit's source, read for the parse: decoded from UTF-8 when DECODE says
# so, perl's line-reader reading of CR LF for a source FILE (an eval STRING
# keeps its CRs, docs/ppi-upstream-bugs.md §65), the literal pre-pass, the
# PPI parse.  Returns (the pre-processed source, the document).  parse() reads
# a unit twice when a module's import turns utf8 on for it (#6638).
sub _read_unit {
  my ($self, $decode, $parse_opt) = @_;
  my $text = Pl::Parser::_maybe_decode_utf8($self->_source, $decode);
  $text = Pl::Parser::_file_line_endings($text) if !$self->eval_mode;
  my $src = Pl::Parser::_preprocess_source($text);
  $self->{_unit_cell_base} = $self->_unit_cell_base($src);   # #2633
  my $doc = $self->fallback_parser->_ppi_parse($src, @$parse_opt)
    or die "PCL: cannot parse " . ($self->has_filename ? $self->filename : "(inline code)")
           . ": PPI failed to tokenize it\n";
  if ($self->eval_mode) {
    # An eval text whose here-doc ends its lines with a lone CR: perl's eval
    # reads that CR as a line end inside the here-doc, PPI's LF lines cannot,
    # so the text takes the normalised reading it had before §65 (#4902).
    $doc = $self->fallback_parser->_ppi_parse(Pl::Parser::_normalised_line_endings($src), @$parse_opt) || $doc
      if Pl::Parser::_lone_cr_heredoc_unterminated($doc, $src);
    Pl::Parser::_eval_heredoc_line_endings($doc);
  }
  return ($src, $doc);
}

# #6638: a `use MODULE` whose import turns the utf8 pragma on for its caller
# (module_import_effects: `require utf8; utf8->import`, directly or through a
# no-argument delegate -- Test2::V0) makes the unit's source UTF-8 as a
# `use utf8` there does (whole-file: not-supported.md, the caveat "use utf8 is
# whole-file").  Returns the unit read DECODED when one does, else the empty
# list.  $DOC is the undecoded read, undef when PPI could not tokenize the
# octets (a UTF-8 identifier, `my $café`): the question is then asked of the
# decoded read (a `use` statement is ASCII either way).  The module walks it
# needs are the ones the include pre-merge does anyway (memoised), after the
# same `use lib` seeding.
sub _utf8_import_reread {
  my ($self, $doc, $parse_opt) = @_;
  my @dec;
  if (!$doc) {
    @dec = eval { $self->_read_unit(1, $parse_opt) } or return;
    $doc = $dec[1];
  }
  $self->_seed_use_lib($doc);
  my $fp = $self->fallback_parser;
  my $on = @{ $fp->_feature_import_sites($doc, 'utf8') } ? 1 : 0;
  # The sites' memo is keyed by the document's ADDRESS: a read thrown away
  # must not answer for a later document allocated at the same address.
  my $kept = @dec ? $on : !$on;
  delete $fp->{_feature_import_sites}{ refaddr $doc } if !$kept;
  return if !$on;
  return @dec ? @dec : $self->_read_unit(1, $parse_opt);
}

# #7444: a `use MODULE` whose import turns on a feature the LEXER needs --
# `try`, `defer`, `class` (module_import_effects: `feature->import('try')`,
# Feature::Compat::Try) -- opens that feature's region as `use feature 'try'`
# there does.  The lexer meets the line before anything can say so: the unit is
# read once, the modules asked (_feature_import_sites), and read again with the
# answer in $Pl::Parser::IMPORTED_FEATURES.  Asked only of a source that holds
# the keyword where a statement could start with it.  Returns the unit read
# again, or the empty list.  (`signatures` has its own reader for these sites,
# Pl::Parser::head_is_signature.)
my %LEXER_FEATURE_HEAD = (
  try   => qr/(?<![\$\@%&\w:>])try\s*[{#]/,
  defer => qr/(?<![\$\@%&\w:>])defer\s*[{#]/,
  class => qr/(?<![\$\@%&\w:>])class\s+[^\W\d]/,
);
sub _lexer_features_reread {
  my ($self, $src, $doc, $decode, $parse_opt) = @_;
  my @ask = grep { $src =~ $LEXER_FEATURE_HEAD{$_} } sort keys %LEXER_FEATURE_HEAD
    or return;
  local $!;   # a failed probe's errno (see _premerge_include_prototypes)
  $self->_seed_use_lib($doc);
  my $fp = $self->fallback_parser;
  my %found;
  for my $feature (@ask) {
    $found{ $_->[3]->module }{$feature} = 'perl'
      for @{ $fp->_feature_import_sites($doc, $feature) };
  }
  return if !%found;
  # The sites' memo is keyed by the address of the read thrown away.
  delete $fp->{_feature_import_sites}{ refaddr $doc };
  $Pl::Parser::IMPORTED_FEATURES = \%found;
  return $self->_read_unit($decode, $parse_opt);
}

# The `use MODULE` statements whose import turns the utf8 pragma on (#6638),
# as pragma_regions_of regions: each runs to the end of its enclosing block,
# like a `use utf8` there; a later `no utf8` region decides after it.
sub _utf8_import_regions {
  my ($self, $doc) = @_;
  return [ map { [ [ $_->[0], $_->[1] ], Pl::Parser::_open_region_end($_->[3]), 1, 1 ] }
           @{ $self->fallback_parser->_feature_import_sites($doc, 'utf8') } ];
}

sub parse {
  my $self = shift;
  # PCL_OPT names are validated HERE, once every module is loaded (a Kind-B
  # pass may register from any of them) — a typo dies with the known list
  # before any parse, instead of surfacing from inside an analysis walk.
  Pl::Passes::check_env();
  # One source per parse: the rename manifest (task #1035) is file-scoped and
  # starts empty, so a `--server` process answering many string evals never
  # carries one file's renames into the next.
  _reset_rename_manifest();
  # #4101: the `use re` hints this unit inherits from its eval SITE (undef
  # for a file) -- re_pragma_at's starting state for the whole compile, every
  # fragment re-parse of the eval text included; `local` so a nested unit's
  # compile starts from its own.
  local $RE_SEED = $self->_eval_re_seed;
  # #5252 (s543k): `postderef_qq` the same way -- the eval text is compiled in
  # its SITE's lexical scope, so its document level answers the site's state
  # (the pseudo-feature _scan_eval_site_features sent); 0 for a file.
  local $Pl::PExpr::StringInterpolation::SITE_POSTDEREF_QQ =
    ($self->eval_mode && grep { $_ eq 'postderef_qq' } @{ $self->eval_features // [] }) ? 1 : 0;
  # #5470 (s543y): the unit's SOURCE regime, for every name scan of its
  # interpolating text (Pl::InterpScan::_idc): ASCII identifiers unless the
  # unit is under `use utf8` -- the ONE answer that also decides the decode
  # below.  A string-eval unit is under it when its text says so OR its SITE
  # does (#5645: perl compiles the text with the site's hints; the
  # pseudo-feature `utf8` _scan_eval_site_features sent).
  my %site = $self->eval_mode ? (map +($_ => 1), @{ $self->eval_features // [] }) : ();
  my $unit_utf8 = (Pl::Parser::_source_says_use_utf8($self->_source // '')
                   || $site{utf8}) ? 1 : 0;
  local $Pl::InterpScan::UTF8_SOURCE = $unit_utf8;
  # #5860: under the site's `unicode_eval` (every `use v5.16`+ bundle) perl
  # reads the text as CHARACTERS and ignores the utf8 hint, the site's and the
  # text's own (LEX_IGNORE_UTF8_HINTS): a text of octets stays octets.  The
  # name regime above stays the unit's -- a character text (a literal of a
  # use-utf8 file) has Unicode names whatever the hints.
  my $unit_decode = ($unit_utf8 && !$site{unicode_eval}) ? 1 : 0;
  # #2610: the detector table, emitted for every program and module unit
  # (never a string eval's) since s514d -- see _detect_table_form.
  $self->environment->{detect_calls} = {} if !$self->eval_mode;
  # (The PCL_V1_FILES bisect hook lived here — it forced named files through
  # the whole-file v1 fallback to isolate a diverging module, task #80.  Both
  # it and the fallback were removed at E4.1 step 2, #242: with one pipeline
  # there is nothing to bisect against.)
  # Route through v1's _ppi_parse so the shared PPI-bug workarounds apply (a
  # bare PPI::Document->new skipped them).
  # NAME THE FILE (§5a.4, E4.1 step 2).  Before the flip a PPI failure landed
  # in v1, where `--lenient-ppi` truncated the source at the unparseable line
  # and the run continued on a silently-shortened program.  There is no
  # lenient mode on this pipeline, so the failure has to say WHICH file — an
  # unattributed "PPI parse failed" in a sweep of 100 files is not a report.
  my @parse_opt = ($self->_eval_feature_seed,
                   ($self->eval_mode
                     ? (in_eval => { map +($_ => 1), @{ $self->eval_features // [] } })
                     : ()));
  my ($src, $doc) = eval { $self->_read_unit($unit_decode, \@parse_opt) };
  my $read_err = $@;
  # #6638: a `use MODULE` whose import turns utf8 on (_utf8_import_reread).
  # Asked only of a source with a high byte: decoding ASCII changes nothing.
  if (!$unit_utf8 && !$site{unicode_eval} && ($self->_source // '') =~ /[\x80-\xff]/) {
    my @dec = $self->_utf8_import_reread($doc, \@parse_opt);
    if (@dec) {
      ($src, $doc) = @dec;
      $unit_utf8 = $unit_decode = 1;
      $Pl::InterpScan::UTF8_SOURCE = 1;
    }
  }
  die $read_err if !$doc;
  local $Pl::Parser::IMPORTED_FEATURES = {};
  if (my @again = $self->_lexer_features_reread($src, $doc, $unit_decode, \@parse_opt)) {
    ($src, $doc) = @again;
  }

  # #2870: the prototypes visible at the eval SITE, before anything asks.
  $self->_register_eval_protos if $self->eval_mode;

  # #1494 (s543y): the `use charnames` options of this unit, for every
  # `\N{NAME}` its literals hold (Pl::ExprToCL::charname_string).
  local $Pl::ExprToCL::CHARNAMES = Pl::ExprToCL::charnames_options($doc);

  # B-regime flag (docs/raw-numeric-verdict.md §flag): a `use overload` in
  # THIS file means blessed values with per-use conversion handlers can flow
  # into scalars, so the scan-licensed freeze verdicts (raw-numeric/-string)
  # are disabled file-wide.  Overloaded objects arriving from OTHER files
  # (modules, string eval) are caught at runtime by the strict write
  # coercers — the designed backstop, loud die instead of silent corruption.
  $self->{_overload_in_file} = 1 if $src =~ /\buse\s+overload\b/;
  # A TIED HASH's methods receive the key AS GIVEN -- a reference stays a
  # reference (Tie::RefHash), undef stays undef -- so a key variable frozen to
  # a string (the 'strkey' B-regime use) would hand STORE/FETCH the wrong
  # thing.  A file that ties a hash BY NAME (`tie %h`, `tie my %h`, `tie %$r`,
  # `tie %{…}`) therefore gets no strkey freeze (VarAnnotator, task #155).
  $self->{_tie_hash_in_file} = 1 if $src =~ /\btie\s*\(?\s*(?:my\s+|our\s+)?%/;

  # Declaration decorations — the typed-lexical class word (`my Dog $spot;`)
  # and the attribute list (`my $x : shared = 1;`).  Both sit between the
  # declarator and the rest of the statement, neither survives into the
  # generated code, and both break every downstream decl-shape matcher if
  # left in place.  Strip them here, before any other pass sees the document.
  $self->_strip_decl_decorations($doc);

  # Statement-level `tie my $y, ARGS;` embeds its declaration inside a plain
  # statement, where the lexical facts scan (and so capture promotion) cannot
  # see it — a nested sub capturing $y then gates the file.  Normalize to the
  # equivalent `my $y; tie $y, ARGS;` so $y is an ordinary block-level decl
  # (state.t countfetches).  Statement position only: the two forms are
  # identical there (same decl scope, tie applied to the same variable).
  $doc = $self->_normalize_tie_my($doc);

  # `${;EXPR}` / `*{;EXPR}` — perl's brace-is-a-BLOCK disambiguator leaves an
  # empty statement PPI keeps and the walker had no case for; see
  # _normalize_null_statements.
  $doc = $self->_normalize_null_statements($doc);

  # THE N-AT-A-TIME FOREACH (`for my ($q, $r) (LIST)`, perl 5.36) is lowered by
  # a DESUGAR into a `while` over element references (_desugar_nary_foreach):
  # not a PPI repair -- PCL's PPI builds the compound since group U
  # (docs/ppi-upstream-bugs.md §10) -- but a document rewrite, because its
  # setup declarations scope to the end of the enclosing block and every
  # document-level analysis below (the binder, VarAnnotator, the file-scope
  # declaration hoist) must see them.  It runs before the refaliasing foreach
  # repair, whose loop-head test must not meet the `\my $q = …` it emits.
  $doc = $self->_desugar_nary_foreach($doc);

  # PPI LEXER BUG: a `for` whose loop variable is a \-cast (refaliasing) or a
  # non-scalar swallows the rest of the file — see _repair_alias_foreach.
  $doc = $self->_repair_alias_foreach($doc);

  # THE REPAIRS BELOW ASK "IS THIS BAREWORD A TERM", AND PERL ANSWERS THAT FROM
  # THE WHOLE COMPILE-TIME ENVIRONMENT — including a `()`-prototype sub that
  # arrived through a `use` (#484).  `_word_is_declared_term` reads the shared
  # Environment's prototype table for exactly that, so the table has to be
  # FILLED before the repairs run: with the pre-merge left where it was (below,
  # after the whole repair block), every imported name answered "not a term",
  # and `use Math::Trig; my $q = pi / 2 + pi / 4;` was repaired into
  # `pi m/ 2 + pi /` and dropped whole.
  #
  # It runs TWICE, and both runs are needed.  This one walks an UNREPAIRED
  # document, so a `use` that a PPI mis-lex has swallowed into a mangled
  # statement is invisible here; the second run (after the repairs, where it
  # always was) sees the reparsed document and catches it.  Running it twice is
  # free: `_extract_module_prototypes` memoizes by module name in a `state`
  # cache, `add_prototype` is idempotent, and the `use lib` seeding below skips
  # a path already on the list.
  $self->_premerge_include_prototypes($doc);

  # PPI LEXER BUGS in the OPERATOR-vs-TERM decision, each of which eats a whole
  # statement: `)*name` lexed as a glob (#354; PCL's PPI fixes it, s527a/s527b,
  # and its repair is deleted), `)-name` lexed as a negative
  # bareword (#457), `/PATTERN/` after a paren-less call lexed as division
  # (#351), and a call to a sub named `x` after a list operator lexed as the
  # repetition operator (#361).  All four are repaired on the raw token stream
  # with perl's own rule — the token before must not END A TERM — see
  # _repair_word_match, _repair_word_x_call (the `)-name` repair, §25, was
  # deleted in s527b: PCL's PPI ends the term itself).
  # FIRST of the block, because it is the one whose damage is UNBOUNDED: a glob
  # pattern in term position derails into a Regexp that can swallow the rest of
  # the FILE, so every repair below would otherwise be reading garbage tokens —
  # see _repair_glob_pattern_cascade (task #563).
  $doc = $self->_repair_glob_pattern_cascade($doc);
  # SECOND, and for the SAME reason (task #931): the `WORD /` derail is the
  # other unbounded one.  PPI scans to the closing `/`, then reads the next `/`
  # as the start of another match and swallows every statement between them, so
  # what the repairs below see there is not perl at all — it is PATTERN TEXT
  # tokenized as code.  Left later in the block, `_repair_glob_multiply` (deleted s527b) met the
  # `*b` of `ok /a*b?c*/` as a GLOB (a Regexp ends a term) and rewrote it to
  # `* b` — a space spliced into the middle of a regex, which then matched
  # something else entirely.  A repair whose damage is unbounded must run before
  # the repairs that read the damaged region, never beside them.
  $doc = $self->_repair_word_match($doc);
  # …and the HASH twin of §24's punctuation-named ARRAY: PPI lexes those itself
  # since s527b, except after a DECLARED TERM word, which only PCL knows -- see
  # _repair_punct_hash_name (task #550).
  $doc = $self->_repair_punct_hash_name($doc);
  $doc = $self->_repair_word_x_call($doc);
  $doc = $self->_repair_term_initial_complement($doc);
  # And the CASCADE of §14's readline mis-lex: with `>` read as an operator the
  # following `/` becomes a match and swallows the rest of the statement — see
  # _repair_readline_cascade (task #479).
  $doc = $self->_repair_readline_cascade($doc);


  # `my $x, $y;` / `state $x, $y;` declare `$x` ALONE and evaluate `$y` -- the
  # statements `my $x; $y;` -- split here so the state prepass and the span /
  # capture / binder passes see the plain declaration they place (#5505).
  $self->_split_my_comma_tail($doc);

  # `state` outside the classic subset (scalar statement-decl in a named sub)
  # is rewritten at SOURCE level into plain Perl the existing machinery
  # already lowers, then the document is reparsed — see _rewrite_state_prepass.
  $doc = $self->_rewrite_state_prepass($doc);

  # A named sub with a plain signature is the classic `my (PARAMS) = @_`
  # spelling plus an arity check — normalise it INTO that spelling here, before
  # every name-keyed and scope pass, so all of them see one shape (#2514).
  $self->_normalize_signature_subs($doc);

  # `my ($s, $i) = ("", 0);` with an all-LITERAL right side is the same two
  # declarations written apart — split it here so every later pass (the
  # VarAnnotator verdicts above all) sees the per-variable shape (#2114).
  $self->_split_literal_list_decls($doc);

  # A `local` TERM that is not the first term of its statement (#3370): the
  # void comma list splits, a first-evaluated term hoists, the rest refuse.
  $self->_lower_local_terms($doc);

  # A module whose import installs CONSTANT handlers (`use bigint`: perl's
  # tokenizer hands every numeric literal in the `use`'s scope to the
  # handler) -- each literal in that scope becomes the handler CALL here,
  # before any pass sees a number (#2874).
  $self->_apply_constant_handlers($doc);

  # `my sub NAME {…}` / `state sub NAME {…}` are LEXICALS, but every named sub
  # compiles to a PACKAGE sub — so two same-named lexical subs in different
  # scopes clobbered each other and every reference resolved to the LAST one,
  # silently (#337).  Give each declaration a scope-unique name and rewrite
  # the uses its region owns, the way the _rename_* family does for `my $x`.
  # Runs BEFORE every name-keyed pass below (prototype registry, term scan,
  # sub_info, hoisting), so all of them see one consistent set of names.
  $self->_rename_lexical_subs($doc);

  # Cross-file prototypes must be in the shared Environment BEFORE any
  # expression parses: v2 lowers named subs ahead of the statement stream and
  # pre-parses the stream through VarAnnotator, both of which run before the
  # use/require statement FALLBACKS through which v1 learns prototypes.  A
  # `sub is ($$@)` from a required test.pl otherwise never imposes scalar
  # context inside v2-lowered code (`is($be, reverse($le))` list-reversed —
  # pack.t s289).  Mirror v1's two extraction sites up front; extraction is
  # memoized and add_prototype idempotent, so the later statement-fallback
  # re-merge is harmless.
  #
  # SECOND RUN (#484): the first is above, before the token repairs, because
  # they ask whether a bareword is a TERM and an imported `()` sub is one.
  # This one stays because it is the only one that sees the document the
  # repairs (and the state pre-pass) reparsed.
  $self->_premerge_include_prototypes($doc);

  # `use strict` must be visible BEFORE the ahead-of-stream parses for the
  # same reason as the prototypes above: PExpr's bareword disambiguation is
  # gated on the strict_subs pragma (an unknown bareword after a binary
  # operator is a FUNCALL under strict, a string without it — PExpr.pm
  # ~3590), and v1 learns the pragma from the `use strict` statement before
  # it reaches any sub body.  v2's named-sub lowering and VarAnnotator
  # pre-parse run first — without this, Moo::_Utils's
  # `$module =~ _module_name_rx` (a glob-installed constant sub) parsed as
  # the literal string "_module_name_rx" and _load_module croaked on every
  # class name (task #80).  The annotator parse also STAMPS
  # _bareword_string on the shared PPI token, so the mis-decision would
  # survive into the real parse even after the statement fallback sets the
  # pragma (the s276 stale-stamp family).  Published as source-location REGIONS
  # and read at each word (PExpr::_strict_subs_here, #6621), the strict-refs
  # shape below; the document key is that one's.
  $self->fallback_parser->lex_home->{_strict_subs_regions} =
    Pl::Parser::strict_subs_regions_of($doc);
  $self->fallback_parser->lex_home->{_strict_refs_doc} = refaddr($doc);

  # The constant-sub idiom `*NAME = sub () { ... }` (BEGIN-glob-installed,
  # Moo::_Utils's _module_name_rx/_CAN_SUBNAME family) gives NAME an empty
  # prototype perl KNOWS at parse time via the live stash.  Register it up
  # front so PExpr treats the bareword as a zero-arg call everywhere —
  # without it `_cnum + 1` swallowed the operand (`_cnum(+1)`) and
  # `X =~ _cnst ? ...` strung the bareword (E4.0 fuzzer, axis 19/22).
  $self->_premerge_glob_const_prototypes($doc);

  # …and so must the file's OWN `use constant` names, for the same reason
  # (task #711): a sub body is lowered before the include statement that
  # declares them, and an unregistered constant name parses as a LIST
  # OPERATOR that swallows the rest of the expression.
  $self->_premerge_use_constant_prototypes($doc);

  # `use subs LIST` must be visible before the ahead-of-stream parses for the
  # same reason as the two above: a named sub's BODY is lowered before the
  # in-stream `use` statement is reached, so recording the override when the
  # include statement processes made `sub f { `cmd` }` in an overriding
  # package silently run the shell while the same backtick at the package's
  # top level called the sub (task #703, probed).
  $self->_premerge_builtin_overrides($doc);

  # `use open`'s LAYERS, as source-location spans, for the same reason and by
  # the same clock (task #1222): the pragma is LEXICAL and a named sub's body
  # is lowered before the in-stream include statement is reached, so the spans
  # have to exist before any lowering.  Published through the seam parser's
  # lex_home, which is how _eval_site_features already reaches ExprToCL.
  $self->fallback_parser->lex_home->{_open_regions} =
    Pl::Parser::open_regions_of($doc);

  # `strict 'refs'`, as source-location spans, by the same clock and through
  # the same seam (task #2103): ExprToCL asks it at each dereference site.
  # The DOCUMENT is published beside it so a site can tell a token of THIS
  # document from a fragment re-parse's (an interpolated string), whose
  # locations are the fragment's own — such a site asks the statement answer
  # published per statement below.
  $self->fallback_parser->lex_home->{_strict_refs_regions} =
    Pl::Parser::strict_refs_regions_of($doc);
  # A string eval compiled at a strict-refs site INHERITS it (perl): an
  # explicit region over the whole eval text, which the text's own
  # `no strict` statements still override (they start later).
  unshift @{ $self->fallback_parser->lex_home->{_strict_refs_regions} },
    [[0, 0], [1e9, 1e9], 1, 1]
    if grep { $_ eq 'strict_refs' } @{ $self->eval_features // [] };
  # `unicode_strings` (task #2092), same clock, same seam, same document
  # key: ExprToCL asks it at each case-mapping site.  A string eval compiled
  # at a unicode_strings site inherits it (perl), as strict refs does above.
  $self->fallback_parser->lex_home->{_unicode_strings_regions} =
    Pl::Parser::unicode_strings_regions_of($doc);
  unshift @{ $self->fallback_parser->lex_home->{_unicode_strings_regions} },
    [[0, 0], [1e9, 1e9], 1, 1]
    if grep { $_ eq 'unicode_strings' } @{ $self->eval_features // [] };
  # `use integer` (task #3781), same clock, same seam, same document key:
  # ExprToCL asks it at each integer-family operator; a string eval compiled
  # at a `use integer` site inherits it.
  $self->fallback_parser->lex_home->{_use_integer_regions} =
    Pl::Parser::integer_regions_of($doc);
  unshift @{ $self->fallback_parser->lex_home->{_use_integer_regions} },
    [[0, 0], [1e9, 1e9], 1, 1]
    if grep { $_ eq 'use_integer' } @{ $self->eval_features // [] };
  # `use bytes` (task #5642), the same shape: ExprToCL asks it at each
  # `length` / `substr` site (their byte twins); an eval text compiled at a
  # `use bytes` site inherits it.  `use bytes ()` is no region (no import).
  $self->fallback_parser->lex_home->{_use_bytes_regions} =
    Pl::Parser::pragma_regions_of($doc, 'bytes');
  unshift @{ $self->fallback_parser->lex_home->{_use_bytes_regions} },
    [[0, 0], [1e9, 1e9], 1, 1]
    if grep { $_ eq 'use_bytes' } @{ $self->eval_features // [] };
  # The regions of a keyword's FEATURE (#4603: `say` / `fc` / `isa` /
  # `evalbytes` are keywords only where it is in force), by the same clock and
  # document key, computed on first ask: a gated-keyword call site is rare.
  {
    my (%regions_of, $fdoc);
    $fdoc = $doc;     # THIS document, the one _strict_refs_doc names
    $self->fallback_parser->lex_home->{_feature_regions} =
      sub { $regions_of{ $_[0] } //= Pl::Parser::feature_regions_of($fdoc, $_[0]) };
  }

  # `goto LABEL` cannot leave the enclosing subroutine in Perl (and a sort
  # comparator counts: "Can't goto out of a pseudo block") — when no such
  # label exists inside that barrier, the goto is a GUARANTEED runtime error
  # ("Can't find label LABEL").  Rewrite it to the equivalent `die` up front,
  # so every lowering path (named-sub body, anon sub, sort block, seam)
  # consumes plain Perl and the standalone-label pass never mistakes it for
  # a genuine forward goto (sort.t lines 809/813; v1 emits a naked (go :tag)
  # here that only survives because the calls sit under eval).
  $self->_rewrite_unreachable_gotos($doc);
  $self->_classify_nested_gotos($doc);       # #1747
  # THE BINDER (s525q dual-run; PRODUCTION since s533b): built ONCE here,
  # before any requalify / rename pass, so it sees the names the source wrote.
  # The block-package requalifier asks it (_requalify_home), and so do the
  # capture gate, the promoter and the nested-sub hoist (_binder_captures_name,
  # s533d), and so do the span pass, the flatten refusal and every rename
  # pass's shadow test (_span_facts, _refers_to_decl, s535a;
  # docs/binder-dual-run-s525.md §6).
  require Pl::Binder;
  $self->{_binder} = Pl::Binder::build_for($self, $doc);

  # #364: which features each string-eval site inherits.  Computed here, once,
  # while the document is whole; _lower_stmt publishes the answer for the
  # statement it is lowering and ExprToCL puts it in the (p-eval …) call.
  # After the binder (s543h): the `our` aliases a site sees are its answer.
  @{$self}{qw(_eval_features_by_stmt _eval_words_by_stmt _eval_words)} =
    _scan_eval_site_features($doc, $self->{_binder},
                             $self->eval_mode ? $self->eval_features : undef,
                             sub { $self->_utf8_import_regions($doc) });

  # #3080: the QUALIFIED spellings the SOURCE wrote, read before the two
  # requalify passes below write qualified tokens of their own (those are this
  # compiler's spelling of a bare name, not a package global the source named).
  $self->_scan_pkg_global_spellings([{ stmts => [ $doc->schildren ] }]);

  # #63/t183: `our @a` declared inside a block AFTER an in-block `package`
  # statement stays aliased to the DECLARING package's variable until the
  # block ends — including across a later `package` switch in the same
  # block.  The emission resolves bare names by the current section package,
  # so uses in the switched region would silently read the WRONG package's
  # variable.  Requalify them to the declaring package's spelling up front.
  $self->_requalify_block_our_after_pkg_switch($doc);

  # (#239) …and the same block's UNDECLARED globals: a `package X;` inside a
  # block re-homes every bare name for the rest of that block, which a
  # nested `(in-package :X)` cannot express because the CL reader has
  # already interned those symbols.  Requalify them too — AFTER the `our`
  # pass, whose output this one reads as "already qualified".
  $self->_requalify_block_globals_after_pkg_switch($doc);

  # #2557 / #2091: an eval text's package variables homed outside the eval's
  # package -- `our` aliases (the caller's and its own), a leading region's
  # globals -- spelled there; after the block passes, whose output is
  # "already qualified" here.
  $self->_requalify_eval_text($doc) if $self->eval_mode;

  # (s300d) The s295c "bare fork pipe-open with die-on-failure" gate is gone:
  # %p-open-fork-pipe now implements the 2-arg `open FH, "|-"` / "-|" fork
  # forms (plus command pipes and ">&" dup-opens) in the runtime, so the
  # die-on-failure idiom no longer fires and the load-abort blast radius the
  # gate protected against cannot be reached.

  # String eval (`eval EXPR`) captures enclosing my-lexicals (session-250
  # mechanism).  W3: it lowers through the ordinary expression fallback seam —
  # v1's gen_funcall emits (p-eval STR (list (cons "$x" $x) …)) reading the
  # SCOPED _let_bound_vars, so the capture alist reflects the call site's live
  # scope.  The VarAnnotator's region-wide $has_eval keeps every captured var
  # boxed (do not narrow it).  No gate here anymore.
  # (`CORE::my`/`CORE::our`/`CORE::state`/`CORE::local` are normalised to the
  # bare declarator in Pl::Parser::_preprocess_source, before PPI parses — a
  # token rename here is too late, PPI already mis-structures the for-head.)
  # (state decls outside the classic named-sub statement subset were rewritten
  # away by _rewrite_state_prepass above; _rename_state_vars owns the rest.)
  # (Bare `$#` magic + subscript — `$#[0]` on the oddly-named `@#` array —
  # lowers as element access; `@#` is forward-declared by the %punct bucket
  # in _forward_global_decls.  E4.1 M3, s353: the v1 gate that used to sit
  # here is gone.  `$#array` is a distinct ArrayIndex token, never affected.)
  # E3 eval-mode: the segment package is the CALL SITE's package, so
  # __PACKAGE__ (and bare sub/global resolution) inside the eval string
  # matches the caller.
  my $root_pkg = $self->eval_mode ? ($self->eval_pkg // 'main') : 'main';
  $self->environment->package_stack([$root_pkg]);
  $self->environment->state_var_renames({});
  $self->{_referenced_pkgs} = {};
  # The forward-declaration exclusion set is PER SECTION (_seg_lex, reset in
  # the segment loop, accumulated by _reg_lex, never shrinks within its
  # section): a section must not defvar a name it let-binds itself (a defvar
  # proclaims the symbol special and poisons the section's own `let`s), but a
  # name let-bound only in some OTHER section must still get this section's
  # defvar when used as a package global here (sort.t @a — see the segment
  # loop comment).  Formerly a file-wide pkg-keyed accumulator (_all_lex);
  # the per-package keying (join.t: a main `my $t` must not suppress an
  # `X::$t` defvar) is subsumed — a section has exactly one package.  This is
  # deliberately separate from the now-SCOPED _let_bound_vars, which must
  # reflect the call site's live scope so the string-eval capture alist
  # (_eval_lexical_alist) doesn't list a closed sibling scope's name.
  $self->{_if_ret_counter} = 0;   # unique --pcl-if-ret--N per tail bare-if

  # ---- Split the top level into PACKAGE SEGMENTS at statement-form
  # `package Foo;`.  v2 mirrors v1's section model: each segment becomes its
  # own output section whose (in-package …) preamble puts the READER in the
  # right CL package — an in-package nested inside a form is a no-op for the
  # rest of that already-read form, so the switch must happen between
  # top-level forms.  A `package` nested deeper than the positions handled
  # here dies in _lower_stmt (whole-file v1 fallback).
  $self->{_unit_doc} = $doc;   # the gate's split-candidate scan (#6154 face 1b)
  my @segments = ({ pkg => $root_pkg, stmts => [], reopen => 0 });
  my $cur_pkg = 'main';
  my %opened  = (main => 1);   # packages whose full preamble was already emitted
  # T-A1 block extents: segments born from a flattened bare block carry
  # `blk => ID`.  A my-lexical declared in a blk-tagged segment is live only
  # while later segments carry the SAME blk (its Perl scope ends at the
  # block) — the spanning check/rename passes use this to (a) not flag names
  # that merely recur after the block, (b) stop the qualified rewrite at the
  # block end.  Flattened-block segment runs are contiguous by construction.
  my $cur_blk;
  my $blk_counter = 0;
  # One consumer for `package` statements, shared by the top level and the
  # T-A1 bare-block flattening below (both forms, identical semantics).
  my $consume_pkg = sub {
    my ($child) = @_;
    return 0 unless $child->isa('PPI::Statement::Package');
    # `class NAME …` (PPI §53) is a Package statement PCL does not lower: it
    # stays an ordinary statement, refused whole at _lower_block_1.
    return 0 if $self->fallback_parser->feature_statement_refusal($child);
    my ($block) = grep { $_->isa('PPI::Structure::Block') } $child->schildren;
    my $pkg = $child->namespace // 'main';
    my $version = eval { $child->version };
    # PPI quirk (see v1 _emit_package_version): ->version returns the BLOCK
    # text for an unversioned block form — accept only real version literals.
    undef $version unless defined $version && $version =~ /^v?\d+(?:[._]\d+)*$/;
    if ($block) {
      # Block form `package Foo { … }`: a section for Foo, then a short-form
      # RETURN section that puts the reader back in the enclosing package
      # (which already has its own section — hence reopen).
      push @segments, { pkg => $pkg, stmts => [$block->schildren],
                        reopen => ($opened{$pkg}++ ? 1 : 0), version => $version,
                        blockform => 1, blk => $cur_blk, pkg_stmt => $child };
      push @segments, { pkg => $cur_pkg, stmts => [], reopen => 1, blk => $cur_blk };
      return 1;                             # $cur_pkg unchanged
    }
    push @segments, { pkg => $pkg, stmts => [],
                      reopen => ($opened{$pkg}++ ? 1 : 0), version => $version,
                      blk => $cur_blk, pkg_stmt => $child };
    $cur_pkg = $pkg;
    return 1;
  };
  for my $child ($doc->schildren) {
    next if $consume_pkg->($child);
    # T-A1: a top-level bare block with direct-child `package` statements —
    # the helper-class idiom `{ package Foo; sub new {…} … }`.  Flatten its
    # children into the segment stream so the normal machinery applies; then
    # restore the enclosing package (statement-form `package` inside a block
    # is block-scoped).  Lexical safety: flattening runs BEFORE the rename
    # passes, so a `my` spanning the intra-block segments is renamed (W10
    # subset) or dies → v1, exactly like a file lexical — and the blk tags
    # bound both the check and the rewrite to the block's extent.
    #
    # DEFAULT ON since s278b (was gated behind PCL_V2_PKGBLOCK until the
    # join.t miscompile — an X::$t forward-defvar wrongly suppressed by a
    # main-package `let` of the same bare name — was fixed via the
    # package-aware (now per-section _seg_lex) exclusion).  Full-sweep parity vs v1 on all 18
    # package-in-block files, and corpus-wide (identical fully-passing set).
    my $inner = $self->_flattenable_pkg_block($child);
    # Flatten refusal (s296): a my/state decl at the BLOCK's own statement
    # level (incl. embedded ones like `tie my $y, …`) that shadows a file
    # lexical declared BEFORE the block, still used after it, would become a
    # segment-top-level re-decl under flattening (state.t: file `my (…, $y,
    # …)` + `tie my $y` inside the countfetches block).  Lower the block IN
    # PLACE instead (D1-lite nested-package path), which keeps every
    # lexical's scope intact by construction.  The binder decides (1c port 3).
    undef $inner if $inner && $self->_pkgblock_shadows_file_lexical($child);
    if ($inner) {
      my $outer_pkg = $cur_pkg;
      $cur_blk = ++$blk_counter;
      # The block's leading statements (before its first `package`) get their
      # own blk-tagged segment so their `my`s die at the block end too.
      push @segments, { pkg => $outer_pkg, stmts => [], reopen => 1, blk => $cur_blk };
      for my $c (@$inner) {
        next if $consume_pkg->($c);
        push @{ $segments[-1]{stmts} }, $c;
      }
      $cur_blk = undef;
      # Restore segment: plain enclosing scope (no blk).
      push @segments, { pkg => $outer_pkg, stmts => [], reopen => 1 };
      $cur_pkg = $outer_pkg;
      next;
    }
    push @{ $segments[-1]{stmts} }, $child;
  }
  $self->{_file_lex_counter} = $self->{_unit_cell_base} // 0;   # #2633: unit-unique
  $self->{_file_lex_renamed} = {};
  $self->{_fresh_cell} = {};                                     # #2644: _fresh_cell_kind
  # M-F: renamed-cell declarations emit a p-alias-eval-cell only when the
  # file contains a string eval somewhere — the alias can only be observed
  # through an eval in THIS file (lexicals never cross files), and skipping
  # the inert call keeps eval-free files byte-identical.  Non-eval uses of
  # the word (`->eval`, `eval =>`, hash keys) over-fire harmlessly.
  # _str_eval_in_named_sub is the same scan's second question (#296-B1): a
  # string eval inside a NAMED sub can only reach a file lexical through the
  # promotion-to-cell path, because the sub is hoisted out of the file-level
  # `let` that the eval-site capture alist is built from.
  # THE per-sub half is the SAME scan (task #1035 step 3, `:string-eval` on
  # p-sub): `_inside_named_sub` already walks to the enclosing named sub, so it
  # answers WHICH one and the record costs one hash store.  The `last` early-out
  # it used to have would have made the per-sub answer depend on which eval the
  # walk met first, which is not an answer at all.
  $self->{_file_has_str_eval} = 0;
  $self->{_str_eval_in_named_sub} = 0;
  $self->{_sub_str_eval} = {};
  for my $w (@{ $doc->find(sub { Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] }) {
    my $nx = $w->snext_sibling;
    next if $nx && $nx->isa('PPI::Structure::Block');
    $self->{_file_has_str_eval} = 1;
    next unless my $insub = _inside_named_sub($w);
    $self->{_str_eval_in_named_sub} = 1;
    $self->{_sub_str_eval}{ refaddr($insub) } = 1;
  }

  # The set rides on the ENVIRONMENT because BOTH loop-lowering seams need it:
  # this file's compound loops and Pl::Parser's `for`/`while` modifiers.
  $self->environment->dyn_exit_subs(_mark_dynamic_loop_exits($doc));

  # W10: a file lexical declared in one segment and used in a later one spans
  # a package boundary.  v1 has an OPEN BUG here (it defvars the name under
  # the declaring package; the later segment reads Pkg::$name → unbound), so
  # gating to v1 crashes at runtime.  When the W5 subset holds, rewrite the
  # lexical to a fresh package-level cell instead: unqualified $x__file__N in
  # the declaring segment (defvar'd box via _file_lex_renamed), and the
  # package-qualified $Pkg::x__file__N in later segments.  Must run BEFORE
  # _check_my_spanning (renamed names no longer span) and before the W5 pass
  # (which skips already-renamed names).
  # E3: an eval string that switches package at top level would need the full
  # multi-section assembly (head/body split across in-package switches) — the
  # per-eval v1 retry owns that shape until it proves common.
  #
  # s342g (task #226) narrowed WHY, so the next attempt starts from facts:
  # 23 of the family's 24 measured events are ONE LEADING `package X;` and no
  # further switch, i.e. an EMPTY first segment plus X's — not a real
  # multi-section assembly.  Dropping the empty head makes it a single segment
  # and the assembler accepts it, but the result is SILENTLY WRONG: the body's
  # `sub f` still emits as `pl-f` (read in :pcl) while the caller looks up
  # `X::pl-f`.  The missing piece is making the section's symbols resolve in X.
  # `(in-package |X|)` only works when the body is at top level — with free
  # variables it sits inside the thunk's lambda, where a reader-level switch
  # cannot reach.  The reuse path is the OTHER mechanism, already built for
  # nested packages by E1.5/D1-lite: emit the symbols QUALIFIED (see
  # _lower_our_decl's "Inside a nested-`package X;` region … qualify it").
  #
  # s346 (#226, RULED s345 §2): the fix is to STOP CONSUMING the leading
  # `package X;` at segment level and hand it to the D1-lite nested-package
  # path in _lower_block instead.  That path pushes X onto the Environment for
  # the remainder of the block while the SECTION package (cur_pkg) stays the
  # eval's root — which is exactly the `current ne cur_pkg` condition the
  # QUALIFIED emission keys on (_sub_name_for_emission, _lower_our_decl's
  # qualify branch), so every symbol the region defines is spelled `X::…` and
  # resolves where the caller looks.  No new mechanism, and file mode is
  # untouched (there a top-level `package X;` still opens its own section,
  # whose in-package does the same job at read time).
  # The segment-level sub extraction must be skipped for such a segment
  # (eval_pkg_region): it runs BEFORE lowering, so it would name the subs
  # unqualified — leaving them in the statement stream lets _lower_block's
  # nested-sub hoist name them through _sub_name_for_emission.
  #
  # NOTHING IS REFUSED HERE ANY MORE (#240 step 2, RULED s349 §2c).  Two
  # shapes used to keep the v1 retry, and both were the SAME bug seen from
  # two sides: an unqualified name inside the region resolved in the CALLER's
  # package.  `_lower_our_decl`'s qualify branch writes `F1::$Z` while the
  # read emits a bare `$Z` that eval mode's free-var scan bound to the
  # caller's container (`eval 'package F1; our $Z = 5; $Z * 2'` → 0, perl
  # 10); and a symbolic deref (`${$n}`) interned its runtime name in
  # `*package*`, the caller again.  p-eval-thunk now binds `*package*` to the
  # region package around the free-name resolution and the body, so both
  # spellings — and the wider hole the s348 gate could not cover at all
  # (`eval 'package F2; $Zz = 5; 1'` setting `$main::Zz`) — resolve in X.
  # E4.1 M1 (s353): the collapse also accepts LEADING statements that pass
  # the `_eval_safe_leading_stmts` whitelist.  Verified live: Moo's
  # Sub::Quote population lowers natively (moo-01.t 15/15, gate audit
  # events 15 → 0), and the faithful write-through probe (capture value =
  # \$lexical holding a ref, `$$q = …` inside the region) round-trips.
  # A LITERAL `\\$x` ref-of-ref capture still mis-derefs — but identically
  # under the v1 fallback (pre-existing, the #163 referent-kind-tag
  # residue; probed at HEAD in file mode too), so this arm changes nothing
  # for that shape.
  # A VERSION IS NOT A SECOND SWITCH (task #1587).  `package X VERSION;` is one
  # switch that also sets $VERSION, so it collapses like the plain spelling and
  # the version rides along in `versions` (_seg_versions): the section emission
  # spells the cell `X::$VERSION` instead of the section package's, and puts it
  # at the HEAD of the compile phase, where perl sets it (s437 — a BEGIN in the
  # same region reads it).  Refusing it cost t/op/packagev.t its whole method
  # (109 rows, every one an `eval "package withversion 1.2"` asserting `$@` eq
  # ''), plus t/op/inccode-tie.t and t/uni/opcroak.t.
  if ($self->eval_mode && @segments == 2
      && $self->_eval_safe_leading_stmts($segments[0]{stmts})
      && _seg_is_pkg_switch($segments[1])) {
    $self->{_eval_pkg_stmt} = $segments[1]{pkg_stmt};
    @segments = ({ pkg => $root_pkg, reopen => 0, eval_pkg_region => 1,
                   versions => [ _seg_versions($segments[1]) ],
                   stmts => [ @{ $segments[0]{stmts} },
                              $segments[1]{pkg_stmt}, @{ $segments[1]{stmts} } ] });
  }
  # A BLOCK FORM IS NOT A SWITCH AT ALL (task #1587).  `package X { … }` is
  # self-contained: the code after it is back in the OUTER package (probed —
  # `eval 'package Foo { our $x = 1 } $x'` reads `$main::x`), so PPI's three
  # segments are [leading | X's block | back to the caller's package].  There
  # is nothing to collapse a REGION around, and nothing new to write: the
  # `if ($blk)` arm of _lower_block's Statement::Package branch already emits
  # enter / block body / restore / remainder with exactly that scoping, and it
  # is the arm a nested `package X { … }` takes in file mode.  So hand the
  # Package statement ITSELF back into one region segment, between the leading
  # statements and the ones that followed the block, and let that arm run.
  #
  # `eval_pkg_region` still applies: this loop's sub extraction runs BEFORE
  # lowering and would name a sub unqualified, and after the restore
  # `_sub_name_for_emission` spells a trailing sub unqualified anyway (current
  # eq cur_pkg), so both sides come out right.
  #
  # THE ARM IS KEYED ON THE STRUCTURE, NOT ON A SEGMENT COUNT, because the
  # block form arrives at two lengths and a count-keyed arm would have to be
  # written twice: `eval 'package X { … }'` is THREE segments, and the same
  # thing inside a BARE BLOCK — `eval '{ my $x; package X { … } 1 }'`, which is
  # uni/opcroak.t's and op/inccode.t's shape — is FIVE, because the T-A1
  # flattening adds the block's own leading/restore pair (measured, s484a).
  # What both have in common is the whole rule: EXACTLY ONE package-affecting
  # segment, and it is a BLOCKFORM; no statement-form switch anywhere (two
  # blocks are two blockforms and stay refused, which is what keeps
  # `package A { } package B { }` a multi-switch); and every other segment is
  # the eval's own root package.
  #
  # The two whitelists are the s353 ones and they apply for the same reason:
  # the LEADING statements lose their block scope when a flattened bare block
  # is erased, and the TRAILING ones do too — so a FLATTENED shape keeps the
  # literal-only rule on its tail, while a TOP-LEVEL block form (nothing
  # erased) may be followed by anything.
  if ($self->eval_mode && @segments > 1) {
    my @bf = grep { $segments[$_]{blockform} } 0 .. $#segments;
    my $b  = @bf == 1 ? $bf[0] : undef;
    if (defined $b && $segments[$b]{pkg_stmt}
        && !grep { _seg_is_pkg_switch($segments[$_]) } 0 .. $#segments
        && !grep { ($segments[$_]{pkg} // '') ne $root_pkg }
                 grep { $_ != $b } 0 .. $#segments) {
      my @lead  = map { @{ $segments[$_]{stmts} || [] } } 0 .. $b - 1;
      my @trail = map { @{ $segments[$_]{stmts} || [] } } $b + 1 .. $#segments;
      # `blk` on the blockform segment says a bare block was flattened around
      # it — that is the erased scope, and the only reason the tail is limited.
      my $erased = defined $segments[$b]{blk};
      if ($self->_eval_safe_leading_stmts(\@lead)
          && (!$erased || _eval_literal_only_stmts(\@trail))) {
        @segments = ({ pkg => $root_pkg, reopen => 0, eval_pkg_region => 1,
                       versions => [ _seg_versions($segments[$b]) ],
                       stmts => [ @lead, $segments[$b]{pkg_stmt}, @trail ] });
      }
    }
  }
  # E4.1 M1 (s353): the same collapse for the FLATTENED bare-block spelling.
  # Sub::Quote wraps everything in one `{ … }` with a trailing `1;`, which
  # the T-A1 flattening renders as [empty main | blk leading-`my`s | pkg X
  # (blk) | blk restore + the trailing literal].  Accept when the leading
  # statements pass the M1 whitelist and the trailing statements are
  # literal-only (their package/scope is unobservable), and collapse to the
  # one region segment the #226 machinery already lowers.  The block's
  # lexical scoping is erased, which the two whitelists make unobservable.
  if ($self->eval_mode && @segments == 4
      && !@{ $segments[0]{stmts} } && !_seg_is_pkg_switch($segments[0])
      && defined $segments[1]{blk} && !_seg_is_pkg_switch($segments[1])
      && $self->_eval_safe_leading_stmts($segments[1]{stmts})
      && _seg_is_pkg_switch($segments[2])
      && !_seg_is_pkg_switch($segments[3])
      && _eval_literal_only_stmts($segments[3]{stmts})) {
    $self->{_eval_pkg_stmt} = $segments[2]{pkg_stmt};
    @segments = ({ pkg => $root_pkg, reopen => 0, eval_pkg_region => 1,
                   versions => [ _seg_versions($segments[2]) ],
                   stmts => [ @{ $segments[1]{stmts} },
                              $segments[2]{pkg_stmt}, @{ $segments[2]{stmts} },
                              @{ $segments[3]{stmts} } ] });
  }
  # EVERY OTHER MULTI-SEGMENT TEXT (#6306, s551e; was the "multiple package
  # sections" refusal, ns-eval-multi-package, #242): a true multi-switch
  # (`package A; …; package B; …`, a `do FILE` of a file with two packages),
  # two block forms, a bare block whose packages the arms above cannot
  # collapse, leading statements the M1 whitelist declines (Sub::Quote's text
  # for a curried delegation leads with `my @curries = …`).  The eval is ONE
  # region of the eval's own package whose statements are the DOCUMENT's top
  # level as written: no segment is consumed and no bare block is flattened,
  # so every `package` statement -- at the top level, in a bare block, in a
  # sub body -- is lowered IN PLACE by _lower_package_stmt, the arm a
  # `package X;` inside a block or sub body takes in a FILE (qualified names,
  # the Environment's package stack, p-set-current-package at run time), and
  # a bare block keeps its lexical scope.  The globals of each section were
  # homed by the binder's positional package (_requalify_eval_text,
  # _requalify_block_globals_after_pkg_switch), so nothing needs the reader
  # in another package.  No region package: p-eval-thunk keeps `*package*`
  # the caller's (the in-place arm's residue in a file, too).  Every
  # `package NAME VERSION` statement of the text sets its $VERSION at the
  # head of the compile phase (_seg_versions).  The arms above are untouched,
  # so the emission of every text they accept is unchanged.
  if ($self->eval_mode && @segments > 1) {
    @segments = ({ pkg => $root_pkg, reopen => 0, eval_pkg_region => 1,
                   versions => [ _seg_versions(@segments) ],
                   stmts => [ $doc->schildren ] });
  }
  # E3: `eval '...; my $x = EXPR'` — the eval's VALUE is the trailing
  # declaration's statement value.  Eval mode lowers the top level with
  # tail_ctx='inherit' (s308b), so the $decl_tail machinery covers the same
  # shapes it covers in sub bodies.
  #
  # RULED REFUSAL, rephrased at the flip (#242).  What still lands here is
  # a declaration shape whose VALUE the lowering cannot produce.  Measured
  # over the whole sweep (s354): all five events are perl-INVALID input —
  # `my $$x`, `my $$$x`, `my @$x`, `my($a,$b),$x,my($c,$d)` from lex.t/my.t
  # rows that assert perl REJECTS them (CLAUDE.md principle 9).  Refusing
  # makes `$@` non-empty, which is what those rows want; DECIDED.md records
  # the expectation that this GAINS four eval.t rows rather than losing any.
  # docs/not-supported.md: 'String eval ending in an unconvertible declaration'.
  if ($self->eval_mode) {
    my ($last) = grep { $_->significant && !$_->isa('PPI::Statement::Null') }
                 reverse @{ $segments[0]{stmts} };
    die "PCL: unsupported in string eval: trailing declaration has no value\n"
      if $last && $last->isa('PPI::Statement::Variable')
      && !$self->_tail_decl_convertible($last);
    # (E4.1 pre-work, s352: the bareword-ARRAY-subscript refusal that used to
    # sit here is GONE.  It claimed "v2's native lowering strings it", but
    # PExpr's array-subscript bareword reading (`_array_subscript_word_node`,
    # #5463) asks the image for a name it cannot place, which is how an ALL-CAPS
    # constant stays callable under eval_mode — the carve-out predates this gate —
    # and Parser2 answers `eval_mode` for both the native and the seam route.
    # Measured: with the gate removed the JSON::PP ->canonical shape lowers
    # natively and agrees with perl, and the one shape it does NOT cover, a
    # LOWERCASE sub name, is wrong IDENTICALLY under v1 — so the fallback was
    # buying nothing.  That divergence is task #246, not a v1 dependency.)
  }
  # #4421: a `package NAME { BLOCK }` that is NOT a section of its own -- in
  # a sub body or any block lowered in place, inside another package block,
  # or the collapsed region of a string eval -- is read by the CL reader in
  # the ENCLOSING package, so its bare globals are requalified to NAME here,
  # once the segments (which block forms ARE sections) are known.
  $self->_requalify_inplace_pkg_blocks($doc, \@segments);

  # #470: which bare names the FILE also spells as a package global.  Both
  # promotion passes' identity branch (promote under the variable's OWN name)
  # asks it — a lexical promoted that way SHARES the cell with every such
  # spelling.  Computed HERE, before the first rename: the span rename itself
  # writes qualified `$Pkg::name` tokens into later segments, and those are
  # this compiler's spelling of the promoted LEXICAL, not a package global the
  # source named.
  $self->{_file_pkg_global} = $self->_scan_pkg_global_spellings(\@segments);
  # THE SPAN PASS (1c port 3, s535a): one binder answer -- which my/state
  # bindings are used in a later section than their own -- read by the
  # renamer (promote each one, rewriting exactly its uses) and the checker
  # (a spanning binding left unpromoted dies).
  if (@segments > 1) {
    my $span = $self->_span_facts(\@segments);
    $self->_rename_spanning_lexicals(\@segments, $span);
    $self->_check_my_spanning($span);
    $self->_requalify_spanning_ours(\@segments, $span);       # #475
  }

  # state in a NAMED sub: rename to a per-sub package cell `$x__state__N`
  # (+ once-flag) — see _rename_state_vars.  Runs FIRST among the segment-
  # local rename passes so the later passes' facts scans (decl_count in
  # _scan_lex_facts counts my AND state) see state decls already off the
  # bare name.  Anything outside the subset dies → v1; the pre-pass is
  # authoritative — no un-renamed declarator-shaped `state` survives into
  # lowering.
  $self->_rename_state_vars($_) for @segments;

  # #296: a `my`/`state` of an EXCEPTION-partition name ($a/$b/@ARGV/…) must
  # not be let-bound under its own symbol — that symbol is a proclaimed
  # special, so the `let` is a DYNAMIC rebind.  Runs HERE, before the capture
  # promotion below and before the three poisoned-my passes, so every one of
  # them sees the final name: a file-level `my $a` captured by a named sub has
  # to reach _rename_captured_file_lexicals already renamed, or that pass
  # promotes `$a` and this one then renames the promoted decl out from under
  # it (probed: "Parser2 TODO: file lexical 'a__excl__0' captured by sub foo").
  $self->{_excl_rename_counter} = 0;
  $self->_rename_exception_mys($_) for @segments;

  # #296-B1: the eval-mode half — a FREE exception name this eval captures
  # from the caller (`eval q{"[$a]"}` inside a `my $a` scope) compiles as that
  # captured lexical.  Runs right after the decl pass, so the only `$a` tokens
  # left are genuinely free ones, and before every consumer of the names.
  $self->{_evalcap_counter} = 0;
  $self->_rename_free_eval_captures($doc) if $self->eval_mode;

  # #4642: an expression-embedded `my` its own statement mentions again (the
  # OUTER variable) takes a fresh `__shadow__N` name, so its let cannot shadow
  # those mentions -- before the capture promotion and the lowering read the
  # names.  (The counter is shared with the seam's shadow rename,
  # _gate_seam_my_shadow, during lowering: one numbering, no collision.)
  $self->{_shadow_rename_counter} = 0;
  $self->_rename_rereading_embedded_mys($_) for @segments;

  # W5: rewrite file lexicals captured by named subs to fresh package-level
  # cells (see _rename_captured_file_lexicals).  Runs BEFORE the pre-pass so
  # every downstream reader (sub_info, _sub_return_facts, VarAnnotator,
  # _lower_block) sees the renamed tokens; _file_lex_renamed drives the
  # defvar-not-let lowering and un-fires the capture gates.
  # File-wide my/state declaration counts (post-span tree), PER CANON: a
  # variable (`%x`) with exactly ONE declaration in the whole file is promoted
  # under its OWN name (identity — no __file__N mangle), which keeps string
  # eval, interp and ${x} text resolving; see _promote_captured's identity
  # branch.  Sigil-exact since #6041 (`my %tab` beside another sub's
  # `my ($tab)` was two declarations of one name, and with a string eval in
  # the file the container's mangle refuses -- the whole file died).
  {
    my %fdc;
    for my $seg (@segments) {
      my $ff = {};
      $self->_scan_lex_facts($seg->{stmts}, $ff);
      $fdc{$_} += $ff->{canon_decl_count}{$_} for keys %{ $ff->{canon_decl_count} };
    }
    $self->{_file_decl_count} = \%fdc;
  }
  $self->_rename_captured_file_lexicals($_) for @segments;

  # (#291: the two W8.5 passes that renamed a poisoned `my` — the condition-my
  # `$x__cond__N` and the nested-bare-block `$x__shadow__N` — are GONE.  Both
  # existed because a `defvar` of the package global would have poisoned the
  # construct's own `let`, and because the exclusion that avoided THAT left the
  # global undeclared; since the flip a `p-defcell` symbol macro and a `let` of
  # the same name simply coexist.  `_shadow_rename_counter` still numbers the
  # v1-SEAM shadow rename, _gate_seam_my_shadow, whose cause is the seam's
  # _let_bound_vars contract and not the declaration model.)
  # (Its counter is reset before _rename_rereading_embedded_mys above, which
  # shares it -- #4642.)

  # Pre-pass: collect per-sub facts BEFORE lowering anything, so call sites
  # that precede (or recurse into) a sub's definition see them.  Register each
  # sub in the SHARED Environment too — the fallback expression machinery
  # decides bareword-vs-string ("foo" vs (pl-foo)) from declared_subs, and
  # Parser2 never runs v1's _process_sub_statement which normally does this.
  # Keyed by the segment's package: `sub hi` after `package Foo;` is Foo::hi.
  for my $seg (@segments) {
    $self->_set_cur_package($seg->{pkg});
    for my $child (@{ $seg->{stmts} }) {
      # Named subs anywhere in the statement — top-level or nested inside a
      # block (Perl subs are package-global regardless of nesting; the nested
      # ones hoist via _hoist_nested_sub during lowering).
      # NB: PPI::Statement::Scheduled (BEGIN/END/…) ISA Statement::Sub — those
      # are runnable blocks, not sub definitions; they lower via _fallback_stmt.
      # NB2: PPI find returns 0 (not undef) when nothing matches → `|| []`.
      # $child itself (when a named sub) AND any subs nested INSIDE it: a named
      # sub nested in another named sub (`sub run_tests { sub bar {…} }`,
      # substr.t) is still package-global, so its bareword call sites must
      # resolve to (pl-bar), not the string "bar".  `find` returns descendants
      # only, so a top-level `sub` $child needs `($child, @{find})`.
      my @subs = ($child->isa('PPI::Statement::Sub') ? ($child) : (),
                  @{ $child->find('PPI::Statement::Sub') || [] });
      for my $sub (@subs) {
        next unless $sub->name && !$sub->isa('PPI::Statement::Scheduled');
        # A signature _normalize_signature_subs rewrote into the classic
        # spelling (#2514): its CALL SITES keep the record the signature made
        # (so no call parses differently), and its DEFINITION is now a plain
        # sub's — declared, with sub_info, below.
        my $sig_rec;
        if (defined(my $orig = $self->{_sig_normalized}{ refaddr $sub })) {
          my $fp = $self->fallback_parser;
          $sig_rec = $fp->capture_v1(
            sub { $fp->parse_prototype_or_signature($orig, $sub) })->{result};
          # A `:prototype(…)` attribute's record (from_attr) IS the prototype
          # even beside a signature -- never overwritten (the guard the
          # unnormalized branch below carries; s500a #2533).
          my $prev_attr = $self->environment->raw_prototype($sub->name);
          $self->environment->add_prototype($sub->name, $sig_rec,
                                            $self->_effective_pkg($sub, $seg->{pkg}),
                                            Pl::PExpr::TokenUtils::decl_site($sub))
            if !($prev_attr && $prev_attr->{from_attr});
        }
        # A prototype/signature changes how CALL SITES parse (arity, imposed
        # context like `($)` → scalar, block-form `(&@)`).  Register it so the
        # fallback PExpr parses call sites correctly; the DEFINITION is lowered
        # by v1 via _fallback_stmt (signature binding + arity checks).  NO
        # sub_info record WITH `insensitive => 0` and no `returns`: the
        # `insensitive-call` rule (once ExprToCL2's direct-call path) ignores
        # imposed context, so call sites to a prototyped sub must keep the
        # general funcall path.  The record exists for `writes_args` (#2860):
        # a `$` slot imposes scalar CONTEXT and nothing else, so `@_` still
        # aliases the caller's scalar lvalue and the #189 boxing must reach
        # these call sites too (ir-spec §5, the p-sub calling convention).
        my $proto     = $self->_proto_or_sig_str($sub);
        my $has_proto = defined $proto;
        if ($has_proto) {
          # (s300c) The former whole-file gate for a NAMED sub nested inside a
          # prototyped/signatured sub is gone: the seam lowering now hoists the
          # nested sub correctly — top-level prototyped subs lower with the
          # per-segment fresh _let_bound_vars, and the block-nested route
          # clears leaked let-bound names it never references (see the
          # Statement::Sub branch in _lower_block), so v1's nested-named hoist
          # (`sub t152x` callable before `t152` runs) engages as in whole-file
          # v1.  signatures.t: 796+182, fail rows identical to v1.
          # FACTS ONLY.  v1's signature parser is a statement-level helper
          # that also EMITS (an `our`/`state` inside a default declares its
          # cell — _parse_signature); here only its prototype record is
          # wanted, and the sub statement's own lowering (v1-routed: sub-with-
          # signature is one of the 12 classes) emits those declarations in
          # their place.  So the call runs inside capture_v1 and its drain is
          # deliberately DISCARDED — the one such discard in Parser2; it goes
          # when the class is ported (E5.3).
          my $fp = $self->fallback_parser;
          my $sig_info = $fp->capture_v1(
            sub { $fp->head_record($proto, $sub) })->{result};
          # The DECLARING package goes with the prototype, exactly as it goes
          # with the declaration below it: two packages may declare the same
          # bare name with different prototypes (task #421).  A `:prototype(…)`
          # attribute's record (from_attr) IS the prototype even beside a
          # signature — never overwritten (the v1 twin: _register_sub_prototype).
          my $prev_attr = $self->environment->raw_prototype($sub->name);
          $self->environment->add_prototype($sub->name, $sig_info,
                                            $self->_effective_pkg($sub, $seg->{pkg}),
                                            Pl::PExpr::TokenUtils::decl_site($sub))
            if !($prev_attr && $prev_attr->{from_attr});
        }
        $self->environment->add_declared_sub($sub->name, $self->_effective_pkg($sub, $seg->{pkg}),
                                             Pl::PExpr::TokenUtils::decl_site($sub));
        # #2871: a `:prototype(…)` record was registered by the attribute
        # pre-pass on the document as first BUILT; the token repairs may have
        # reparsed it since, and a site on another document answers for every
        # call.  Re-site it on THIS one (the record itself is kept).
        my $attr_rec = $self->environment->raw_prototype($sub->name);
        $self->environment->add_prototype($sub->name, $attr_rec,
                                          $self->_effective_pkg($sub, $seg->{pkg}),
                                          Pl::PExpr::TokenUtils::decl_site($sub))
          if $attr_rec && $attr_rec->{from_attr};
        # Same default signature v1's _process_sub_statement registers for a
        # prototype-less sub: PExpr consults get_prototype() to decide that a
        # bareword `foo` is a CALL (pl-foo), not the string "foo".  A
        # :prototype-attribute proto (from_attr) is compile-time in perl —
        # never clobber it with the default.
        my $prev_proto = $self->environment->raw_prototype($sub->name);
        if (!$has_proto && !$sig_rec && !($prev_proto && $prev_proto->{from_attr})) {
          $self->environment->add_prototype($sub->name,
                                            { params => [], min_params => -1, is_proto => 0 },
                                            $self->_effective_pkg($sub, $seg->{pkg}),
                                            Pl::PExpr::TokenUtils::decl_site($sub));
        }
        # Forward declaration `sub foo;` (no block) reserves the name only — v1
        # emits (p-declare-sub) and no definition.  No sub_info: there is
        # nothing to direct-call, so any call takes the fallback funcall path.
        next unless $sub->block;
        # A sub living in a NESTED package (D1/E1.5) is emitted with a
        # qualified name (_sub_name_for_emission); the unqualified cl_name
        # convention below would direct-call the wrong symbol → no sub_info,
        # calls take the fallback funcall path.
        next if $self->_effective_pkg($sub, $seg->{pkg}) ne $seg->{pkg};
        # cl_name stays UNQUALIFIED (pl-foo) for a plain name: the section's
        # in-package makes the reader intern it in the segment's package —
        # exactly v1's per-section convention.
        my $rf = $has_proto ? { insensitive => 0 } : $self->_sub_return_facts($sub);
        $self->sub_info->{ $seg->{pkg} }{ $sub->name } = {
          cl_name     => $self->fallback_parser->_qualified_sub_to_cl($sub->name),
          insensitive => $rf->{insensitive},
          # #77: the FAMILY every return proves, when they all do — a call
          # site write `my $x = f()` is then a proven raw write.  Absent key
          # = no proof, which is what every reader must default to.
          (defined $rf->{returns} ? (returns => $rf->{returns}) : ()),
          # #189: this sub writes through @_ to its caller's variables, so
          # every argument handed to it must be a BOX (VarAnnotator turns the
          # fact into an `arg-to-writer` boxing event at the call sites).
          writes_args => $self->_sub_writes_args($sub),
        };
      }
    }
  }

  # BEGIN-time code assignment to a typeglob declares the glob's name with
  # the assigned code's prototype — `BEGIN { *try = \&_manual_try; }` makes
  # `try` a `(&;@)` block-form call for every later statement, exactly as
  # `sub try (&;@)` would (Test2::Util's shape; Pl::Parser::
  # glob_sub_alias_fact has the family).  Within the SAME file only a BEGIN
  # block's assignment is a compile-time fact (a plain file-scope one runs
  # after the whole file is compiled), so the scan takes Scheduled BEGINs
  # only; resolution runs after the sub pre-scan above so a target declared
  # anywhere in the file answers.
  for my $seg (@segments) {
    $self->_set_cur_package($seg->{pkg});
    for my $child (@{ $seg->{stmts} }) {
      my @scheds = ($child->isa('PPI::Statement::Scheduled') ? ($child) : (),
                    @{ $child->find('PPI::Statement::Scheduled') || [] });
      for my $s (@scheds) {
        next unless ($s->type // '') eq 'BEGIN' && $s->block;
        for my $fact (Pl::Parser::glob_sub_alias_stmts($s->block)) {
          my $fp   = $self->fallback_parser;
          my $info = $fp->_glob_alias_sig_info($fact) or next;
          # ... in the package the statement compiles in: a `package P;`
          # inside the BEGIN body governs it (s551e: an eval text compiles
          # its subs there; the `use` collection is positioned the same way).
          local $fp->environment->package_stack->[-1] = _package_of_element($fact->{stmt});
          $fp->_register_sub_prototype($fact->{stmt}, $fact->{name}, $info,
                                       'glob-alias', 0, $fact->{site_flags});
        }
      }
    }
  }

  # ---- Lower each segment into a section record.
  # #2013 (s550f): the goto labels of every segment's statement list.  A
  # section is its own top-level form, so no catch or tagbody can reach a
  # label of ANOTHER section: while a segment is lowered, the other
  # segments' labels are registered as not open (_goto_fwd), and a `goto` to
  # one is the announced fall-through, never a `(go)` with no tag (a forward
  # goto across a file-level `package` switch or a `{ package P; ... }` block).
  my @seg_labels = map {
    my @k = $self->_split_stmts($_->{stmts});
    [ map { $_->[1] } $self->_goto_labels([undef, @k]) ];
  } @segments;
  my @sections;
  for my $si (0 .. $#segments) {
    my $seg = $segments[$si];
    my @other = map { @{ $seg_labels[$_] } } grep { $_ != $si } 0 .. $#segments;
    local @{ $self->{_goto_fwd} //= {} }{ @other } = (1) x @other;
    $self->_check_sub_captures($seg->{stmts});
    $self->cur_pkg($seg->{pkg});
    $self->_set_cur_package($seg->{pkg});
    $self->{_captured_decls} = [];
    $self->{_sched_defs}     = [];   # BEGIN/END p-BEGIN blocks (after defs, before run)
    $self->{_sched_lines}    = [];   # source position per _sched_defs entry (#55 interleave)
    $self->{_hoisted_decls}  = [];
    $self->{_hoisted_defs}   = [];
    $self->{_hoisted_def_lines} = [];  # source position per _hoisted_defs entry
    $self->{_live_lex}       = {};
    $self->{_seg_lex}        = {};   # every name let-bound in THIS section (forward-decl exclusion)
    # #226: collector for the eval region's leading-package enter forms — see
    # the hoist in _lower_block's Statement::Package branch.
    $self->{_eval_pkg_enter} = $seg->{eval_pkg_region} ? [] : undef;
    $self->{_eval_pkg_enter_cl} = undef;
    # #1587: the `package NAME VERSION` statements of a collapsed eval region
    # whose $VERSION the SECTION emits (`versions`, _seg_versions: one for the
    # arms that collapse a single switch, every one for the #6306 region; see
    # _pkg_version_forms and the head of the compile phase in _assemble).
    # _lower_block's Statement::Package branch refuses a versioned nested
    # switch — nothing else would set $VERSION — and exempts exactly these
    # elements, so the refusal and the exemption are derived from the same
    # field instead of two agreeing conditions.
    $self->{_eval_version_stmts} =
      { map { (refaddr($_->[2]) => 1) } @{ $seg->{versions} // [] } };
    # Named subs + Scheduled blocks of this segment — the embedded-my
    # let-hoist consults these (a sub referencing the name vetoes the hoist).
    $self->{_seg_named_subs} = _collect_named_subs($seg->{stmts});
    # `my` lexicals do not cross a segment (package) boundary in v2 — each
    # segment is its own top-level section, and a genuine cross-boundary my is
    # gated by _check_my_spanning.  So the fallback machinery's let-bound set
    # must start empty per segment; otherwise an earlier segment's file
    # lexical (e.g. `package Foo { my @a; … }`) leaks into a later segment's
    # string-eval capture alist as a free (→ unbound) symbol.  The forward-
    # decl exclusion (_seg_lex) is per-section too: a name let-bound ONLY in
    # another section must still get this section's defvar when used as a
    # package global here (sort.t: top-level `sort {…} @a` beside later
    # block-scoped `my @a`s — the suppressed defvar left @a unbound at load).
    # The defvar makes the other sections' uncaptured lets dynamic, which is
    # exactly v1's file-lexical model for the colliding name; captured
    # lexicals are renamed (promotion passes / the seam's __lex__N) or gated,
    # so the per-iteration-closure hazard cannot reach this path.
    $self->{_let_bound_vars} = {};
    $self->{_eval_state_captures} = {};
    # M-F: this segment's span-mangled cells, visible to string evals by
    # their ORIGINAL name via the capture alist (_eval_lexical_alist).
    # These per-site pairs cover CROSS-PACKAGE sites (the eval-time lookup
    # interns the name in the SITE's package, where a cell aliased in the
    # declaring package is invisible).  Same-package resolution — promoted
    # cells, and nested/late evals with no site alist at all — goes through
    # the alias rule instead (p-alias-eval-cell at the decl's run position;
    # ir-spec §9.1).
    $self->{_eval_span_captures} = $seg->{eval_span_captures} // {};
    # #2630: the segment-wide map of the promoted cells the #2285 / #2633
    # publication names -- read only by an eval site that has no word list
    # (a fragment); every other site asks _eval_word_caps (eval_site_cells).
    $self->{_eval_unit_caps} = $seg->{eval_unit_caps} // {};
    my (@decls, @defs, @def_lines, @top);
    for my $child ($self->_split_stmts($seg->{stmts})) {
      # eval_pkg_region (#226): this segment leads with a `package X;` that is
      # lowered IN the statement stream, so a sub after it belongs to X — but
      # this loop runs BEFORE lowering, where the Environment still says the
      # section package and the name would emit unqualified (the s342g
      # silent-wrong: `pl-f` read in :pcl while the caller looks up X::pl-f).
      # Leave them in @top; _lower_block's nested-sub hoist names them through
      # _sub_name_for_emission, after the D1-lite push.
      if (!$seg->{eval_pkg_region}
          && $child->isa('PPI::Statement::Sub') && $child->name
          && !$child->isa('PPI::Statement::Scheduled')) {
        # SIGNATURED sub: v1 owns the whole definition (param binding,
        # defaults, arity).  _fallback_stmt runs v1's _process_sub_statement,
        # which emits the p-declare-sub + p-sub into its declaration/
        # definition buckets (→ _captured_decls).  Any runtime raw it returns
        # (rare) goes to @defs.  A PURE prototype (`($;$)`) binds nothing —
        # its definition lowers natively below (task #126; the prototype
        # itself was already registered for call-site parsing in the
        # pre-pass, and call sites still take the general funcall path —
        # its sub_info record carries writes_args only, #2860).
        if (defined $self->_proto_or_sig_str($child)
            && !$self->_is_pure_prototype($child)) {
          # Its definition (and a compile-time form hoisted ahead of it out
          # of its body, #6003) joins the #55 interleave at _def_pos, as a
          # native sub's does -- not the section head, where it ran before
          # every `use` / BEGIN above it.
          my @raw = $self->_fallback_stmt($child, def_pos => _def_pos($child));
          push @defs, @raw;
          push @def_lines, (_def_pos($child)) x @raw;
          next;
        }
        my $cl_name = $self->fallback_parser->_qualified_sub_to_cl($child->name);
        push @decls, ($child->block
                      ? Pl::Parser::declare_sub_form($cl_name, $child->block)
                      : Pl::Parser::predeclare_sub_form($cl_name));
        push @decls, $self->_detect_declare_form($child)   # #2610
          if !$child->block;
        # Forward declaration `sub foo;`: the stub is in the decls; the stash
        # entry (`:forward`) joins the source-ordered compile stream at the
        # declaration's position, after a BEGIN / `use` above it (#4583).
        if ($child->block) {
          push @defs, $self->_lower_sub($child);
          push @def_lines, _def_pos($child);
        } else {
          push @defs, Pl::Parser::declare_sub_form($cl_name, 0);
          push @def_lines, _src_pos($child);
        }
        next;
      }
      # `use strict`-family pragmas are pure no-ops; real use/require/BEGIN
      # statements stay IN the statement stream (position matters: a module
      # must load before the code that follows it runs) and lower through the
      # statement fallback in _lower_block.
      next if $child->isa('PPI::Statement::Null');
      # `__END__` / `__DATA__` RUNS NOTHING: its one effect, the DATA handle,
      # is a compile-phase form.  It is the file's last statement, and lowered
      # last it held the TAIL position, so the last statement that does run
      # lost it -- a module ending `{ ... }` or `my $x = 5;` before `__END__`
      # gave require a false value (#6622).  Lowered first, it leaves the tail
      # to that statement, the one _unit_value_stmt names.
      if ($child->isa('PPI::Statement::End') || $child->isa('PPI::Statement::Data')) {
        unshift @top, $child;
        next;
      }
      push @top, $child;
    }
    # File top level has no consumer of the last statement's value — except
    # EVAL MODE, where the eval's value IS the tail statement's value:
    # 'inherit' turns on the tail machinery ($decl_tail for trailing
    # declarations, the ret-var transform for tail if-modifiers/compounds)
    # exactly as in a sub body (s308b, drops the E3 trailing-decl retry).
    # And a MODULE unit, whose value is its last run statement's (#1688):
    # its LAST segment is lowered in tail position too, so a statement
    # modifier, a bare block or an if/unless there carries perl's value --
    # the tail machinery a sub body's implicit return uses -- and the
    # assembly trusts that value (`unit_tail`) instead of assuming true
    # (#4168).
    my $unit_tail = $self->module_unit && !$self->eval_mode
                    && $seg == $segments[-1];
    my @runtime = $self->_lower_block(\@top,
        Pl::VarAnnotator->analyze(\@top, undef, $self->_cur_sub_info, $self),
        ($self->eval_mode || $unit_tail) ? 'inherit' : undef);
    # An EVAL-mode unit (eval STRING, do FILE) with NO run-time statement --
    # white space, comments, `;`, POD, `__END__`, or declarations only --
    # yields the empty list / undef (#6403), the value an empty sub body has
    # (#2680, _lower_body_regime).  Without it the unit's value was whatever
    # head form ran last: `(defvar $b ...)` made `eval "\n"` the symbol $b.
    # p-eval's `eval ""` shortcut returns the same nil without a transpile.
    @runtime = (['p-return-empty'])
      if !@runtime && $self->eval_mode && $seg == $segments[-1];
    # The FILE half of the location register (task #1240): once per section's
    # run bucket, because the file changes only across a sub call (p-sub-frame
    # saves and restores it) or a file load.  See _lower_block's header.
    unshift @runtime, $self->_p_file_form if @runtime;
    # Named subs found nested inside blocks during lowering (package-global
    # in Perl) hoist into the same decl/def buckets as top-level subs.
    push @decls, @{ $self->{_hoisted_decls} };
    push @defs,  @{ $self->{_hoisted_defs} };
    push @def_lines, @{ $self->{_hoisted_def_lines} };
    push @sections, {
      pkg      => $seg->{pkg},
      unit_tail => ($unit_tail && @top) ? 1 : 0,   # #4168, see above
      reopen   => $seg->{reopen},
      version  => $seg->{version},
      # #1587: only an eval-mode collapsed region sets this — [VERSION, the
      # package the $VERSION cell belongs to, the statement] per versioned
      # `package` statement it holds (_seg_versions).
      versions => $seg->{versions},
      # Every top-level form passes through the Kind-B optimization registry
      # (Pl::Passes::run — the identity until a pass is registered) HERE, the
      # one place a lowered tree becomes text.  Captured/sched entries are v1
      # TEXT already and are not trees; they stay outside the registry.
      decls    => [map { Pl::CLForm::to_string(Pl::Passes::run($_, "decls"), 0) } @decls],
      defs     => [map {
        my $tree = Pl::Passes::run($_, "defs");
        $self->_gate_oversized_sub(Pl::CLForm::to_string($tree, 0), $tree);
      } @defs],
      # A top-level `my` nests its whole block remainder in ONE `let` form; for
      # a large block (arith.t's ~180 `$T++` calls) that single form exhausts
      # SBCL's compiler heap when the R1 hot ops open-code inline.  v1 caps this
      # by wrapping any oversized top-level runtime form in a
      # `(locally (declare (notinline …)))` — reuse that mechanism verbatim.
      # Past ~3x that size even the notinline form OOMs the compiler's
      # register allocator outright (pack.t s289: one 162k-char form died at
      # the sweep's 1 GB heap; the corpus' largest WORKING form is ~55k).
      # _oversized_top_decls flattens the common cause pre-emptively; this
      # gate is the by-construction backstop — die → v1, never an OOM crash.
      # Both size deciders get the whitespace-COLLAPSED length: the structural
      # printer's depth indentation would otherwise inflate the measure past
      # thresholds calibrated on v1-flat text (compile cost tracks content,
      # not layout) — three files spuriously gated at the E2.final root flip.
      # Quoted DATA in a form (a large constant literal, #6154 face 1) is not
      # compiled, so neither decider counts it: the walk that finds it runs
      # only for a form already past the inlining cap's threshold.  Nor does
      # the GATE count a string literal's text (Pl::CLForm::string_weight: a
      # file name in every anonymous sub made the refusal depend on the
      # install directory, #6154 face 1b); the inlining decider still does.
      run      => [map {
        my $tree = Pl::Passes::run($_, "run");
        my $text = Pl::CLForm::to_string($tree, 0);
        (my $collapsed = $text) =~ s/\s+/ /g;
        my $size = length $collapsed;
        $size -= Pl::CLForm::quoted_weight($tree)
          if $size > $Pl::Parser::HUGE_FORM_CHARS;
        my $gate_size = $size > $Pl::Parser2::RUN_FORM_MAX
          ? $size - Pl::CLForm::string_weight($tree) : $size;
        $self->_gate_oversized_run_form(
          Pl::Parser::_cap_inlining_if_huge($text, $size), $gate_size);
      } @runtime],
      # These two buckets are v1 TEXT, never trees (see the note above), so
      # the #1171 manifest cannot walk them — it regex-scans them instead and
      # reports how many chunks it had to (`text_scanned`).  The call is here
      # and not in Pl::Passes::run for exactly that reason: a different input
      # KIND, not a second walk of the same one.
      captured => [do {
        my @c = @{ $self->{_captured_decls} };
        Pl::Passes::note_text($_) for @c;
        @c;
      }],
      sched    => [do {
        my @s = @{ $self->{_sched_defs} };
        Pl::Passes::note_text($_) for @s;
        @s;
      }],
      # #226: eval region's leading-package enter forms — emitted at the head
      # of the eval BODY, ahead of the defs/sched interleave.
      pkg_enter => [map { Pl::CLForm::to_string(Pl::Passes::run($_, "pkg_enter"), 0) }
                    @{ $self->{_eval_pkg_enter} // [] }],
      # #240 step 2: the region's CL package designator, recorded where the
      # enter forms were built (never derived a second time) — see
      # _assemble_eval_mode's p-eval-thunk argument.
      pkg_enter_cl => $self->{_eval_pkg_enter_cl},
      # Source positions parallel to defs/sched — the #55 interleave assembly
      # merges the two streams by these (perl compiles subs and runs BEGIN
      # blocks in source order; a BEGIN must not see a sub defined below it).
      def_lines   => [@def_lines],
      sched_lines => [@{ $self->{_sched_lines} }],
      seg_lex  => $self->{_seg_lex},
    };
  }

  # M-F backstop: every promoted cell whose eval refusals were waived must
  # have registered its capture pair at its defvar lowering.  A decl that
  # instead lowered inside a v1-seam expression never registered — the eval
  # would silently read the wrong variable → die → whole-file v1.
  if (my ($miss) = sort keys %{ $self->{_pending_eval_caps} // {} }) {
    die "Parser2 TODO: promoted cell $miss never registered for eval capture\n";
  }

  # Phase B3 backstop: v1 text is produced on the seam parser ONLY inside
  # capture_v1, whose drain hands it back by bucket — its standing scratch
  # section must be EMPTY here, or some emission was never drained (lost
  # output, rule 12).
  $self->fallback_parser->assert_seam_clean;

  # E3 eval-mode: single anonymous segment, head/body split, p-eval-thunk
  # wrap — no per-package section assembly.
  return $self->_assemble_eval_mode($sections[0], $doc) if $self->eval_mode;

  # ---- Assemble the sections, in perl's PHASE ORDER (#469, = #456 half (b)).
  #
  # Perl compiles the WHOLE FILE before it runs any of it: every named sub is
  # defined and every BEGIN has run before the first run-time statement,
  # wherever in the file they sit.  PCL used to emit one section at a time —
  # decls, captured, defs, sched, RUN — so a `package` switch anywhere in the
  # file put a later section's compile-phase forms AFTER an earlier section's
  # run-time code.  Two shapes of the same bug, both probed against perl:
  #
  #   our $x = 5;
  #   { package Q; sub q1 { 1 } }
  #   BEGIN { print "B=[$main::x]\n" }      # perl B=[], PCL B=[5]  (SILENT)
  #
  #   { package Q; print main::nm(), "|\n"; } sub nm {"PKG"}
  #                                          # perl PKG, PCL died (#456)
  #
  # So the loop below runs in TWO PASSES over the same sections: every
  # section's COMPILE-phase forms (its package preamble, decls, captured,
  # defs/sched interleave — source order kept within and across sections),
  # then `(p-run-compile-phase-blocks)` once, then every section's RUN-phase
  # forms.  Nothing is compiled twice: the forms MOVE.
  #
  # The run groups keep their own order and their own
  # `(p-set-current-package …)`, so the runtime package sequence during the
  # run phase is exactly what it was.  What each run group needs and did not
  # need before is an `(in-package …)`: `in-package` is READ-time and pass 1
  # now leaves the reader in the LAST section's package.  `$reader` tracks it
  # so a single-section file — the overwhelming majority — emits not one byte
  # more than before.  Section 0 is always `main` (`$root_pkg` is 'main' in
  # file mode; eval mode returned above), which is where pl2cl's preamble
  # leaves the reader, hence the initial value.
  #
  # NOT "hoist the definition alone" (ruled s433): a sub body emitted above
  # its own section's decls compiles that section's `p-defcell` symbol-macro
  # as a plain free variable.  Whole compile phase or nothing.
  my (@body, @run_groups);
  my $reader = $self->fallback_parser->_cl_pkg_designator('main');
  for my $i (0 .. $#sections) {
    my $sec = $sections[$i];
    my $pkg = $sec->{pkg};
    my $cl_pkg = $self->fallback_parser->_cl_pkg_designator($pkg);
    if ($i > 0 && !$sec->{reopen}) {
      # First section for this package: v1's full package-section preamble —
      # create/enter the CL package, CLOS class for MRO, original-case
      # registration, per-package $a/$b specials (sort comparator lambdas bind
      # them dynamically).
      my $cl_class = $self->fallback_parser->_pkg_to_clos_class($pkg);
      push @body, ";;; package $pkg",
                  "(p-defpackage $cl_pkg)",
                  "(in-package $cl_pkg)",
                  "(p-defclass $cl_class () ())",
                  "(p-register-pkg-name $cl_pkg \"$pkg\")", '';
      $reader = $cl_pkg;
    } elsif ($i > 0) {
      # Reopened (return) section: the package's section already exists, so
      # just put the CL reader back into it (v1's block-form return branch).
      push @body, ";;; back to package $pkg",
                  "(in-package $cl_pkg)", '';
      $reader = $cl_pkg;
    }
    push @body, @{ $sec->{decls} };
    push @body, $self->_pkg_version_forms($sec, $pkg);
    # Per-package $a/$b specials: once per package (not on reopen — duplicate
    # defvars are noisy).
    push @body, '(defvar $a (make-p-box nil))', '(defvar $b (make-p-box nil))', ''
      unless $sec->{reopen};
    # Undeclared package globals referenced in this section (v1's forward-
    # declaration pass) — defvar'd so first use isn't an unbound-variable
    # crash.  Per-section: the same unqualified $x names DIFFERENT vars in
    # different packages, and the defvar must be read under this section's
    # in-package.
    push @body, $self->_forward_global_decls(join("\n", @{ $sec->{captured} },
                                                        @{ $sec->{defs} },
                                                        @{ $sec->{sched} },
                                                        @{ $sec->{run} }),
                                             $pkg, $sec->{seg_lex}), '';
    # Declarations captured by _fallback_stmt during lowering (defvar/
    # defconstant/eval-when from use/require/BEGIN) — before the definitions
    # that may reference them.
    push @body, @{ $sec->{captured} }, '';
    # #55 interleave: merge sub defs and BEGIN/END forms by SOURCE POSITION —
    # perl compiles subs and runs BEGIN blocks in source order, so a BEGIN
    # sees exactly the subs defined above it and none below (sub-existence
    # introspection: chdir.t).  Index tie-break keeps the merge stable for
    # entries with equal positions.
    push @body, map { ($_, '') } $self->_interleaved_defs($sec);
    # This section's RUN phase, held back until every section has compiled.
    push @run_groups, [$i, $pkg, $cl_pkg, $sec->{run}, $sec->{unit_tail}];
  }
  # The compile->run boundary: UNITCHECK/CHECK (reverse) then INIT (source
  # order) run once, after the whole file has compiled and before the first
  # runtime code — perl's phase order (v1's _assemble_output emits the same
  # call at the same seam).  A file with no run forms at all still ends with
  # it, exactly as before.
  # #2610 (s513d): the detector table's end, an instrument (off by default).
  push @body, $self->_detect_end_form if $self->environment->{detect_calls};
  # #3397: whether each qualified class invocant the unit uses is ALSO a
  # sub, as perl saw it when it compiled the run-phase call sites -- before
  # any run-phase code ran (p-class-invocant-snapshot).
  my $ci = $self->environment->{class_invocants};
  push @body, '(p-class-invocant-snapshot '
              . join(' ', map { qq{"$_"} } @$ci) . ')' if $ci && @$ci;
  push @body, "(p-run-compile-phase-blocks)", '';
  # #1688: a MODULE unit has a VALUE -- the value of its last run-time
  # statement is what `require` returns, and a false one is perl's "did not
  # return a true value" (the loader, p-load-module-cached, reads it).  The
  # last run statement is wrapped `(p-unit-value …)`; one that is not a single
  # form says so with `(p-unit-value-assumed)` (the loader then answers true,
  # as before).  Under `module_true` (perl 5.37+, `use v5.38`) the value is 1
  # whatever the file ends with: `(p-unit-module-true)`, FIRST in the run
  # phase so a top-level `return` cannot skip it.
  my $uv_at = $self->module_unit ? _unit_value_site(\@run_groups) : undef;
  push @body, "(p-unit-module-true)", ''
    if $self->module_unit
    && Pl::Parser::feature_at(Pl::Parser::feature_regions_of($doc, 'module_true'),
                              [9e8, 0]);
  for my $gi (0 .. $#run_groups) {
    my $g = $run_groups[$gi];
    my ($i, $pkg, $cl_pkg, $run) = @$g;
    next unless $i > 0 || grep { /\S/ } @$run;
    # READ-time: pass 1 left the reader in the last section's package.
    if ($reader ne $cl_pkg) {
      push @body, "(in-package $cl_pkg)", '';
      $reader = $cl_pkg;
    }
    # Runtime current-package tracking (caller()/__PACKAGE__) in execution
    # order — after every definition has loaded, before this section's code
    # runs.  SECTION 0 NOW NEEDS ONE TOO, whenever the file has more than one
    # section: `main` used to be current by construction at that point, and
    # under the phase model it is not.  A `p-BEGIN` sets the runtime package on
    # entry and does not restore it, so once every section's BEGINs run in the
    # compile phase the package left over is the LAST one's — measured, and it
    # cost perl-tests/caller.t two rows (`{ package RT129239; BEGIN {…} }` at
    # line 369 left RT129239 current, so the `eval 'pb()'` at line 129
    # transpiled in the wrong package and answered undef).  No run group may
    # assume a package it did not state.  A ONE-section file reorders nothing
    # ahead of its own run forms, so it keeps its byte-identical emission.
    push @body, "(p-set-current-package $cl_pkg \"$pkg\")", ''
      if $i > 0 || @sections > 1;
    for my $ei (0 .. $#$run) {
      my $form = $run->[$ei];
      $form = _unit_value_form($form, $g->[4])
        if $uv_at && $uv_at->[0] == $gi && $uv_at->[1] == $ei;
      push @body, $form, '';
    }
  }

  my @out = ('(in-package :pcl)', '');
  # Pre-declare every package a later section opens or a qualified symbol
  # references: load reads+evaluates one top-level form at a time, so a
  # p-defpackage up top guarantees Pkg::sym forms further down are readable.
  my %pre = map { ($_->{pkg} => 1) } @sections[1 .. $#sections];
  $pre{$_} = 1 for keys %{ $self->{_referenced_pkgs} };
  # A package DECLARED below the top level (nested `package X;` in a
  # sub/block — D1/E1.5 — or inside a BEGIN lowered whole through v1) has no
  # section, but its emission carries X-qualified symbols that must be
  # READABLE when the enclosing top-level form is read → pre-declare every
  # Statement::Package namespace in the document (top-level ones dedup here).
  $pre{ $_->namespace // 'main' } = 1
    for @{ $doc->find('PPI::Statement::Package') || [] };
  # Packages referenced via qualified CALLS (PerlIO::get_layers($fh)) register
  # in the shared Environment as the fallback expressions parse — v1 pre-
  # declares these the same way (get_undeclared_packages).
  $pre{$_} = 1 for @{ $self->environment->get_undeclared_packages() };
  delete @pre{qw(main pcl)};
  push @out, map { "(pcl:p-defpackage " . $self->fallback_parser->_cl_pkg_designator($_) . ")" }
             sort keys %pre;
  push @out, '' if %pre;
  # Cross-section forward sub calls: Perl compiles every sub before any
  # top-level code runs, so an earlier section's load-time code may call a
  # sub a LATER section defines (sort.t bug-36430: main's comparator calls
  # A::min from the flattened block's package-A segment).  v1 puts every
  # p-declare-sub no-op stub at the file top; mirror that ON DEMAND — only
  # for declare-subs whose bare cl-name is mentioned in an earlier section's
  # emitted text — so files without such calls keep byte-identical output.
  # Qualified read (Pkg::pl-name) under :pcl; the packages exist (%pre, and
  # :main via the idempotent defpackage below).
  {
    my (@stubs, %stub_seen, $need_main, @earlier);
    for my $i (0 .. $#sections) {
      my $sec = $sections[$i];
      my $earlier = join "\n", @earlier;
      (my $prefix = $self->fallback_parser->_cl_pkg_designator($sec->{pkg})) =~ s/^://;
      for my $line (@{ $sec->{decls} }, @{ $sec->{captured} }) {
        next unless $i > 0 && $line =~ /^\(p-declare-sub\s+(\S+?)(?:\s+(?::body(?:\s+\S+)?|:forward))?\)\s*$/;
        my $name = $1;
        (my $bare = $name) =~ s/^.*:://;
        next unless index($earlier, $bare) >= 0;
        my $q = $name =~ /::/ ? $name : "$prefix\::$name";
        next if $stub_seen{$q}++;
        $need_main = 1 if $q =~ /^main::/;
        push @stubs, "(pcl:p-declare-sub $q)";
      }
      push @earlier, @{ $sec->{$_} } for qw(decls captured defs sched run);
    }
    if (@stubs) {
      push @out, '(pcl:p-defpackage :main)' if $need_main;
      push @out, @stubs, '';
    }
  }
  push @out, @body;
  $self->_seam_census_dump if _seam_census();
  # #2610: the detector table, right after the leading (in-package :pcl) --
  # consumers of an emission read that line first.
  if (my $detect = $self->_detect_table_form) { splice @out, 1, 0, $detect }
  if (my $lowered = _lowered_use_form($doc))  { splice @out, 1, 0, $lowered }
  return join("\n", @out);
}

# The pragmas whose `use` line the compiler lowers ITSELF, loading no file
# (Pl::Parser::_process_use_base / _process_use_vars / _process_use_constant).
# perl loads base.pm there, so `base->import(...)` / `constant->import(X => 1)`
# later in the program calls a real sub.  A method call loads nothing (#6485),
# so the unit SAYS which of them it used, and the runtime loads the file at the
# first method call that names it (p-note-lowered-use; ir-spec 7.3).  One form
# per unit, only in a unit that has such a line.
my %LOWERED_USE = map { $_ => 1 } qw(base parent vars constant);
sub _lowered_use_form {
  my ($doc) = @_;
  my %m;
  for my $u (Pl::Parser::use_statements_of($doc)) {
    my $st = $u->[0];
    my $m  = $st->module // next;
    $m{$m} = 1 if $LOWERED_USE{$m} && ($st->type // '') eq 'use';
  }
  return undef if !%m;
  return '(pcl::p-eval-always (pcl::p-note-lowered-use ' . join(' ', map { qq{"$_"} } sort keys %m) . '))';
}

# #1688: the [group, entry] index of a module unit's LAST run-time statement
# in the assembly's run groups, or undef when it runs none (an empty file, a
# file of subs only -- perl's "did not return a true value").  An entry that
# holds no form (blank, a comment) is not a statement.
sub _unit_value_site {
  my ($groups) = @_;
  for my $gi (reverse 0 .. $#$groups) {
    my $run = $groups->[$gi][3];
    for my $ei (reverse 0 .. $#$run) {
      return [$gi, $ei] if _cl_top_form_count($run->[$ei]) > 0;
    }
  }
  return undef;
}

# The last run statement's text FORM, made the unit's value (#1688).  Only a
# single form whose CL value IS perl's statement value is wrapped: a
# statement-modifier `if` / `unless` (perl answers the CONDITION's value when
# it does not fire, the CL form NIL), a bare block, a `do` block or a
# multi-form `progn` (their CL value is NIL or not the last statement's) take
# (p-unit-value-assumed) instead -- a false "did not return a true value"
# would fail a module perl loads; a missed one only keeps PCL's old answer.
# TAIL (#4168): the statement was lowered in TAIL position (the module's last
# segment), so its CL value IS perl's whatever its head -- the opaque test
# does not apply; only a form count other than one still assumes.
my %UNIT_VALUE_OPAQUE = map { $_ => 1 } qw(let let* block progn tagbody p-if p-unless);
sub _unit_value_form {
  my ($form, $tail) = @_;
  (my $head) = $form =~ /\A(?:\s|;[^\n]*\n)*\(\s*([^\s()]+)/;
  return "$form\n(p-unit-value-assumed)"
    if _cl_top_form_count($form) != 1
    || (!$tail && defined $head && $UNIT_VALUE_OPAQUE{lc $head});
  return "(p-unit-value\n$form\n)";
}

# How many TOP-LEVEL forms the emitted CL text TEXT holds (#1688's single-form
# test).  A reader-shaped scan: `;` comments, `#| |#` block comments,
# "strings", |pipe symbols| and #\c characters are skipped as units; a quote
# / backquote / comma / `#'` prefix belongs to the form after it.
sub _cl_top_form_count {
  my ($t) = @_;
  my ($n, $depth, $i, $len) = (0, 0, 0, length($t // ''));
  my $atom_end = sub {    # first index past the atom starting at $_[0]
    my $j = shift;
    while ($j < $len) {
      my $c = substr($t, $j, 1);
      last if $c =~ /[\s()";']/;
      if ($c eq '|') { my $k = index($t, '|', $j + 1); $j = $k < 0 ? $len : $k + 1; next }
      $j += $c eq '\\' ? 2 : 1;
    }
    return $j;
  };
  while ($i < $len) {
    my $c = substr($t, $i, 1);
    if ($c eq ';') { my $k = index($t, "\n", $i); $i = $k < 0 ? $len : $k + 1; next }
    if ($c =~ /\s/ || $c eq "'" || $c eq '`' || $c eq ',' || $c eq '@') { $i++; next }
    if ($c eq '(') { $n++ if $depth == 0; $depth++; $i++; next }
    if ($c eq ')') { $depth-- if $depth > 0; $i++; next }
    if ($c eq '"') {
      $n++ if $depth == 0;
      $i++;
      while ($i < $len) {
        my $d = substr($t, $i, 1);
        if ($d eq '\\') { $i += 2; next }
        $i++;
        last if $d eq '"';
      }
      next;
    }
    if ($c eq '#') {
      my $d = substr($t, $i + 1, 1);
      if ($d eq '|') { my $k = index($t, '|#', $i + 2); $i = $k < 0 ? $len : $k + 2; next }
      if ($d eq "'" || $d eq '(') { $i += $d eq '(' ? 1 : 2; next }
      if ($d eq '\\') { $n++ if $depth == 0; $i = $atom_end->($i + 3); next }
    }
    $n++ if $depth == 0;
    $i = $atom_end->($i);
  }
  return $n;
}

# #2610 (s513d): a FORWARD DECLARATION with a prototype (`sub zany ();`) gives
# a name its prototype without installing a sub, so no install site sees it;
# in every unit (in a string eval too -- merlyn's `BEGIN { eval "sub
# zany ();" }` is the shape) it tells the detector, as data.  An empty list
# when the declaration carries no prototype.
sub _detect_declare_form {
  my ($self, $sub) = @_;
  my $proto = $self->_proto_or_sig_str($sub);
  return () if !defined $proto || !$self->_is_pure_prototype($sub);
  $proto =~ s/[\s()]//g;
  $proto =~ s/([\\"])/\\$1/g;
  return ['pcl::p-detect-declare',
          "'" . $self->fallback_parser->_qualified_sub_to_cl($sub->name), qq{"$proto"}];
}

# #2610 (s513d): the unit name the table and its end form both carry, and the
# end form itself -- emitted just before (p-run-compile-phase-blocks), it
# retires THIS unit's table (a unit with no table, a checked-in artifact,
# emits none, so it can never retire another unit's).
sub _detect_unit_name {
  my $self = shift;
  my $unit = $self->has_filename ? $self->filename : '-';
  return $unit;
}
sub _detect_end_form {
  my $self = shift;
  (my $u = $self->_detect_unit_name) =~ s/([\\"])/\\$1/g;
  return qq{(pcl::p-eval-always (pcl::p-detect-end "$u"))};
}

# THE DETECTOR TABLE (task #2610) -- emitted for every program and module unit
# since s514d (an instrument under PCL_DETECT_TABLE in s513d), never in a string
# eval's unit.  Two lists, as data handed to
# ONE runtime registrar (p-detect-table), placed right after the unit's leading
# (in-package :pcl) so it is in force before any BEGIN block or `use` runs --
# inside p-eval-always, like the BEGIN / `use` marks, because a module FASL
# build runs those at COMPILE time and the table must be on the stack there too:
#   calls -- how this parse read each bareword call name: (PKG NAME LINE KIND),
#            Pl::Environment::_detect_note's record of the prototype answers;
#   defs  -- what the compiler KNEW this unit defines, (PKG NAME PROTO LINE):
#            its sub declarations and every prototype record of its own (a
#            `use constant`, a BEGIN glob-installed constant), so the runtime
#            can tell "the compiler saw this install" from "only running code
#            made it".
# The runtime compares the two with every sub installed during the unit's
# compile phase (cl/pcl-runtime.lisp %p-detect-check) and reports each
# disagreement by the run-time mode PCL_DETECT names (announce by default, die,
# off, log -- ir-spec §9.3c).
sub _detect_table_form {
  my $self = shift;
  my $env  = $self->environment;
  my $calls = $env->{detect_calls} or return;
  my $q = sub { my $s = shift; $s =~ s/([\\"])/\\$1/g; qq{"$s"} };
  my @c;
  for my $key (sort keys %$calls) {
    my ($pkg, $name, $line) = split /\0/, $key;
    push @c, '(' . join(' ', $q->($pkg), $q->($name), $line, $q->($calls->{$key})) . ')';
  }
  my (@d, %seen);
  my $def = sub {
    my ($pkg, $name, $rec, $line) = @_;
    return if $seen{"$pkg\0$name"}++;
    my $kind = Pl::Environment::detect_kind($env, $name, $rec);
    my $proto = $kind =~ /\Aproto:(.*)\z/s ? $q->($1) : 'nil';
    push @d, '(' . join(' ', $q->($pkg), $q->($name), $proto, $line // 0) . ')';
  };
  # LINE: the LAST line the unit declares the sub on (in the document of its
  # first declaration) -- the facts of a name are in force in source order
  # (Environment::_sited_record), so a named definition below a BEGIN-time
  # install decides every call below it (%p-detect-compare), and a forward
  # declaration's definition further down is that definition.
  my (%last, %doc);
  for my $s (@{ $env->get_declared_subs || [] }) {
    my $name = $s->{name} // next;
    my $k = ($s->{package} // 'main') . "\0$name";
    $doc{$k} //= $s->{doc};
    next if defined $doc{$k} && defined $s->{doc} && $doc{$k} != $s->{doc};
    my $l = $s->{pos} ? $s->{pos}[0] : 0;
    $last{$k} = $l if !defined $last{$k} || $l > $last{$k};
  }
  for my $s (@{ $env->get_declared_subs || [] }) {
    my $name = $s->{name} // next;
    my $pkg  = $s->{package} // 'main';
    $def->($pkg, $name, $env->raw_prototype($name), $last{"$pkg\0$name"});
  }
  my $per = $env->pkg_prototypes;
  for my $name (sort keys %$per) {
    for my $pkg (sort keys %{ $per->{$name} }) {
      my $rec = $per->{$name}{$pkg};
      next if ref($rec) ne 'HASH' || $rec->{from_module}
              || $env->is_builtin_seed_record($name, $rec);
      $def->($pkg, $name, $rec, $rec->{at} && $rec->{at}{pos} ? $rec->{at}{pos}[0] : 0);
    }
  }
  my $unit = $self->_detect_unit_name;
  # A unit compiled under --ask-perl-about-imports says so (s552a): T, or the
  # modules its =LIST named, whose imported subs the runtime's report then
  # points at no flag for.  Written only then, so a default unit's form is
  # the form of before.
  my $s = Pl::AskPerl::setting();
  my $asked = !defined $s ? ''
            : !ref $s     ? ' t'
            : " '(" . join(' ', map { $q->($_) } sort keys %$s) . ')';
  return "(pcl::p-eval-always (pcl::p-detect-table " . $q->($unit) . "\n '(" . join("\n   ", @c) . ")\n '("
       . join("\n   ", @d) . ")$asked))";
}

# T-A1 (docs/v2-transfer-plan.md): is this top-level statement a bare block
# whose direct children include `package` statements?  Returns the block's
# significant children for flattening, or undef when the block must stay a
# single statement (its nested `package` then dies in _lower_stmt →
# whole-file v1, exactly as before this feature).
#
# Refusals — all conservative, cost is only the v2 lowering, never
# correctness:
#   - labeled block (a label makes it a by-name loop-control target);
#   - `last`/`next`/`redo`/`goto` that could target the block itself: any
#     LABELED one anywhere in the subtree, or an unlabeled one with no
#     intervening loop compound / sub body between it and the block — a
#     bare block IS a one-iteration loop in Perl, and flattening dissolves
#     the (block nil) exit that v1 gives loop control to land on;
#   - a direct-child `local` (its restore scope is the block end, which
#     flattening dissolves; deeper `local`s keep their own inner blocks).
sub _flattenable_pkg_block {
  my ($self, $child) = @_;
  return undef unless $child->isa('PPI::Statement::Compound');
  my @k = $child->schildren;
  return undef unless @k == 1 && $k[0]->isa('PPI::Structure::Block');
  my $block = $k[0];
  my @inner = grep { $_->significant } $block->children;
  return undef unless grep { $_->isa('PPI::Statement::Package') } @inner;
  return undef if grep { $self->_is_local_stmt($_) } @inner;
  return undef unless _block_exit_free($block, $self->split_oversized_blocks);
  # the second attempt dissolves no block that is a match scope (see below)
  return undef if $self->split_oversized_blocks && _block_writes_match($block);
  return \@inner;
}

# Could a statement AT BLOCK's OWN LEVEL write the match variables?  Every
# block perl leaves restores them (#684, s550b: p-match-scope), so a block the
# #6154 split dissolves -- its statements spliced into the top level -- must
# not hold a writer whose capture perl would put back at the block's end.  The
# split is decided BEFORE lowering, so this reads tokens, not the lowered
# forms Pl::Manifest::match_scope_facts reads, and it over-reads: a match /
# substitution token or a `=~` / `!~` anywhere in BLOCK counts -- a condition
# or a foreach LIST of a nested compound included -- except inside a sub body
# (its frame is a scope) or a nested compound's own BLOCK (lowered as itself,
# it keeps its own p-match-scope).  An over-read only leaves the block whole:
# the unit is then refused as on the first attempt.
sub _block_writes_match {
  my ($block) = @_;
  my $hit = $block->find_first(sub {
    my $x = $_[1];
    return undef if $x->isa('PPI::Statement::Sub');
    if ($x->isa('PPI::Structure::Block') && $x != $block) {
      my $p = $x->sprevious_sibling;
      return undef if $p && $p->isa('PPI::Token::Word') && $p->content eq 'sub';
      return undef if $x->parent->isa('PPI::Statement::Compound');
    }
    return 1 if $x->isa('PPI::Token::Regexp::Match')
      || $x->isa('PPI::Token::Regexp::Substitute')
      || ($x->isa('PPI::Token::Operator') && $x->content =~ /\A[=!]~\z/);
    return 0;
  });
  return $hit ? 1 : 0;
}

# Can no `last` / `next` / `redo` / `goto` in BLOCK target BLOCK itself?  (A
# bare block IS a one-iteration loop: dissolving it -- T-A1 flattening, the
# #6154 split -- removes the exit loop control lands on.)  A labeled one
# anywhere refuses; an unlabeled one is safe under a real loop or a sub body.
# PRECISE (the #6154 split's second attempt only, so no unit that compiles
# today changes): a LABELED `last` / `next` / `redo` names a labeled loop and
# can never land on an unlabeled block, and `next if COND` is an unlabeled one
# with a modifier (the default reading takes the modifier word for a label);
# a `goto` still refuses.
my %STMT_MODIFIER = map { $_ => 1 } qw(if unless while until for foreach);
sub _block_exit_free {
  my ($block, $precise) = @_;
  for my $br (@{ $block->find('PPI::Statement::Break') || [] }) {
    my @bk = $br->schildren;
    next unless @bk && $bk[0]->isa('PPI::Token::Word')
      && $bk[0]->content =~ /^(?:last|next|redo|goto)$/;
    my $word2 = @bk > 1 && $bk[1]->isa('PPI::Token::Word');
    if ($precise) {
      return 0 if $bk[0]->content eq 'goto';
      next if $word2 && !$STMT_MODIFIER{ $bk[1]->content };         # labeled
    } else {
      return 0 if $word2;                                             # labeled
    }
    my $safe = 0;
    for (my $p = $br->parent; $p && $p != $block; $p = $p->parent) {
      if ($p->isa('PPI::Statement::Sub')) { $safe = 1; last }     # named sub body
      if ($p->isa('PPI::Statement::Compound')
          && ($p->type // '') =~ /^(?:for|foreach|while|until)$/) {
        $safe = 1; last;                                          # real loop
      }
      if ($p->isa('PPI::Structure::Block')) {
        my $prev = $p->sprevious_sibling;                          # anon sub body
        if ($prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub') {
          $safe = 1; last;
        }
      }
    }
    return 0 unless $safe;
  }
  return 1;
}

# The flatten refusal's question (s296; asked through the BINDER since 1c
# port 3, s535a): does a my/state at the pkg-block's own statement level
# (embedded ones included -- `tie my $y, …`) name a lexical that, right after
# the block, is a my/state declared BEFORE it and still USED after it -- the
# file lexical the flattened block's declaration would sit beside (state.t's
# countfetches block)?  Exact by the binder's pad: a same-name GLOBAL after
# the block, a different sigil, or a lexical never used again do not refuse.
# No string-eval conservatism: an eval mention after the block is what the
# rename's eval alias handles under flattening (eval.t's DB/Eval1 blocks).
sub _pkgblock_shadows_file_lexical {
  my ($self, $child) = @_;
  my ($block) = grep { $_->isa('PPI::Structure::Block') } $child->schildren;
  return 0 unless $block;
  my ($bd, $z);
  for my $d (_decl_syms_under($block, sub_bounds => 1, plain => 1)) {
    if (!$bd) {
      $bd = Pl::Binder::for_span($self, $child)
        or die "PCL internal: the span pass has no binder for this document\n";
      my $r = $bd->ord_range($child, $child)
        or die "PCL internal: the binder does not hold `" . substr($child->content, 0, 60) . "`\n";
      $z = $r->[1];
    }
    my $b = $bd->binding_after($child, $d->[1]->content) or next;
    next unless $b->{kind} eq 'my' || $b->{kind} eq 'state';
    return 1 if grep { $_->{ord} > $z } $bd->uses_of($b);
  }
  return 0;
}

# Reset the shared Environment's notion of the current package to a segment's
# package (v1's statement-form `package` pushes with no pop — same effect).
sub _set_cur_package {
  my ($self, $pkg) = @_;
  $self->environment->package_stack(['main']);
  $self->environment->reader_package($pkg);   # the section's in-package (#4085)
  return if $pkg eq 'main';
  $self->environment->push_package($pkg);
  $self->environment->add_package($pkg);
}

# Is this Symbol token the variable being DECLARED by an enclosing
# my/state/our (the declarator), rather than a use of it?
# `local` DECLARES NOTHING (task #4866, s540c): it saves and restores a
# variable that already exists, and the binder resolves its operand like any
# use.  `local $x` can only name a package variable (a lexical one is perl's
# compile error), but `local $h{k}` / `local $a[0]` / `local @h{...}` name an
# ELEMENT of whatever %h / @a is in scope -- a file lexical included.  Counted
# as a declarator, that symbol was the one use a promoted file lexical's
# rename skipped: the `local` saved and restored the ORIGINAL-name cell while
# every other use read the renamed one (every Try::Tiny `finally` block got
# an empty @_).
sub _symbol_is_declarator {
  my ($self, $sym) = @_;
  my $kw_rx = qr/^(?:my|state|our)$/;
  # Expression-embedded declaration (`open my $fh, …`, `func(my $x)`,
  # `foreach my $i`): the declarator keyword is the symbol's immediately
  # preceding significant sibling — there is no Statement::Variable wrapper
  # for the statement-walk below to find (M2, scalar.t's false span hits).
  my $prev = $sym->sprevious_sibling;
  return 1 if $prev && $prev->isa('PPI::Token::Word')
    && $prev->content =~ $kw_rx;
  my $stmt = $sym;
  $stmt = $stmt->parent while $stmt && !$stmt->isa('PPI::Statement');
  # The contents of `my (LIST)`'s parens parse as a nested
  # Statement::Expression — the walk above stops there and the
  # Statement::Variable test below failed for EVERY list-decl symbol
  # (caller.t's `my ($pkg, $file, $line) = caller` gated the file).
  # Climb through Expression wrappers to the enclosing statement.
  # EXACT class match: PPI::Statement::Variable ISA Statement::Expression,
  # so an isa() climb would walk OUT of genuine decl statements (that bug
  # gated do.t/each.t/vec.t/sprintf2.t when first tried with isa).
  while ($stmt && ref($stmt) eq q{PPI::Statement::Expression}) {
    my $p = $stmt->parent or last;
    $p = $p->parent while $p && !$p->isa(q{PPI::Statement});
    last unless $p;
    $stmt = $p;
  }
  return 0 unless $stmt && $stmt->isa('PPI::Statement::Variable');
  my $kw = ($stmt->schildren)[0];
  return 0 unless $kw && $kw->isa('PPI::Token::Word')
    && $kw->content =~ $kw_rx;
  # WHICH tokens the statement declares is _declarator_syms' question, not a
  # second hand-rolled walk (rule 11).  The old "every Symbol before the
  # top-level `=`" loop answered YES for every argument of
  # `open(my $f, "<", $p)` — PPI wraps that paren list in a
  # Statement::Variable, there is no `=` to stop at, and `$p` is a USE (#593).
  return scalar grep { $_ == $sym } _declarator_syms($stmt);
}

# THE my/state declaration walk (#387 family 5, s413) — the one copy of what
# eight predicates each hand-rolled: find every `my`/`state` word under $root,
# locate its nearest enclosing Block AT OR BELOW $root, take the declarator
# symbol(s) after the word (`my $x` → the Symbol; `my ($p, $q)` → the Symbols
# in the List; anything else → none).  Returns [$word, $sym, $block] triples
# in document order; $block is undef when no Block lies between $word and
# $root (and $root is not itself a Block).  %opt:
#   words  => 'my' | 'state' | 'my|state' (default: both)
#   nested => 1 reports every declaration under $root (the rename blockers
#             count re-shadows); 0 (default) SKIPS a declaration whose
#             enclosing block is strictly below $root — it belongs to that
#             block, not to $root's scope.
#   sub_bounds => 1 also treats a PPI::Statement::Sub strictly below $root
#             as a nesting boundary (the pkg-block shadow test).
#   plain  => 1 keeps only `[$@%]\w+` symbols (drops `${...}` spellings).
# One walk per call — the census's "no new scope walk" rule: every caller
# below replaced its own find()+climb with this one, none added a second.
sub _decl_syms_under {
  my ($root, %opt) = @_;
  my $words = $opt{words} // 'my|state';
  my $rx    = qr/^(?:$words)$/;
  my @out;
  for my $w (@{ $root->find(sub { $_[1]->isa('PPI::Token::Word')
                                  && $_[1]->content =~ $rx }) || [] }) {
    my ($p, $block, $deep) = ($w->parent, undef, 0);
    while ($p) {
      if ($p->isa('PPI::Structure::Block')) { $block = $p; last }
      last if $p == $root;
      $deep = 1, last if $opt{sub_bounds} && $p->isa('PPI::Statement::Sub');
      $p = $p->parent;
    }
    $deep = 1 if $block && $block != $root;
    next if $deep && !$opt{nested};
    # `my \$x` declares $x (#332, the declared-reference spelling)
    my $nx = Pl::PExpr::TokenUtils::declarator_operand($w) or next;
    my @syms = $nx->isa('PPI::Token::Symbol')   ? ($nx)
             : $nx->isa('PPI::Structure::List') ? @{ $nx->find('PPI::Token::Symbol') || [] }
             : ();
    @syms = grep { $_->content =~ /^[\$\@\%]\w+$/ } @syms if $opt{plain};
    push @out, map { [$w, $_, $block] } @syms;
  }
  return @out;
}

# Does a my / our / local / state among ELEMS (a statement's significant
# children, or a slice of them) declare AT THEIR LEVEL -- i.e. not inside a
# nested block (a `do {}`, an anon sub, a map / grep / sort / eval block),
# where it is scoped to that block and cannot be a self-reference of the
# enclosing initializer (#3404: `my @n = my @t = (1, do { my $x = 2; $x })`
# refused the whole file on a TEXT match)?  The nested-block climb is
# _decl_syms_under's; a top-level declarator word is answered here.
sub _elems_declare_at_level { return _elems_decl_at_level('my|our|local|state', @_) }

# The same question for the declarator words WORDS ('my', 'our|local|state').
sub _elems_decl_at_level {
  my ($words, @elems) = @_;
  for my $e (@elems) {
    return 1 if $e->isa('PPI::Token::Word')
             && $e->content =~ /^(?:$words)$/;
    next if !$e->isa('PPI::Node') || $e->isa('PPI::Structure::Block');
    return 1 if _decl_syms_under($e, words => $words);
  }
  return 0;
}

# The NAMES a `my` among ELEMS declares at their level (#3452), in document
# order -- the symbol after a top-level `my` word, else _decl_syms_under's
# non-nested answers.  A non-plain spelling (`my ${...}`) is returned as is,
# so a caller can refuse it.
sub _elems_my_names_at_level {
  my @out;
  for my $e (@_) {
    if ($e->isa('PPI::Token::Word') && $e->content eq 'my') {
      my $nx = $e->snext_sibling or next;
      push @out, map { $_->content }
                 $nx->isa('PPI::Token::Symbol')   ? ($nx)
               : $nx->isa('PPI::Structure::List') ? @{ $nx->find('PPI::Token::Symbol') || [] }
               : ();
      next;
    }
    next if !$e->isa('PPI::Node') || $e->isa('PPI::Structure::Block');
    push @out, map { $_->[1]->content } _decl_syms_under($e, words => 'my');
  }
  return @out;
}

# THE PARAMETER NAMES A SIGNATURE DECLARES (task #454).  perl desugars
# `sub f ($x, $y = 5) {…}` to declarations INSIDE the sub — `my $x = $_[0]`
# and so on — so a signature parameter shadows a same-named outer lexical for
# the whole body, exactly like a leading `my` in the block.  Two scope
# questions were blind to that, and they are the detector/rewriter pair the
# project keeps ONE resolver for: `_check_sub_captures` (may this sub see the
# file lexical?) scans the BLOCK, and a signature is not in the block;
# the renamers' shadow test (must this use be renamed with the file lexical?)
# walked the Statement::Sub's preceding siblings, of which the signature is
# one.  Both asked THIS; both ask the binder since 1c ports 2-3 (s533d,
# s535a), whose _proto_params reads this text.
#
# PPI hands the signature over as a `PPI::Token::Prototype` — one TOKEN whose
# content is the source text — for the feature-signatures spelling as well as
# for a real prototype, which is why the discriminator here is textual, like
# `_is_pure_prototype`'s and `parse_prototype_or_signature`'s: a sigil followed
# by an identifier character means named parameters.
#
# ONLY THE PARAMETER NAMES, and that is the whole subtlety: a DEFAULT is an
# expression evaluated in the sub, so `my $y = 5; sub f ($x = $y) {…}` really
# does capture `$y`.  So the split is top-level commas only (a default may
# contain a call with its own commas) and each part contributes just its
# LEADING symbol.
sub _signature_param_canons {
  my ($text) = @_;
  return () unless defined $text;
  return () unless Pl::Parser::proto_text_has_named_params($text);
  my @canon;
  for my $p (_signature_parts($text)) {
    push @canon, $1 if $p =~ /^\s*([\$\@\%]\w+)/;
  }
  return @canon;
}

# The parts of a signature's TEXT, its `(…)` wrapper stripped: the one split is
# Pl::Parser::signature_parts (a default may carry commas of its own, in a call
# or in a quote: `sub f ($x = g(1,2), $y = ', ')` is TWO parts).
sub _signature_parts {
  my ($text) = @_;
  return () unless defined $text;
  (my $inner = $text) =~ s/^\s*\(\s*//;
  $inner =~ s/\s*\)\s*$//;
  return Pl::Parser::signature_parts($inner);
}

# Each part as [ parameter canon | undef, DEFAULT expression text | undef ].
# The three default operators are perl's own (`=`, `//=`, `||=` — the set
# Pl::Parser::_signature_param_specs reads); anything else means no default.
sub _signature_part_defaults {
  my ($text) = @_;
  my @out;
  for my $p (_signature_parts($text)) {
    my ($canon, $rest) = (undef, $p);
    if ($p =~ /^\s*([\$\@\%]\w+)(.*)$/s) { ($canon, $rest) = ($1, $2) }
    my $default;
    if    ($rest =~ m{^\s*(?://=|\|\|=)\s*(.*)$}s) { $default = $1 }
    elsif ($rest =~ m{^\s*=\s*(.*)$}s)             { $default = $1 }
    push @out, [$canon, $default];
  }
  return @out;
}

# #4545: a signature PPI handed over as ONE token (Token::Prototype -- the
# feature pragma on the sub's own line, #455) keeps its DEFAULTS as code
# inside the token's TEXT, where no Symbol-token rewrite reaches, so a rename
# of a variable a default reads rewrites the text: each part's default (never
# a parameter NAME), up to the part that declares the name itself (a later
# default sees that parameter -- Binder::_proto_params' `%left`), the default
# re-parsed as a fragment so that a Symbol, a `${x}` brace and interpolated
# text follow the rename and a single-quoted string does not.  Only a token
# that IS a signature where it stands (the binder's reading, head_is_signature);
# the caller decides that the default's name is the binding it renames.
# Returns 1 when the token was rewritten (0 = the text is unchanged).
sub _rename_in_proto_defaults {
  my ($self, $proto, $old, $new) = @_;
  my $text = $self->_proto_defaults_renamed($proto, $old, $new);
  return 0 unless defined $text;
  $proto->set_content($text);
  return 1;
}

# The reading above WITHOUT the store: the token's text with every use of
# $old in its defaults renamed to $new, or undef when no default uses $old.
# It is also THE test of whether a Prototype token is a use of $old at all
# (#5310): a rename pass offers the token to its scope predicate only when
# this answers, never because the name is a SUBSTRING of the text -- `(bar)`
# names no `$r` (a prototype of letters names no variable), and in
# `($a, $b = $a)` both `$a` are the PARAMETER (its declaration, and a later
# default that sees it): the binder records neither as a use of an outer
# `$a` (Binder::_proto_default_refs' `%left`), so the requalifier's question
# about them had no answer and died.
sub _proto_defaults_renamed {
  my ($self, $proto, $old, $new) = @_;
  my $text = $proto->content;
  return undef unless index($text, substr($old, 1)) >= 0;
  return undef unless $proto->parent && $proto->parent->isa('PPI::Statement::Sub')
    && $self->fallback_parser->head_is_signature($text, $proto->parent);
  my ($open, $close) = $text =~ /\A(\s*\(\s*).*?(\s*\)\s*)\z/s or return undef;
  my $interp_fix = _interp_fixer($old, substr($new, 1));
  my $none = sub { 0 };
  my ($n, @out) = (0);
  my $mine = 1;
  for my $part (_signature_parts($text)) {
    my ($head, $default) = $part =~ m{\A(\s*[\$\@\%]\w+\s*(?://=|\|\|=|=)\s*)(.*)\z}s;
    if ($mine && defined $default && length $default) {
      my $frag = Pl::Parser::fragment_doc($default)
        or die "PCL internal: cannot re-parse the signature default `$default`\n";
      my $before = $frag->serialize;
      _rename_use_token($_, $old, $new, $interp_fix, $none) for $frag->tokens;
      for my $p (@{ _brace_name_refs($frag) }) {
        $p->[0]->set_content(substr($new, 1)) if $p->[1] eq $old;
      }
      my $after = $frag->serialize;
      if ($after ne $before) { $part = $head . $after; $n++ }
    }
    $mine = 0 if $part =~ /\A\s*\Q$old\E\b/;
    push @out, $part;
  }
  return $n ? $open . join(',', @out) . $close : undef;
}

sub _is_signature_node {
  my ($n) = @_;
  return ref($n) && ($n->isa('PPI::Structure::Signature')
                  || $n->isa('PPI::Token::Prototype')) ? 1 : 0;
}

# Bare names (sigil stripped) of my/state-declared vars among the given
# TOP-LEVEL statements, added to %$live.  `our`/`local` are skipped — they
# name package vars, which resolve per-package.  When $canons is given, also
# records the sigil-qualified canonical symbols per bare name
# ($canons->{bare}{'$x'} = 1) — the capture gates use this to test only the
# DECLARED variables: a file `my @x` must not gate on a sub that touches only
# the package global $x (bare-name text matching conflated them — my.t).
# (Pl::Stmt::lead_decl_with_expr_tail -- moved there with its notes, s533a)

sub _collect_lexical_names {
  my ($self, $stmts, $live, $canons) = @_;
  my $add = sub {
    my ($canon) = @_;
    my $bare = substr($canon, 1);
    $live->{$bare} = 1;
    $canons->{$bare}{$canon} = 1 if $canons;
  };
  for my $stmt (@$stmts) {
    next unless ref $stmt && $stmt->isa('PPI::Statement::Variable');
    my $kw = ($stmt->schildren)[0];
    next unless $kw && $kw->isa('PPI::Token::Word') && $kw->content =~ /^(?:my|state)$/;
    my ($n)    = $self->_single_scalar_decl($stmt);
    my ($vars) = $self->_multi_decl($stmt);
    if ($n)        { $add->($n) }
    elsif ($vars)  { $add->($_) for @$vars }
    elsif (defined(my $lead = _lead_decl_with_expr_tail($stmt))) { $add->($lead) }
    else {
      # Unrecognized declaration shape — take every symbol conservatively.
      my $syms = $stmt->find('PPI::Token::Symbol') || [];
      $add->($_->content)
        for grep { $_->content =~ /^[\$\@\%]\w+$/ } @$syms;
    }
  }
}

# Named top-level subs are HOISTED into the definitions bucket, OUTSIDE the
# nested `let`s that bind the file's my-lexicals — a sub body that captures
# one would compile a free (→ unbound) symbol.  v1 defvar's file lexicals, so
# the capture works there → die → whole-file v1 fallback.  (Anonymous subs
# are fine: they are lowered in place, inside the lets.)  Conservative text
# scan: a sub that re-declares the same name with its own `my` also dies —
# that only costs the v2 lowering, never correctness.
# (Pl::Stmt::proto_or_sig_str -- moved there with its notes, s533a)

# A PURE old-style prototype (`($;$)`, `(&@)`, `()`) never binds parameters —
# the body is a plain @_-consuming body, identical to a prototype-less sub's
# (v1's _process_sub_statement skips ALL params when is_proto).  Only a
# SIGNATURE (named params: `($x, $y = 5)`) needs v1's binding/default/arity
# machinery, so only signatures keep the v1 fallback (task #126: v1's
# _wrap_runtime_labels loses the goto tagbody in t/test.pl's
# `sub watchdog ($;$)`; the v2-native lowering handles the same body
# correctly).  The discriminator mirrors parse_prototype_or_signature's
# is_proto test — this PPI tokenizes both shapes as Token::Prototype, so the
# test is textual: a sigil followed by an identifier char means named params.
# A real PPI::Structure::Signature (feature-signatures parse) is never pure,
# even for anonymous shapes like `($)` — those carry arity checks.
sub _is_pure_prototype {
  my ($self, $sub) = @_;
  return 0 if grep { $_->isa('PPI::Structure::Signature') } $sub->children;
  my $p = $sub->prototype;
  return 0 unless defined $p;
  # Where the sub's position makes the head a signature (#2872), `($)` is
  # an unnamed parameter with an arity check, never a pure prototype.
  # A NAMED parameter in a head that is no signature is an (illegal) prototype
  # too: perl binds nothing, the body's names are globals (#6848).
  return !$self->fallback_parser->head_is_signature($p, $sub);
}

# (The s280 `_check_interp_postderef` gate was removed in s299: postderef_qq
# interpolation is now implemented in Pl/PExpr/StringInterpolation.pm —
# lexically feature-scoped, shared by both pipelines.)

# DOES THIS SUB CAPTURE THE OUTER BARE NAME $bare?  The one question the
# capture consumers share -- the file-lexical GATE (`_check_sub_captures`),
# the PROMOTER's test (`_captured_in_subs`) and the nested-sub hoist gate
# (`_hoist_nested_sub`) -- asked of the WHOLE Statement::Sub, so its
# SIGNATURE is in range: a DEFAULT is an expression evaluated inside the sub
# (`my $y = 5; sub f ($x = $y) { $x }` captures $y, #485) and a PARAMETER is
# the sub's own declaration (a body `$x` is the parameter, #454) -- both are
# the binder's records, positional like perl's pad (a default sees the
# parameters to its LEFT only).  Since s533d (1c port 2) the binder answers
# (`_binder_captures_name`); the textual signature scan and its per-canon
# patterns are gone.
sub _sub_captures_name {
  my ($self, $sub, $bare, $canons) = @_;
  return $self->_binder_captures_name($sub, $bare, $canons);
}

sub _check_sub_captures {
  my ($self, $stmts) = @_;
  my (%lex, %canons);
  $self->_collect_lexical_names($stmts, \%lex, \%canons);
  return unless %lex;
  for my $child (@$stmts) {
    # BEGIN/END/CHECK/UNITCHECK/INIT blocks are hoisted to compile time
    # (eval-when, via v1's p-BEGIN) OUTSIDE the runtime `let`s, so a file `my`
    # var they reference is unbound there.  v1 defvar's file lexicals for exactly
    # this compile-time visibility (CLAUDE.md §3) → die → whole-file v1.
    if ($child->isa('PPI::Statement::Scheduled') && $child->block) {
      for my $bare (sort keys %lex) {
        my $open = $self->_unpromoted_canons($canons{$bare}) or next;
        die "Parser2 TODO: file lexical '$bare' referenced in a "
            . $child->type . " block\n"
          if $self->_block_captures_name($child->block, $bare, $open);
      }
      next;
    }
    next unless $child->isa('PPI::Statement::Sub') && $child->name && $child->block
      && !$child->isa('PPI::Statement::Scheduled');
    for my $bare (sort keys %lex) {
      # W5: a variable already rewritten to a package-level cell is
      # legitimately captured — the hoisted sub and in-place code share the
      # one defvar'd box, so it must NOT gate (_unpromoted_canons).
      my $open = $self->_unpromoted_canons($canons{$bare}) or next;
      # Block AND signature, through the one resolver (#454 + #485).
      die "Parser2 TODO: file lexical '$bare' captured by sub " . $child->name . "\n"
        if $self->_sub_captures_name($child, $bare, $open);
    }
  }
}

# The capture gates' waiver, SIGIL-EXACT (#6041): of one bare name's declared
# canons ({'$x' => 1, '%x' => 1}), the ones NOT promoted to a package-level
# cell -- undef when every one is.  A promotion records its canon in
# _file_lex_renamed: the identity cell under the source name (`%x`), the
# mangle under the new one (`%x__file__N`, which the gates then collect as its
# own bare name).  `$x`, `@x` and `%x` are three variables and three CL
# symbols (#3061), and the promoter decides each on its own; the waiver used
# to skip the bare name when ANY of its sigils was promoted -- right only
# while an identity promotion required the bare name to be declared once
# file-wide -- so a captured, unpromoted sibling of another sigil would have
# passed the gate unbound.
sub _unpromoted_canons {
  my ($self, $canons) = @_;
  my %open = map { $_ => 1 } grep { !$self->{_file_lex_renamed}{$_} } keys %{ $canons || {} };
  return %open ? \%open : undef;
}

# THE CAPTURE QUESTION ON THE BINDER (s533d, 1c port 2): does $node (a sub
# body, a whole Statement::Sub with its signature, a Token::Prototype, any
# block) read $bare (one of the canons in $canons when given) through a
# lexical declared outside it -- pad_findlex's OUTER entries, plus, where the
# node runs a string eval, the names its literal texts mention (the
# string-eval CV fact, Pl::Binder::captures_name).  RULE 12: a node the
# binder holds no record of DIES -- a guess here is a silently unbound or
# silently shared variable.
sub _binder_captures_name {
  my ($self, $node, $bare, $canons) = @_;
  my $b = Pl::Binder::for_captures($self, $node);
  my ($v, $kind) = $b ? $b->captures_name($node, $bare, $canons, eval => 1) : (0, 'no-binder');
  die "PCL internal: the binder holds no record of the block at line "
    . (eval { $node->line_number } // '?') . " ($kind) -- the capture question about"
    . " '$bare' cannot be answered\n" if $kind =~ /^no-(?:range|binder|record)$/;
  return $v;
}

# THE BLOCK FORM of the capture question: a sub BODY, an anonymous sub's
# block, a block inside an initializer (`_init_reads_scalar`).
# The same binder query as `_sub_captures_name`
# over the block's range.  (s533d: this replaced `_block_captures_name_0`, a
# private scope walk with two loops and per-canon TEXT patterns that missed a
# `my` nested in a call's argument list (#3802) and counted a later `my` as
# visible in an earlier sub (#3806).)
sub _block_captures_name {
  my ($self, $block, $bare, $canons) = @_;
  return $self->_binder_captures_name($block, $bare, $canons);
}

# Shared fact scan for the W5/W10 lexical-rename passes.  Accumulates into
# $f (so callers can scan one segment or the whole file):
#   decl_count{bare}   — count of my/state declarations of the bare name;
#   scalar_decl{bare}  — the `my $x` single-scalar declaration STATEMENTS
#                        outside named subs (rename candidates);
#   disq{bare}         — names unrenameable by Symbol-token content: used in
#                        array/hash family form (@x, %x, $#x, $x[…], $x{…})
#                        or interpolated in a string/regex/heredoc.
# Every STATEMENT in a fact set that declares the scalar `$bare` as its own
# lexical: the single-scalar form (`my $x [= …]`, recorded in scalar_decl) and
# the plain LIST form (`my ($x, $y)`, recorded per name in mlist_decl).  perl
# declares each name in a list form exactly as the single form does, and the
# span rename touches ONE symbol inside the declaring statement either way, so
# for that pass the two shapes are interchangeable — which is why they are
# merged HERE rather than by conflating the two facts (the capture-promotion
# pass reads them separately on purpose: it promotes per CANON and needs the
# sigil-carrying name, and it would otherwise process a list decl twice).
#
# This is #314 family F-D: without it `my ($fetch, $store) = (0, 0);` gave
# `sdecls=0 dc=1` — the declaration counted, but no statement was found to
# rename — so a package-spanning list-form lexical refused and the CHECKER
# killed the whole file (io/shm.t, op/taint.t).
sub _scalar_decl_stmts {
  my ($facts, $bare) = @_;
  return [ @{ $facts->{scalar_decl}{$bare} || [] },
           map  { $_->[0] }
           grep { $_->[1] =~ /^\$/ }
           @{ $facts->{mlist_decl}{$bare} || [] } ];
}

sub _scan_lex_facts {
  my ($self, $stmts, $f) = @_;
  $f->{$_} //= {} for qw(decl_count canon_decl_count scalar_decl disq
                         container_decl interp family mlist_decl);
  for my $stmt (@$stmts) {
    my @vstmts = $stmt->isa('PPI::Statement::Variable') ? ($stmt) : ();
    push @vstmts, @{ $stmt->find('PPI::Statement::Variable') || [] };
    for my $v (@vstmts) {
      my $kw = ($v->schildren)[0];
      next unless $kw && $kw->isa('PPI::Token::Word') && $kw->content =~ /^(?:my|state)$/;
      for my $dn ($self->_declared_names($v)) {
        (my $bare = $dn) =~ s/^[\$\@\%]//;
        $f->{decl_count}{$bare}++;
        # Sigil-exact count: `my @x` and `my $x` are different variables AND
        # different CL symbols — the container span path's file-uniqueness
        # rule needs the count of THIS canon only (nested shadows included).
        $f->{canon_decl_count}{$dn}++;
      }
      my ($name) = $self->_single_scalar_decl($v);
      if ($name && $kw->content eq 'my') {
        (my $bare = $name) =~ s/^\$//;
        push @{ $f->{scalar_decl}{$bare} }, $v;
      }
      # A single-container `my %h` / `my @a` [= INIT] is a promotion candidate
      # — recorded WITH its sigil-carrying symbol so the sigil-aware rewrite
      # can follow element/whole/slice uses to the new name, and with its
      # has-init flag (the SPAN pass still refuses init'd decls; the capture
      # promotion lowers the init as a write-through assignment).
      my ($cvars, $chas_init) = $self->_multi_decl($v);
      if ($cvars && @$cvars == 1 && $cvars->[0] =~ /^[\@\%]\w+$/
          && $kw->content eq 'my') {
        (my $bare = $cvars->[0]) =~ s/^[\@\%]//;
        push @{ $f->{container_decl}{$bare} }, [$v, $cvars->[0], $chas_init];
      }
      # A list decl of plain names `my ($a, @b, %c) [= INIT]`: each name is
      # its own per-name promotion candidate, recorded with its canonical
      # (sigil-carrying) symbol (push.t's `my ($first,$second)=…;
      # sub two_things { ($first,$second) }`; undef.t's `my (%hash,%mirror)`).
      # The ONE-element spelling `my ($x) = @_;` is the SAME declaration with
      # the same promotion, and it used to fall between every branch here: it
      # is not _single_scalar_decl's shape (a list assignment), the container
      # branch above wants a [@%] sigil, and this one wanted two names — so
      # the promoter never saw the commonest way a sub takes a parameter, and
      # a nested named sub capturing it killed the whole FILE with "lexical
      # 'x' possibly captured".  `my ($x, $y) = @_` two lines away promoted
      # fine (#377; the N=1-is-the-N=k rule again, cf. #267).  The single
      # CONTAINER spelling `my (@a) = …` stays the container branch's.
      if ($cvars && !(grep { !/^[\$\@\%]\w+$/ } @$cvars)
          && $kw->content eq 'my'
          && (@$cvars > 1 || $cvars->[0] =~ /^\$/)) {
        for my $mv (@$cvars) {
          (my $bare = $mv) =~ s/^[\$\@\%]//;
          push @{ $f->{mlist_decl}{$bare} }, [$v, $mv];
        }
      }
      # NOTE (M-D): decls INSIDE named subs are candidates too — a nested
      # named sub capturing an enclosing sub's lexical needs the same
      # promotion (index.t's tie-handler STORE).  Harmless for ordinary sub
      # locals: promotion requires capture by a named sub inside the extent.
    }
    # Any symbol whose canonical form is @x / %x (incl. $x[…] / $x{…} element
    # access, whose ->symbol resolves to the container) disqualifies bare `x`.
    for my $s (@{ $stmt->find('PPI::Token::Symbol') || [] }) {
      my $canon = $s->symbol;
      (my $bare = $canon) =~ s/^[\$\@\%]//;
      if (substr($canon, 0, 1) ne '$') {
        $f->{disq}{$bare}   = 1;
        $f->{family}{$bare} = 1;   # family-form use, independent of interp
      }
    }
    for my $ai (@{ $stmt->find('PPI::Token::ArrayIndex') || [] }) {
      (my $bare = $ai->content) =~ s/^\$#//;
      $f->{disq}{$bare}   = 1;
      $f->{family}{$bare} = 1;
    }
    # A name INTERPOLATED inside a string/regex/heredoc is not a Symbol token,
    # so a token rewrite can't reach it.  Recorded in BOTH `disq` (the scalar
    # path's blanket blocker) and `interp` (the container path, which treats
    # container-family uses as renameable and so cannot use `disq` — it checks
    # interpolation on its own).
    my %ih;
    _interp_names($stmt, \%ih);
    for my $n (keys %ih) { $f->{disq}{$n} = 1; $f->{interp}{$n} = 1; }
    # A CONTAINER also interpolates as @x / @{x} / @x{…} — NOT caught by the
    # scalar-sigil scan above, and a token rewrite cannot reach inside a string.
    # Record it in `interp` (the container-promotion guard) so a name used that
    # way is never renamed; leave `disq` (the scalar guard) untouched so the
    # scalar path's behaviour — and its byte-for-byte output — is unchanged.
    my %ah;
    _interp_names($stmt, \%ah, '\@');
    for my $n (keys %ah) { $f->{interp}{$n} = 1 }
  }
}

# ── #470: the PACKAGE-GLOBAL SPELLING set ──────────────────────────────────
#
# Both promotion passes (_rename_spanning_lexicals and _promote_captured) have
# an IDENTITY branch: a lexical whose name has exactly ONE binding file-wide is
# promoted to the PLAIN package cell `$Pkg::name` instead of a fresh
# `$name__file__N`, because there is no sibling `let` for the defvar to poison
# and the unchanged name keeps interpolation, `${x}` and string eval resolving.
# That reasoning is about OTHER LEXICALS only; it forgot the package variable
# of the same name.  When the file also names THAT cell, the two are one
# variable here and two in Perl:
#
#     my $y = 7;  sub nm { $y }  print "[$main::y]";   # perl []  PCL [7]
#     my $y = 7;  sub nm { $y }  $main::y = 3;         # perl 7   PCL 3
#
# — a read that sees the lexical, and a write that clobbers it.  So the
# identity condition asks this set too, and a name in it takes the
# `$name__file__N` mangle exactly like the non-unique case (the mangle brings
# its eval guard with it, as the branch comments say).
#
# SIGIL-EXACT, like every other resolver in this file: `@main::a` names a
# different cell from `$a`.  The one exception is a GLOB mention (`*main::y`):
# a typeglob aliases every slot, so it marks all three sigils.
#
# NAME-based, not package-resolved.  `package Foo; my $y; … $main::y` is two
# cells in the emission and would be safe, but which package the promoted cell
# lands in depends on the declaring segment and on which pass promotes it,
# while over-refusing costs only a mangle — the general path.
#
# WHAT IT CANNOT SEE (accepted; docs/not-supported.md): a SYMBOLIC reference
# (`${"main::y"}`, `*{"y"}`), and the qualified BRACE spelling `${main::y}` in
# code (_brace_name_refs reads unqualified names only — those are the
# lexical's own).  Both are invisible to any static scan of the names.
sub _scan_pkg_global_spellings {
  my ($self, $segments) = @_;
  my %pg;
  # A canonical symbol carrying a package qualification: `$main::y`, `$::y`
  # (PPI and InterpScan both spell that with the empty package), `@main::a`
  # (from `$main::a[0]`), `%Foo::h`, `*main::gl`.
  my %qual;      # the QUALIFIED spellings alone (no `our`), for #3080
  my $QUAL = qr/^([\$\@\%\*\&])(?:\w+(?:::\w+)*)?::(\w+)$/;
  my $mark = sub {
    my ($sigil, $bare) = @_;
    my $q = @_ > 2;
    return if $sigil eq '&';                 # the CODE slot is not a variable
    if ($sigil eq q(*)) {
      for my $s (q($), q(@), q(%)) { $pg{$s . $bare} = 1; $qual{$s . $bare} = 1 if $q }
      return;
    }
    $pg{$sigil . $bare} = 1;
    $qual{$sigil . $bare} = 1 if $q;
  };
  for my $seg (@$segments) {
    for my $stmt (@{ $seg->{stmts} }) {
      next unless ref $stmt && $stmt->isa('PPI::Node');
      # `our $y` — an alias to the package variable under the BARE name.
      my @vs = $stmt->isa('PPI::Statement::Variable') ? ($stmt) : ();
      push @vs, @{ $stmt->find('PPI::Statement::Variable') || [] };
      for my $v (@vs) {
        my $kw = ($v->schildren)[0];
        next unless $kw && $kw->isa('PPI::Token::Word') && $kw->content eq 'our';
        for my $dn ($self->_declared_names($v)) {
          $mark->($1, $2) if $dn =~ /^([\$\@\%\*])(\w+)$/;
        }
      }
      # ONE token walk for the three token-level spellings.
      for my $t (@{ $stmt->find('PPI::Token') || [] }) {
        if ($t->isa('PPI::Token::Symbol')) {
          $mark->($1, $2, 1) if $t->symbol =~ $QUAL;
          next;
        }
        if ($t->isa('PPI::Token::ArrayIndex')) {     # `$#main::a`
          $mark->(q(@), $1, 1)
            if $t->content =~ /^\$\#(?:\w+(?:::\w+)*)?::(\w+)$/;
          next;
        }
        # The qualified spelling INTERPOLATED in a string/regex/heredoc — a
        # read of the same cell that no Symbol token covers.  Pl::InterpScan
        # is THE interpolation scanner (standing rule §8); its `canon` is
        # sigil-resolved ("$main::h{k}" → %main::h) and covers `$#`.
        my $txt = _interp_token_text($t);
        next unless defined $txt && index($txt, '::') >= 0;
        for my $e (@{ Pl::InterpScan::scan($txt) }) {
          my $c = $e->{canon};
          $mark->($1, $2, 1) if defined $c && $c =~ $QUAL;
        }
      }
    }
  }
  $self->{_file_qual_global} //= \%qual;     # the FIRST call's: the source
  return \%pg;
}

# May a file lexical promoted to a package cell keep its OWN name (the
# identity cell)?  Not when the file also spells the package variable of that
# canon (#470, `_file_pkg_global`), and never for an EXCEPTION-partition name
# (`$a` `$b` `@ARGV` `%ENV` ..., Pl::GlobalPartition): that symbol is the
# proclaimed special every package declares, which the sort lowering and the
# runtime bind by name -- and the exception rename (#296) then moves the
# declaration off it, so the identity cell's later-section uses read the
# special (#4547).  The ONE reading for the span renamer (scalars and
# containers) and the capture promoter.
sub _own_name_cell_ok {
  my ($self, $canon) = @_;
  return 0 if $self->{_file_pkg_global}{$canon};
  return Pl::GlobalPartition::is_exception_global($canon) ? 0 : 1;
}

# The last segment index in the same flattened-block run as segment $di (its
# blk tag), i.e. the extent a block-scoped `my` from $di stays live over.  For
# a file-level decl (no blk) the extent is all later segments.
sub _blk_extent {
  my ($segments, $di) = @_;
  my $blk = $segments->[$di]{blk};
  return $#$segments unless defined $blk;
  my $last = $di;
  $last++ while $last < $#$segments
    && defined $segments->[$last + 1]{blk}
    && $segments->[$last + 1]{blk} == $blk;
  return $last;
}

# Declarations of bare name $bare among a segment's statements that must count
# against the span-rename's "sole binding in its extent" rule (M3):
#   - a decl at the segment's TOP LEVEL (same scope level as the span decl:
#     a genuine same-level re-binding);
#   - a decl in a Compound statement's HEAD (`foreach my $x`, `if (my $x…)`)
#     — its scope is the construct (the promotion keeps this refusal; the
#     rewrite itself is binding-exact since 1c port 3, _refers_to_decl).
# NOT counted: a decl nested inside a Structure::Block or a named sub — a
# distinct shadowing variable whose scope the rewrite skips via
# _symbol_is_declarator + _refers_to_decl.  Both Statement::Variable decls and
# expression-embedded ones (`open my $fh`) are recognized.
sub _hard_decl_count {
  my ($self, $stmts, $bare, $sig) = @_;
  # $sig: count declarations of ONE canonical variable (e.g. '%' → only
  # `my %x`).  Required: a sigil-blind count conflated `$x` with `@x` (#3061).
  die "_hard_decl_count: no sigil for '$bare'\n" unless defined $sig;
  my $sigpat = quotemeta($sig);
  my $hard = 0;
  for my $stmt (@$stmts) {
    next unless ref $stmt && $stmt->isa('PPI::Node');
    for my $w (@{ $stmt->find(sub {
          $_[1]->isa('PPI::Token::Word')
          && $_[1]->content =~ /^(?:my|state)$/ }) || [] }) {
      # Declared names directly following this declarator keyword.
      my $nx = $w->snext_sibling or next;
      my @names = $nx->isa('PPI::Token::Symbol')   ? ($nx->content)
                : $nx->isa('PPI::Structure::List')
                  ? (map { $_->content } @{ $nx->find('PPI::Token::Symbol') || [] })
                : ();
      next unless grep { /^$sigpat\Q$bare\E$/ } @names;
      # Classify by enclosure: block/sub-nested → scopeable shadow (skip);
      # Compound-enclosed (head position, no block in between) → hard;
      # else (statement top level of the segment) → hard.
      my ($p, $kind) = ($w->parent, 'top');
      while ($p && $p != $stmt) {
        if ($p->isa('PPI::Structure::Block'))    { $kind = 'shadow'; last }
        if ($p->isa('PPI::Statement::Sub'))      { $kind = 'shadow'; last }
        $p = $p->parent;
      }
      $kind = 'hard'
        if $kind eq 'top' && $stmt->isa('PPI::Statement::Compound');
      $hard++ unless $kind eq 'shadow';
    }
  }
  return $hard;
}

# ── 1c port 3 (s535a): THE SPAN PASS ON THE BINDER ─────────────────────────
# A my-lexical declared in one top-level SECTION (segment) and used in a later
# one must become a package cell: v2's `let`s close at a section boundary,
# perl's lexical does not.  The BINDER answers which bindings do that
# (Pl::Binder::spans: "does binding B have a ref in segment j", the ref table
# grouped by binding, a segment = a range of ordinals, the string-eval text
# rule of port 2 included); the renamer promotes each one, rewriting EXACTLY
# B's uses (_refers_to_decl, per token), and the checker dies for a spanning
# binding the renamer could not promote.  One answer, three readers (rule 11).
# docs/binder-dual-run-s525.md §6 item 3, ir-spec §2b.3.
sub _span_facts {
  my ($self, $segments) = @_;
  my ($anchor) = grep { ref $_ } map { @{ $_->{stmts} } } @$segments;
  return { spans => [] } unless $anchor;
  my $bd = Pl::Binder::for_span($self, $anchor)
    or die "PCL internal: the span pass has no binder for this document\n";
  my @ranges;
  for my $seg (@$segments) {
    my @st = grep { ref $_ } @{ $seg->{stmts} };
    my $r = @st ? $bd->ord_range($st[0], $st[-1]) : undef;
    die "PCL internal: the binder does not hold the segment statement `"
      . substr($st[0]->content, 0, 60) . "`\n" if @st && !$r;
    push @ranges, $r;
  }
  my %skip = map { ($_ => 1) } grep { $segments->[$_]{blockform} } 0 .. $#$segments;
  return { binder => $bd, ranges => \@ranges, skip => \%skip,
           spans => [ $bd->spans(\@ranges, \%skip) ] };
}

# #475: a FILE-level `our` alias used in a LATER section of another package.
# `our $t` binds the bare name to the DECLARING package's variable for the
# rest of its lexical scope; a later top-level `package A;` opens a new
# section whose reader homes a bare `$t` to A, so `our $t = "m"; package A;
# $t .= "A"` appended to $A::t.  Each such use -- exactly the alias's, the
# binder's answer -- is spelled in the declaring package: the requalifier's
# rewrite (_rewrite_var_uses), at a section boundary instead of a block one.
sub _requalify_spanning_ours {
  my ($self, $segments, $facts) = @_;
  my $bd = $facts->{binder} or return;
  for my $s ($bd->spans($facts->{ranges}, $facts->{skip}, kinds => { our => 1 })) {
    my $bn = $s->{b};
    my ($home, $canon, $decl) = @$bn{qw(perl_package canon decl_node)};
    (my $bare = $canon) =~ s/^[\$\@\%]//;
    next unless defined $home && $bare =~ /^[^\W\d]\w*\z/;
    my $skip = sub { !$self->_refers_to_decl($_[0], $canon, $decl) };
    for my $j (sort { $a <=> $b } keys %{ $s->{segs} }) {
      next if $segments->[$j]{pkg} eq $home;
      $self->_rewrite_var_uses($segments->[$j]{stmts}, $canon, "${home}::${bare}", undef, $skip);
    }
  }
  return;
}

# Is $tok's use of $canon a use of the variable the declarator token $decl
# makes?  The binder's answer (1c port 3, s535a; it replaces _ref_shadowed's
# sibling walk): perl's pad, positional, as written -- a nested shadow, a
# compound-head `foreach my $x`, a later same-scope `my $x`, an `our $x` and a
# signature parameter all answer 0 by construction.  A token the table holds
# no record of DIES (rule 12): a rewrite that skipped it would leave a use of
# the renamed variable behind.
sub _refers_to_decl {
  my ($self, $tok, $canon, $decl) = @_;
  my $bd = Pl::Binder::for_span($self, $tok);
  my $v  = $bd ? $bd->refers_to_decl($tok, $canon, $decl) : undef;
  return $v if defined $v;
  die sprintf("PCL internal: the binder holds no record of `%s` (asked about %s, declared by `%s` at line %s)\n",
    $tok->content, $canon, $decl->content, $decl->line_number // '?');
}

# The span renamer's instances of the scalar $bare: every top-level `my $x`
# statement (single or list form) the facts list -- the legacy population,
# kept so that a name whose one instance spans still renames all of them --
# plus each SPANNING binding the facts cannot see: a chained declarator (`my
# $S = my $F = 0`, #4425) or an expression-embedded `my` (`open my $fh, …`).
# [segment, top index, top statement, declarator token, binding, lead].
sub _span_scalar_instances {
  my ($self, $segments, $sf, $bare, $bd, $spans) = @_;
  my (@inst, %have);
  for my $i (0 .. $#$segments) {
    my $top = $segments->[$i]{stmts};
    for my $v (@{ _scalar_decl_stmts($sf->[$i], $bare) }) {
      my ($ix) = grep { $top->[$_] == $v } 0 .. $#$top;
      next unless defined $ix;
      my ($sym) = grep { $_->content eq "\$$bare" } @{ $v->find('PPI::Token::Symbol') || [] };
      next unless $sym;
      my $b = $bd->decl_binding($sym)
        or die "PCL internal: the binder holds no declaration for `\$$bare` at line "
             . ($sym->line_number // '?') . "\n";
      $have{ refaddr $b } = 1;
      push @inst, [$i, $ix, $v, $sym, $b, 1];
    }
  }
  for my $s (@$spans) {
    my $bn = $s->{b};
    next unless $bn->{canon} eq "\$$bare" && $bn->{kind} eq q{my} && !$have{ refaddr $bn };
    my $top = $segments->[ $s->{di} ]{stmts};
    my %in = map { (refaddr($top->[$_]) => $_) } grep { ref $top->[$_] } 0 .. $#$top;
    my $n = $bn->{decl_node};
    $n = $n->parent while $n && !exists $in{ refaddr $n };
    next unless $n;
    # the statements whose lowering publishes a promoted declarator's cell
    # (_blk_expr, _lower_decl_stmt): a plain statement or a my/our declaration
    next unless ref($n) eq 'PPI::Statement' || ref($n) eq 'PPI::Statement::Expression'
      || ($n->isa('PPI::Statement::Variable') && ($n->schild(0) // '') =~ /^(?:my|our)$/);
    push @inst, [$s->{di}, $in{ refaddr $n }, $n, $bn->{decl_node}, $bn, 0];
  }
  return sort { $b->[0] <=> $a->[0] || $b->[1] <=> $a->[1] || $b->[4]{decl_ord} <=> $a->[4]{decl_ord} } @inst;
}

# W10 THE SPAN RENAMER.  Each spanning binding becomes a package-level CELL:
#   - IDENTITY (the cell keeps the source name) when the name has exactly ONE
#     my/state declaration file-wide (the facts' decl_count), the file never
#     spells the package variable of that canon (#470, `_file_pkg_global`)
#     and the unit is the PROGRAM (#2633); else the MANGLE `$x__file__N`
#     (unit-unique numbering), which cannot disturb a sibling `let $x`;
#   - the declaring segment keeps the bare spelling after the declaration; a
#     LATER segment gets the package-QUALIFIED one (`$Pkg::x__file__N`), so its
#     section's reader reaches the declaring section's cell -- interpolated
#     text too, except where the identity name already resolves (same
#     package);
#   - the cell is reachable from a string eval by its ORIGINAL name: the pair
#     is published on every segment of the extent (M-F, #2285 -- the identity
#     cell's too, or an eval re-homes the name);
#   - containers (`my %h` / `my @a`) take the same two paths, binding by
#     binding (W10-ext-3; the mangle `@a__file__N` since s537b, #4661 #4662).
# References BEFORE the declaration (earlier segments, earlier statements, the
# decl's own RHS) belong to a DIFFERENT variable and are left untouched; so
# does every use inside a shadow's scope -- both by the binder's answer.
sub _rename_spanning_lexicals {
  my ($self, $segments, $facts) = @_;
  my $bd = $facts->{binder};
  my (%span_of, %spanning);
  for my $s (@{ $facts->{spans} }) {
    $span_of{ refaddr $s->{b} } = $s;
    $spanning{ substr($s->{b}{canon}, 1) } = 1;
  }
  return unless %spanning;
  local $self->{_span_ranges} = $facts->{ranges};
  my $f = {};
  $self->_scan_lex_facts($_->{stmts}, $f) for @$segments;
  my @sf;
  for my $i (0 .. $#$segments) {
    my $g = {};
    $self->_scan_lex_facts($segments->[$i]{stmts}, $g);
    $sf[$i] = $g;
  }
  my $alltxt = join "\n", map { map { $_->content } @{ $_->{stmts} } } @$segments;
  for my $bare (sort keys %spanning) {
    my @inst = $self->_span_scalar_instances($segments, \@sf, $bare, $bd, $facts->{spans});
    next unless @inst;
    my $multi = @inst > 1;
    # Multi-instance: if ANY instance spans, EVERY one is renamed (each within
    # its own binding) -- the legacy population's numbering, unchanged.
    next if $multi && !grep { $span_of{ refaddr $_->[4] } } @inst;
    for my $in (@inst) {
      my ($di, $idx, $decl, $sym, $b, $lead) = @$in;
      my $cf = $f;
      if ($multi) { $cf = {}; $self->_scan_lex_facts($_->{stmts}, $cf) for @$segments }
      $self->_span_rename_scalar($segments, $bd, $bare, $in, $cf, \%span_of, $multi);
    }
  }
  $self->_span_rename_containers($segments, $bd, \%spanning, \%span_of, \@sf, $f, $alltxt);
}

# Rename ONE scalar instance (the rules: _rename_spanning_lexicals' header).
# The declarator first (its own RHS reads the OUTER variable), then exactly
# the binding's uses -- Symbols, `${x}` braces (#264), interpolated text (M-A)
# -- in the rest of the declaring segment and in the later segments of its
# extent (a flattened block's lexical stops at its blk run).  A chained or
# embedded declarator (`my $S = my $F`, `open my $fh`) is renamed alone in its
# statement, and its statement publishes the cell (_emb_promoted).
sub _span_rename_scalar {
  my ($self, $segments, $bd, $bare, $in, $cf, $span_of, $multi) = @_;
  my ($di, $idx, $decl, $sym, $b, $lead) = @$in;
  my $refuse = sub { warn "SPANREFUSE $bare\@seg$di: $_[0]\n" if $ENV{PCL_SPAN_DEBUG}; return 1 };
  # A chained / embedded declarator takes the mangle: its statement lowers its
  # cell through _emb_promoted, and an identity cell would be the veto path's.
  my $id_ok = $lead && (($cf->{decl_count}{$bare} // 0) == 1)
    && $self->_own_name_cell_ok("\$$bare");
  my $unique = $id_ok && $self->_program_unit;
  my $hi = _blk_extent($segments, $di);
  return if !$multi && !$span_of->{ refaddr $b } && $refuse->('does not cross the boundary');
  return if $segments->[$di]{blockform} && $refuse->('blockform decl segment');
  # (A use inside a one-token signature's DEFAULT -- a Token::Prototype, #455 --
  # is rewritten in the token's text since #4545: _rename_in_proto_defaults.)
  my $newbare = $unique ? $bare : $bare . '__file__' . $self->{_file_lex_counter}++;
  $self->_filecell_note('span', "\$$bare", $unique ? 'identity' : 'mangle') if $id_ok;
  my $mine = sub { $self->_refers_to_decl($_[0], "\$$bare", $sym) };
  _reg_rename("\$$bare", "\$$newbare", ':spanning') if !$unique;
  $sym->set_content("\$$newbare");
  $self->{_emb_promoted}{"\$$newbare"} = q{span} if !$lead;
  my $stmts = $segments->[$di]{stmts};
  my $decl_fix = $unique ? undef : _interp_fixer("\$$bare", $newbare);
  for my $j ($idx + 1 .. $#$stmts) {
    $self->_span_rewrite_stmt($stmts->[$j], $bare, "\$$newbare", $newbare, $decl_fix, $mine);
  }
  my $pfx = $segments->[$di]{pkg} . '::';
  my $qual_fix = _interp_fixer("\$$bare", $pfx . $newbare);
  for my $j ($di + 1 .. $hi) {
    my $do_interp = !$unique || $segments->[$j]{pkg} ne $segments->[$di]{pkg};
    $self->_span_rewrite_stmt($_, $bare, "\$$pfx$newbare", $pfx . $newbare,
                              $do_interp ? $qual_fix : undef, $mine)
      for @{ $segments->[$j]{stmts} };
  }
  $self->_span_check_rewritten($segments, $bd, $b, $bare, $newbare, $unique, $di);
  $self->{_file_lex_renamed}{"\$$newbare"} = 1;
  $self->{_span_promoted}{ refaddr $b } = 1;
  $self->_publish_span_cell($segments, $di, $hi, $b, "\$$bare", "\$$newbare");
}

# The scalar rewrite of one statement: Symbols, `${x}` braces, interpolated
# text ($fix undef = leave the text alone) -- each token only when it is a
# use of THIS binding ($mine).
sub _span_rewrite_stmt {
  my ($self, $stmt, $bare, $sym_new, $brace_new, $fix, $mine) = @_;
  return unless ref $stmt && $stmt->isa('PPI::Node');
  my @toks = @{ $stmt->find('PPI::Token') || [] };     # ONE walk (s536e)
  for my $s (@toks) {
    next unless $s->isa('PPI::Token::Symbol') && $s->symbol eq "\$$bare";
    next if $self->_symbol_is_declarator($s) || !$mine->($s);
    $s->set_content($sym_new);
  }
  for my $p (@{ _brace_name_refs($stmt) }) {
    next unless $p->[1] eq "\$$bare" && $mine->($p->[0]);
    $p->[0]->set_content($brace_new);
  }
  for my $p (@toks) {                                    # #4545, #5310
    next unless $p->isa('PPI::Token::Prototype');
    my $text = $self->_proto_defaults_renamed($p, "\$$bare", $sym_new);
    $p->set_content($text) if defined $text && $mine->($p);
  }
  return unless $fix;
  my $skip = sub { !$mine->($_[0]) };
  for my $t (@toks) {
    next unless _interp_token_candidate($t);
    _fix_interp_token($t, $fix, $skip);
  }
}

# Rule 12 for the span rename: every CODE use of the binding in a later
# segment (and, for a mangled name, after the declaration in its own) must
# now spell the cell -- a use the rewrite did not reach would read another
# section's variable.  An interpolated use is exempt only where the identity
# name already reaches the cell (same package).
sub _span_check_rewritten {
  my ($self, $segments, $bd, $b, $bare, $newbare, $unique, $di) = @_;
  my $ranges = $self->{_span_ranges} or die "PCL internal: span ranges unset\n";
  for my $r ($bd->uses_of($b)) {
    my ($j) = grep { $ranges->[$_] && $r->{ord} >= $ranges->[$_][0] && $r->{ord} <= $ranges->[$_][1] } 0 .. $#$ranges;
    next unless defined $j;
    next if $j == $di && $unique;
    my $t = $r->{tok};
    my $txt = $t->isa('PPI::Token::HereDoc') ? join('', $t->heredoc) : $t->content;
    my $want = $j == $di ? $newbare : $segments->[$di]{pkg} . '::' . $newbare;
    my $interp = $r->{via} =~ /^(?:interp|interp-code|readline)$/;
    next if $interp && $unique && $segments->[$j]{pkg} eq $segments->[$di]{pkg};
    next if index($txt, $want) >= 0;
    die sprintf("PCL internal: the span rename of %s left a use unrenamed at line %s: %s\n",
      $b->{canon}, $t->line_number // '?', substr($txt, 0, 60));
  }
}

# The container half (W10-ext-3; the mangle since s537b, #4661 #4662): every
# spanning container binding -- a single-container `my %h` / `my @a`, one in a
# LIST, a chained or embedded declarator -- is promoted, under its own name
# where that is safe, else mangled (_span_rename_container).
sub _span_rename_containers {
  my ($self, $segments, $bd, $spanning, $span_of, $sf, $f, $alltxt) = @_;
  for my $bare (sort keys %$spanning) {
    $self->_span_rename_container($segments, $bd, $bare, $_, $f, $span_of, $alltxt)
      for $self->_span_container_instances($segments, $sf, $bare, $bd, $span_of);
  }
}

# The container instances of the bare name $bare whose binding SPANS: a
# single-container `my @a` and a container inside a LIST declaration (`my ($u,
# @v)`, #4543) the facts list (lead = 1), plus a chained (`my @c = my @d =
# …`) or expression-embedded (`push(my @e, …)`) container declarator the facts
# cannot see (lead = 0, #4662) -- the scalar path's population
# (_span_scalar_instances), sigil by sigil.  [segment, top index, top
# statement, declarator token, binding, lead, canon], latest first.
sub _span_container_instances {
  my ($self, $segments, $sf, $bare, $bd, $span_of) = @_;
  my (@inst, %have);
  for my $i (0 .. $#$segments) {
    my $top = $segments->[$i]{stmts};
    for my $cd (@{ $sf->[$i]{container_decl}{$bare} || [] },
                grep { $_->[1] =~ /^[\@\%]/ } @{ $sf->[$i]{mlist_decl}{$bare} || [] }) {
      my ($decl, $csym) = @$cd;
      my ($ix) = grep { $top->[$_] == $decl } 0 .. $#$top;
      next unless defined $ix;
      my ($dsym) = grep { $_->content eq $csym && $self->_symbol_is_declarator($_) }
                   @{ $decl->find('PPI::Token::Symbol') || [] };
      my $b = $dsym && $bd->decl_binding($dsym) or next;
      next if $have{ refaddr $b }++;
      push @inst, [$i, $ix, $decl, $dsym, $b, 1, $csym] if $span_of->{ refaddr $b };
    }
  }
  for my $s (values %$span_of) {
    my $bn = $s->{b};
    next unless $bn->{canon} =~ /^[\@\%]\Q$bare\E\z/ && $bn->{kind} eq q{my}
             && !$have{ refaddr $bn };
    my $top = $segments->[ $s->{di} ]{stmts};
    my %in = map { (refaddr($top->[$_]) => $_) } grep { ref $top->[$_] } 0 .. $#$top;
    my $n = $bn->{decl_node};
    $n = $n->parent while $n && !exists $in{ refaddr $n };
    next unless $n;
    # the statements whose lowering publishes a promoted declarator's cell
    # (_blk_expr, _lower_decl_stmt): a plain statement or a my/our declaration
    next unless ref($n) eq 'PPI::Statement' || ref($n) eq 'PPI::Statement::Expression'
      || ($n->isa('PPI::Statement::Variable') && ($n->schild(0) // '') =~ /^(?:my|our)$/);
    push @inst, [$s->{di}, $in{ refaddr $n }, $n, $bn->{decl_node}, $bn, 0, $bn->{canon}];
  }
  return sort { $b->[0] <=> $a->[0] || $b->[1] <=> $a->[1] || $b->[4]{decl_ord} <=> $a->[4]{decl_ord} } @inst;
}

# Promote ONE spanning container binding (W10-ext-3; the mangle #4661 #4662).
# IDENTITY -- the cell keeps the source name, the later segments' uses are
# qualified, interpolated text only where the reading package differs -- when
# the statement's own declarator is the canon's sole declaration file-wide
# (nested shadows count), the name may be its own cell (_own_name_cell_ok) and
# the unit is the PROGRAM (#2633); else the MANGLE `@x__file__N` the scalar
# path has: the declarator renamed alone, the declaring segment's later uses
# bare, the later segments' qualified, interpolated text everywhere.  A
# `${x}`-style braced spelling anywhere, or a block-form segment, leaves the
# binding unpromoted -- the checker refuses it (rule 12).
sub _span_rename_container {
  my ($self, $segments, $bd, $bare, $in, $f, $span_of, $alltxt) = @_;
  my ($di, $idx, $decl, $dsym, $b, $lead, $csym) = @$in;
  return if $alltxt =~ /[\$\@\%]\{\s*\Q$bare\E\s*\}/;   # ${x}/@{x}/%{x} deref-block
  return if $segments->[$di]{blockform};
  return if $self->{_span_promoted}{ refaddr $b };
  my $sig = substr($csym, 0, 1);
  my $id_ok = $lead && ($f->{canon_decl_count}{$csym} // 0) == 1
    && $self->_own_name_cell_ok($csym);
  my $unique = $id_ok && $self->_program_unit;
  return if $unique && $self->{_file_lex_renamed}{$csym};
  my $newbare = $unique ? $bare : $bare . '__file__' . $self->{_file_lex_counter}++;
  my $hi = _blk_extent($segments, $di);
  my $mine = sub { $self->_refers_to_decl($_[0], $csym, $dsym) };
  if (!$unique) {
    _reg_rename($csym, "$sig$newbare", ':spanning');
    $dsym->set_content("$sig$newbare");
    $self->{_emb_promoted}{"$sig$newbare"} = q{span} if !$lead;
    my $fix = _interp_fixer($csym, $newbare);
    my $stmts = $segments->[$di]{stmts};
    $self->_span_rewrite_container_stmt($stmts->[$_], $csym, $bare, $newbare, $fix, $mine)
      for $idx + 1 .. $#$stmts;
  }
  my $qname = $segments->[$di]{pkg} . '::' . $newbare;
  my $qfix  = _interp_fixer($csym, $qname);
  for my $j ($di + 1 .. $hi) {
    my $cross = !$unique || $segments->[$j]{pkg} ne $segments->[$di]{pkg};
    $self->_span_rewrite_container_stmt($_, $csym, $bare, $qname, $cross ? $qfix : undef, $mine)
      for @{ $segments->[$j]{stmts} };
  }
  $self->_span_check_rewritten($segments, $bd, $b, $bare, $newbare, $unique, $di);
  $self->{_file_lex_renamed}{"$sig$newbare"} = 1;
  $self->{_span_promoted}{ refaddr $b } = 1;
  $self->_filecell_note('cspan', $csym, $unique ? 'identity' : 'mangle');
  $self->_publish_span_cell($segments, $di, $hi, $b, $csym, "$sig$newbare");
  return;
}

# The container rewrite of one statement: Symbols whose ->symbol is $csym
# (element and slice spellings keep their access sigil), `$#x`, a one-token
# signature's defaults (#4545), interpolated text ($fix undef = leave the text
# alone) -- each token only when it is a use of THIS binding ($mine).  $new is
# the name part the uses take (bare or package-qualified).
sub _span_rewrite_container_stmt {
  my ($self, $stmt, $csym, $bare, $new, $fix, $mine) = @_;
  return unless ref $stmt && $stmt->isa('PPI::Node');
  my @toks = @{ $stmt->find('PPI::Token') || [] };     # ONE walk (s536e)
  for my $s (@toks) {
    next unless $s->isa('PPI::Token::Symbol') && $s->symbol eq $csym;
    next if $self->_symbol_is_declarator($s) || !$mine->($s);
    (my $c = $s->content) =~ s/^([\$\@\%])\Q$bare\E\b/$1$new/;
    $s->set_content($c);
  }
  if ($csym =~ /^\@/) {
    for my $ai (@toks) {
      next unless $ai->isa('PPI::Token::ArrayIndex');
      my $c = $ai->content;
      next unless $c =~ /^\$\#\Q$bare\E\b/ && $mine->($ai);
      $ai->set_content($c) if $c =~ s/^(\$\#)\Q$bare\E\b/$1$new/;
    }
  }
  for my $p (@toks) {                                    # #4545, #5310
    next unless $p->isa('PPI::Token::Prototype');
    my $text = $self->_proto_defaults_renamed($p, $csym, substr($csym, 0, 1) . $new);
    $p->set_content($text) if defined $text && $mine->($p);
  }
  return unless $fix;
  my $skip = sub { !$mine->($_[0]) };
  _fix_interp_token($_, $fix, $skip) for @toks;
  return;
}

# The CHECKER: a binding that spans and was not promoted dies -- the first one
# in section order (perl-shaped refusal text, docs/not-supported.md).  A span
# made only of POSSIBLE uses (a literal text some string eval might compile,
# never an eval's own operand -- Binder::spans' `text`) does not refuse: the
# renamer promoted it if it could, and a test file's code-in-strings must not
# cost the file (perl t/op/each.t: `%h` named in fresh_perl text).
sub _check_my_spanning {
  my ($self, $facts) = @_;
  my @left = grep { !$self->{_span_promoted}{ refaddr $_->{b} } && !$_->{text} }
              @{ $facts->{spans} || [] };
  return unless @left;
  my ($s) = sort { $a->{first} <=> $b->{first} || $a->{b}{canon} cmp $b->{b}{canon} } @left;
  my $c = $s->{b}{canon};
  (my $bare = $c) =~ s/^[\$\@\%]//;
  die "Parser2 TODO: my-lexical '$bare' (canon $c) spans a package boundary\n";
}

# A span-promoted file lexical's eval reach (#5270, s543k: the route s543h
# built for a capture-promoted cell, _publish_eval_cell).  Its cell joins the
# alist of exactly the string-eval WORDS whose pad the binder says sees
# binding $b (_publish_eval_words: not an eval before the declaration, not one
# in a sub defined above it, not under a shadowing `my`), and the program unit
# then takes NO M-F alias for it (_eval_reach_promoted's published branch) --
# the alias wrote the lexical's box into the package variable of its name, so
# `$main::x = ...` wrote the LEXICAL.  The segment map (ORIGINAL -> the
# package-QUALIFIED cell, valid in every segment of the extent; `//=` keeps the
# innermost instance's cell where extents overlap) is what a WORD-LESS site
# still reads (an eval inside interpolated text, `s///ee`: eval_site_cells'
# other branch), exactly as before.
sub _publish_span_cell {
  my ($self, $segments, $di, $hi, $b, $orig, $cell) = @_;
  $self->_publish_eval_words($b, $cell);
  $self->{_eval_cell_published}{$cell} = 1;
  my $cl_pkg = cl_pkg($segments->[$di]{pkg});
  for my $j ($di .. $hi) {
    $segments->[$j]{eval_span_captures}{$orig} //= "${cl_pkg}::" . cl_sym($cell);
  }
  return;
}

# Sigil-aware rename of every use of ONE variable within @$stmts.  $canon is the
# canonical symbol ('$x' | '@a' | '%h'); a Symbol token is rewritten iff its
# ->symbol resolves to $canon, so @a, $a[i] and @a{…} all follow the ONE array
# (and $a / %a — different variables that share the bare name — are left alone,
# because ->symbol distinguishes them by sigil).  Each token KEEPS its own
# leading sigil; only the NAME becomes $newbare.  For an array the $#a length
# token (a PPI::Token::ArrayIndex, not a Symbol) is rewritten too.  This is the
# ONE rewrite primitive shared by the scalar/container promotion passes — the
# thing that must be sigil-correct, so it lives in a single place.
# True when $elem is (transitively) inside $anc.
sub _elem_within {
  my ($elem, $anc) = @_;
  my $p = $elem->parent;
  while ($p) { return 1 if $p == $anc; $p = $p->parent }
  return 0;
}

# Nearest enclosing Structure::Block of $elem (its lexical scope), or undef when
# $elem sits at segment top level (scope = the whole segment).
sub _enclosing_block {
  my ($elem) = @_;
  my $p = $elem->parent;
  while ($p) { return $p if $p->isa('PPI::Structure::Block'); $p = $p->parent }
  return undef;
}

# Sigil-aware rename of every use of ONE variable.  When $within (a block node)
# is given, only tokens inside it are rewritten — the variable's lexical extent,
# so a same-name variable in a sibling block is untouched.  When $skip (a
# coderef) is given, Symbol/ArrayIndex tokens it accepts are left alone — the
# promotion pass uses it to keep shadow-scope uses on their original name.
# Interpolation rewriter: uses of the SAME variable inside interpolating
# text must follow a rename.  Backslash-parity guard (an escaped \$x is
# literal text; \\$x interpolates).  Sigil-aware per canon:
#   $x  → `$x` not followed by [ / { (those are @x/%x ELEMENT interpolations
#         — different variables), unless that bracket is PATTERN text: a
#         character class or a quantifier (#7641, _name_reads);
#   @a  → `@a` (join) and `@a[…]` (slice) but not `@a{…}` (%a slice);
#         `$a[` (element — immediate `[`: `$a [` does not interpolate as an
#         element, and `$a->[` is a deref of scalar $a); `$#a`;
#   %h  → `$h{` (element) and `@h{` (slice); bare %h never interpolates.
# The `${x}` deref-block form never reaches here (every caller's blocker
# refuses it first — it is invisible to these regexes).
# Returns a closure over (TEXT, TOKEN): the text is rewritten in place, the
# token it came from says which part of it is a pattern; truthy result = text
# changed.
sub _interp_fixer {
  my ($canon, $newbare) = @_;
  my $sigil = substr($canon, 0, 1);
  (my $bare = $canon) =~ s/^[\$\@\%]//;
  # Each arm rewrites the plain spelling AND the braced-interpolation
  # spelling ("${x}" / "@{x}" / "$#{x}" — E4.1 M2, s353): braces are kept in
  # the output so adjacency stays unambiguous.  A braced NAME CLOSES the
  # reference -- "${x}[0]" is $x then the text "[0]", "@{x}{" is @x then
  # "{" (perl's bug #20716, t/comp/parser.t; InterpScan's reading,
  # docs/interp-scan.md divergence 2) -- so the braced arms take no
  # subscript lookahead and belong to the sigil they spell (#4921: the
  # `${x}[` arm sat in the array family, the `${x}{` / `@{x}{` arm in the
  # hash family).  A scalar DEREF does take a subscript -- "$$x[0]",
  # "@$x[1,2]", "$$x{k}" read $x (#4921): the element arm's `(?![\[\{])`
  # must not exclude it.
  #
  # THE ESCAPE GUARD IS A LOOKBEHIND, AND THAT IS LOAD-BEARING (task #1919).
  # It used to CONSUME the character to the left — `((?:^|[^\\])(?:\\\\)*)` —
  # so under /g the second of two ADJACENT occurrences had its left context
  # eaten by the first match and was never seen: `"A[$v$v]"` under a rename
  # printed `A[7]`, silently, and so did an s/// on both its sides.
  # `(?<!\\)((?:\\\\)*)` says the same thing zero-width: a position with no
  # backslash before it, then zero or more backslash PAIRS, i.e. an EVEN
  # number of backslashes immediately before the sigil.  Measured over
  # `A[$v$v]` (1 -> 2 substitutions), `A[$v-$v]` (2, unchanged) and
  # `\\$v$v` (1 -> 2, the escaped-backslash case still correct).
  # `(?!::)` on the UNBRACED arms: "$x::y" interpolates the qualified global
  # $x::y, not $x followed by the text "::y", so a rename of $x must not
  # reach into it (the braced form "${x}::y" DOES mean $x then text, which
  # is why those arms carry no such guard).
  # The name's END is the ONE scanner's identifier predicate (#5470,
  # Pl::InterpScan::ident_char_rx): `\b` read a byte >= 0x80 of a source
  # without `use utf8` as a word character, so a rename never reached
  # "$x\x{C2}\x{B2}" -- which the scanner (= perl) reads as $x and two bytes.
  my $idc = Pl::InterpScan::ident_char_rx();
  # WHICH variable `$x[` / `$x{` / `@x{` reads is Pl::InterpScan's answer
  # (_name_reads, asked lazily: only when that spelling occurs): an element of
  # the array or hash, or -- in a PATTERN -- the variable itself with a
  # character class or a quantifier behind it (`m{^$D[\\/]}`, #7641), or a
  # deref of the scalar $x (`$$x[0]`, #6151).  This arm runs FIRST: the
  # answer's offsets are those of the text as the token holds it.
  my $bracketed = sub {
    my ($src, $t) = @_;
    my ($reads, $n) = (undef, 0);
    my $named = sub {
      my ($sg, $at, $open) = @_;
      $reads //= _name_reads($src, $t);
      my $as = $reads->{$at} // ($open eq '[' ? '@' : '%') . $bare;
      return "$sg$bare" if $as ne $canon;
      $n++;
      return "$sg$newbare";
    };
    $_[0] =~ s/(?<!\\)((?:\\\\)*)([\$\@])\Q$bare\E(?=([\[\{]))/$1 . $named->($2, $-[2] + 1, $3)/ge;
    return $n;
  };
  return
    $sigil eq '$' ? sub {
      my $n = $bracketed->(@_);
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)([\$\@])\$\Q$bare\E(?!$idc)(?=[\[\{])/$1$2\$$newbare/g;
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\$\Q$bare\E(?!$idc)(?![\[\{])(?!::)/$1\$$newbare/g;
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\$\{\s*\Q$bare\E\s*\}/$1\${$newbare}/g;
      return $n;
    }
  : $sigil eq '@' ? sub {
      my $n = $bracketed->(@_);
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\@\Q$bare\E(?!$idc)(?!\{)(?!::)/$1\@$newbare/g;
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\$\#\Q$bare\E(?!$idc)(?!::)/$1\$#$newbare/g;
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\@\{\s*\Q$bare\E\s*\}/$1\@{$newbare}/g;
      $n += $_[0] =~ s/(?<!\\)((?:\\\\)*)\$\#\{\s*\Q$bare\E\s*\}/$1\$#{$newbare}/g;
      return $n;
    }
  : sub {
      my $n = $bracketed->(@_);
      $n += _rename_hash_in_code($_[0], $bare, $newbare);        # #4822
      return $n;
    };
}

# WHAT EACH NAME OF AN INTERPOLATING TEXT READS: offset of the name => the
# canon Pl::InterpScan gives its reference (`$x[0]` => @x, `$x{k}` => %x,
# `$$x[0]` => $x, #6151).  $t, the token the text is the content of, says which
# part is a PATTERN: there a bracket behind a name may be a character class or
# a quantifier (perl's intuit_more) and the reference is the variable itself
# (`$D[\\/]` => $D, #7641) -- the binder's reading (_interp_texts) and the
# pattern lowering's (_pattern_events).  The CODE of an interpolation
# (`@{[ $$x[0] ]}`, a subscript's guts) and of an s///e replacement is read
# span by span (Pl::InterpScan::code_spans), a pattern inside it as a pattern.
sub _name_reads {
  my ($text, $t) = @_;
  my %acc;
  my $pat = ($t->isa('PPI::Token::Regexp::Match')
          || $t->isa('PPI::Token::Regexp::Substitute')
          || $t->isa('PPI::Token::QuoteLike::Regexp')) ? ($t->{sections} || [])->[0] : undef;
  if (!$pat) {
    _name_reads_in(\%acc, $text, 0);
    return \%acc;
  }
  my ($from, $to) = ($pat->{position}, $pat->{position} + $pat->{size});
  _name_reads_in(\%acc, substr($text, $from, $to - $from), $from,
                 in_regex => 1, x => ($t->get_modifiers || {})->{x} ? 1 : 0);
  my $rest = substr($text, $to);                            # (a replacement)
  _name_reads_in(\%acc, $rest, $to);
  if (my $rep = $t->isa('PPI::Token::Regexp::Substitute')
      && ($t->get_modifiers || {})->{e} && $t->{sections}[1]) {
    _name_reads_patterns(\%acc, substr($text, $rep->{position}, $rep->{size}), $rep->{position});
  }
  return \%acc;
}

sub _name_reads_in {
  my ($acc, $text, $off, %mode) = @_;
  my $evs = eval { Pl::InterpScan::scan($text, postderef_qq => 1, %mode) } || [];
  for my $ev (@$evs) {
    $acc->{ $off + $ev->{name_span}[0] } = $ev->{canon}
      if $ev->{name_span} && defined $ev->{canon};
    for my $sp (Pl::InterpScan::code_spans($ev)) {
      my $code = substr($text, $sp->[0], $sp->[1] - $sp->[0]);
      _name_reads_in($acc, $code, $off + $sp->[0]);
      _name_reads_patterns($acc, $code, $off + $sp->[0]);
    }
  }
  return;
}

# The patterns inside CODE: the code is read as a fragment, as the binder reads
# it (_code_refs_doc), and each pattern token's names are read as a pattern's.
sub _name_reads_patterns {
  my ($acc, $code, $off) = @_;
  return if $code !~ m{=~|!~|\bqr\b|/};
  my $frag = eval { Pl::Parser::fragment_doc($code) } or return;
  my @toks = $frag->tokens;
  return if join('', map { $_->content } @toks) ne $code;
  for my $t (@toks) {
    if ($t->isa('PPI::Token::Regexp') || $t->isa('PPI::Token::QuoteLike::Regexp')) {
      my $in = _name_reads($t->content, $t);
      $acc->{ $off + $_ } = $in->{$_} for keys %$in;
    }
    $off += length $t->content;
  }
  return;
}

# #4822: a WHOLE hash `%h` interpolates nowhere -- "100%h" is text -- but the
# CODE of an interpolation (`@{[ %h ]}`, `@{[ scalar(keys %h) ]}`) names it
# like any expression.  Inside the code spans InterpScan reports
# (Pl::InterpScan::code_spans, the binder's own reading of those spans) the
# code is read as a fragment (Pl::Parser::fragment_doc, as the binder reads
# it) and each `%bare` Symbol takes the new name.  $_[0] is rewritten in
# place; returns the number renamed.
sub _rename_hash_in_code {
  my (undef, $bare, $newbare) = @_;
  return 0 if index($_[0], "%$bare") < 0;
  my $evs = eval { Pl::InterpScan::scan($_[0], postderef_qq => 1) } || [];
  my $n = 0;
  for my $sp (sort { $b->[0] <=> $a->[0] } map { Pl::InterpScan::code_spans($_) } @$evs) {
    my $code = substr($_[0], $sp->[0], $sp->[1] - $sp->[0]);
    next if index($code, "%$bare") < 0;
    # (code PPI cannot read is no use to the binder either -- _code_refs_doc;
    # a rename that needed it dies at its own rule-12 check)
    my $frag = eval { Pl::Parser::fragment_doc($code) } or next;
    my $k = 0;
    for my $s (@{ $frag->find('PPI::Token::Symbol') || [] }) {
      next unless $s->content eq "%$bare";
      $s->set_content("%$newbare");
      $k++;
    }
    next unless $k;
    substr($_[0], $sp->[0], $sp->[1] - $sp->[0]) = $frag->serialize;
    $n += $k;
  }
  return $n;
}

# Could this token's text possibly BE interpolating text?  A cheap superset of
# the exact class list in _fix_interp_token (four isa calls, no tree walk), so
# a caller can drop the ~95% of tokens that are whitespace/operators/words
# before doing anything expensive to them.
sub _interp_token_candidate {
  my ($t) = @_;
  return $t->isa('PPI::Token::Quote')
      || $t->isa('PPI::Token::QuoteLike')
      || $t->isa('PPI::Token::Regexp')
      || $t->isa('PPI::Token::HereDoc');
}

# A PPI "full" quote token (qq{} qx{} qr// m// s/// <$fh>) does NOT keep its
# body as text: it keeps a SECTION RECORD — {position, size} offsets into its
# own content — and every body reader slices the content with it (PPI's own
# ->string, and PCL's Pl::PExpr::_command_body).  `set_content` replaces the
# TEXT and leaves that record untouched, so a rename that LENGTHENS a name
# ($tnum → $tnum__file__0) leaves a size that is too small and the body is
# SILENTLY TRUNCATED at exactly the ORIGINAL length — `qq{X "q{ok $tnum -
# bb}"}` came out as `X "q{ok $tnum__file_`, tail and all gone (#1921).
# The repair is PPI's own tokenizer: re-lex the new text and take the fresh
# record.  The text is lexed as the right-hand side of an assignment because
# that is the one context in which EVERY affected spelling lexes as itself —
# a bare `<$fh>` is three operators on its own, an assignment's RHS makes it
# the Readline token it was (probed, all 8 classes + tr///).
# A "simple" quote ("…" '…' `…`) has no record and derives its body from the
# content, so it needs nothing and says so by having no {sections}.
sub _resync_quote_sections {
  my ($t) = @_;
  return 1 if !$t->{sections};
  my $text = $t->content;
  my $doc  = eval { PPI::Document->new(\(my $src = "my \$pcl_resync = $text;")) }
    or return 0;
  my @hit = grep { ref($_) eq ref($t) && $_->content eq $text }
            @{ $doc->find('PPI::Token') || [] };
  return 0 if !(@hit == 1 && $hit[0]{sections});
  $t->{sections} = $hit[0]{sections};
  return 1;
}

# Apply an _interp_fixer closure to ONE token, iff it is interpolating text
# (double/qq/backtick/qx/regex/readline, or an interpolating heredoc's body).
#
# $skip (optional, same predicate as the symbol loop's) is consulted ONLY once
# the token is known to be a real rewrite candidate — the fixer has already
# matched the name.  That ordering is load-bearing for compile time, not just
# tidiness: $skip is position-based and walks the parent chain and its
# preceding siblings, so asking it about every token in the file is quadratic
# (#184 — it cost pack.t 5.8 s → 74 s of transpile when s316b added it).
sub _fix_interp_token {
  my ($t, $fix, $skip) = @_;
  if ($t->isa('PPI::Token::HereDoc')) {
    return if Pl::PExpr::TokenUtils::heredoc_is_raw($t);  # #301: THE shared predicate
    my $lines = $t->{_heredoc} || [];
    my @new = @$lines;                       # rewrite a copy, so $skip can veto
    my $hit = 0;
    $hit += ($fix->($_, $t) || 0) for @new;
    return unless $hit;
    return if $skip && $skip->($t);
    @$lines = @new;
  } elsif ($t->isa('PPI::Token::Quote::Double')
        || $t->isa('PPI::Token::Quote::Interpolate')
        || $t->isa('PPI::Token::QuoteLike::Backtick')
        || $t->isa('PPI::Token::QuoteLike::Command')
        || $t->isa('PPI::Token::QuoteLike::Regexp')
        || $t->isa('PPI::Token::QuoteLike::Readline')
        || $t->isa('PPI::Token::Regexp::Match')
        || $t->isa('PPI::Token::Regexp::Substitute')) {
    my $c = $t->content;
    return unless $fix->($c, $t);
    return if $skip && $skip->($t);
    $t->set_content($c);
    # Rule 12: the section record feeds a VALUE the program then consumes (the
    # string's own text), so a record this cannot repair DIES naming the token
    # rather than handing back a quietly shorter string.
    _resync_quote_sections($t)
      or die "PCL internal: cannot re-lex " . ref($t)
           . " after an interpolation rename, so its section record would stay"
           . " stale and truncate the body: " . $t->content . "\n";
  }
  return;
}

sub _rewrite_var_uses {
  my ($self, $stmts, $canon, $newbare, $within, $skip) = @_;
  my $sigil = substr($canon, 0, 1);
  (my $bare = $canon) =~ s/^[\$\@\%]//;
  my $interp_fix = _interp_fixer($canon, $newbare);
  for my $stmt (@$stmts) {
    next unless ref $stmt && $stmt->isa('PPI::Node');
    # ONE token walk feeds every spelling below (Symbol, interpolated text,
    # one-token signature, `$#x`) -- s536e: a walk per spelling made a
    # promotion's cost grow with each spelling this function learned.
    my @toks = @{ $stmt->find('PPI::Token') || [] };
    for my $s (@toks) {
      next unless $s->isa('PPI::Token::Symbol') && $s->symbol eq $canon;
      next if $within && !_elem_within($s, $within);
      next if $skip && $skip->($s);
      (my $c = $s->content) =~ s/^([\$\@\%])\Q$bare\E\b/$1$newbare/;
      $s->set_content($c);
    }
    for my $t (@toks) {
      # Interpolated text obeys the SAME scoping as a symbol use: a string
      # inside a shadow's scope names the shadow, not the variable being
      # renamed (s316).  $skip is position-based (_refers_to_decl asks the
      # binder about any token, _symbol_is_declarator answers 0 for a string),
      # so the one predicate serves both loops — before this, the interp
      # rewrite was scope-blind, which is why _promote_captured had to
      # refuse the whole promotion whenever an interpolated use met a shadow.
      # It is handed DOWN rather than applied here so that it is asked only
      # about tokens the fixer actually matched: the symbol loop above filters
      # on `eq $canon` before calling it, and this loop needs the same
      # discipline — a per-token $skip call is a tree walk per token (#184).
      next unless _interp_token_candidate($t);
      next if $within && !_elem_within($t, $within);
      _fix_interp_token($t, $interp_fix, $skip);
    }
    # A default inside a one-token signature (Token::Prototype, #455): code in
    # the token's text (#4545).  The token is offered to $skip only when a
    # default USES $canon (#5310: never by its text -- the requalifier's
    # $skip dies on a token the binder holds no use of).
    for my $p (@toks) {
      next unless $p->isa('PPI::Token::Prototype');
      next if $within && !_elem_within($p, $within);
      my $text = $self->_proto_defaults_renamed($p, $canon, $sigil . $newbare);
      next unless defined $text;
      next if $skip && $skip->($p);
      $p->set_content($text);
    }
    # The same use spelled `${x}` / `@{x}` / `%{x}` / `$#{x}` in CODE: a Word
    # inside a Cast's Block, invisible to the Symbol loop -- the ONE helper the
    # span pass already rewrites it through (#264), so the capture promotion
    # no longer has to refuse that spelling (task #2645).
    for my $p (@{ _brace_name_refs($stmt) }) {
      next unless $p->[1] eq $canon;
      next if $within && !_elem_within($p->[0], $within);
      next if $skip && $skip->($p->[0]);
      $p->[0]->set_content($newbare);
    }
    next unless $sigil eq '@';
    for my $ai (@toks) {
      next unless $ai->isa('PPI::Token::ArrayIndex');
      next if $within && !_elem_within($ai, $within);
      next if $skip && $skip->($ai);
      my $c = $ai->content;
      $ai->set_content($c) if $c =~ s/^(\$\#)\Q$bare\E\b/$1$newbare/;
    }
  }
  return;
}

# W5: file lexicals captured by named subs.  A named sub hoists into the
# definitions bucket OUTSIDE the lexical `let`s that bind file `my`-vars, so a
# sub body that reads such a var would compile a free (→ unbound) symbol —
# today that gates the whole file to v1 (_check_sub_captures / _hoist_nested_sub).
# When the capture meets the conservative preconditions below, rewrite the
# lexical to a fresh package-level name and lower it as a defvar'd box (the
# `our` shape — no let), so both the hoisted sub and the in-place code share
# the single cell.  This is exactly what v1 does (it defvar's file lexicals);
# the fresh NAME additionally avoids proclaiming a common symbol special
# file-wide, which would poison a true `let $x` elsewhere in the file.
#
# Subset (anything outside it keeps the gate → whole-file v1; the full
# per-candidate rules live in _promote_captured):
#   - the decl is the sole HARD (same-level) my/state declaration of the bare
#     name in its extent — deeper-nested re-decls are distinct shadows whose
#     scopes the rewrite skips (M-C);
#   - scalars: the name is never used in array/hash family form (@x, %x, $#x,
#     $x[…], $x{…}) — one bare name would denote >1 variable; nobody uses the
#     deref-block form (${x}), which token rewrites can't reach;
#   - the name is referenced inside some named sub body AFTER the decl.
sub _rename_captured_file_lexicals {
  my ($self, $seg) = @_;
  my $stmts = $seg->{stmts};

  # Named subs (with a body) anywhere in the segment — Perl subs are
  # package-global regardless of block nesting.  BEGIN/END/… Scheduled
  # blocks count as capturers too (s295c): their p-BEGIN forms hoist to the
  # section's compile-phase position OUTSIDE the runtime `let`s (via
  # _sched_defs), so a lexical they reference needs the same package-cell
  # promotion as one captured by a named sub — the classic
  # `my $x; BEGIN { $x = … }` idiom (closure.t newsub block).
  my @subs;
  for my $child (@$stmts) {
    push @subs, $child if $child->isa('PPI::Statement::Sub');
    push @subs, @{ $child->find('PPI::Statement::Sub') || [] };
  }
  @subs = grep { $_->block
                 && ($_->isa('PPI::Statement::Scheduled') || $_->name) } @subs;

  # Oversized-extent flattening (v1's defvar model, size-triggered): a
  # segment-top-level `my` nests the WHOLE segment remainder in one `let`,
  # and SBCL compiles that as a single function — past ~60k chars of source
  # remainder the register allocator's memory use grows superlinearly and
  # exhausts the default 1 GB heap even under the notinline sandwich
  # (pack.t: 63k source → one 162k-char form → compiler OOM).  Any top-level
  # decl whose post-decl runtime remainder (hoisted subs excluded — they
  # leave the run bucket) exceeds $RUN_NEST_MAX MUST therefore be promoted
  # to a defvar cell exactly like a captured lexical; a decl the promotion
  # machinery refuses dies → v1 (never a silent giant form; the assembly
  # gate on $RUN_FORM_MAX is the backstop).
  my %forced = map { (refaddr($_) => 1) } $self->_oversized_top_decls($stmts);
  return unless @subs || %forced;
  # #6741: "the subs after the decl" for every promotion below, from ONE
  # index over these @subs and $stmts (_post_decl_subs).
  my $pidx = _post_decl_index($stmts, \@subs);

  # Tally declarations (my/state, by bare name) and disqualify any bare name
  # ever used in array/hash family form.
  my $f = {};
  $self->_scan_lex_facts($stmts, $f);
  my %scalar_decl    = %{ $f->{scalar_decl}    };
  my %container_decl = %{ $f->{container_decl} };
  my %mlist_decl     = %{ $f->{mlist_decl}     };

  # ONE promotion mechanism for scalars and containers, PER-DECLARATION and
  # EXTENT-scoped.  The extent of a `my` is its nearest enclosing block (or the
  # whole segment at top level); a same-name `my` in a DIFFERENT block is a
  # distinct variable.  So a candidate is promoted iff, WITHIN ITS OWN EXTENT, it
  # is the sole declaration of the bare name and is captured by a named sub in
  # that extent — and the rewrite is confined to that extent (block-scoped), so
  # a sibling-block same-name variable and a post-block package global of the
  # same name are never touched.  This is what makes the block-local static-var
  # idiom (`{ my $n; sub inc{$n++} } { my $n; sub dec{$n--} }`) safe.  Scalars
  # first, then list decls, then containers, in bare-sorted /
  # source order → deterministic __file__N numbering (matters for the cache
  # key).  Scalars refuse extent-scoped FAMILY use (@x/%x/$#x in the same extent
  # — one bare name would denote >1 variable); interpolated uses follow via
  # _rewrite_var_uses's interpolation rewriter — containers too ("@a" /
  # "$a[i]" element interpolations are rewritten sigil-aware; M-A).
  # sorted keys: hash order is per-process random — unsorted made cached
  # transpiles churn.
  my $promote = sub {
    my ($decl, $canon, $bare) = @_;
    my $force = $forced{ refaddr($decl) };
    my $ok = $self->_promote_captured($stmts, \@subs, $decl, $canon, $bare,
                                      $force, undef, $pidx);
    # a split block's `my` that cannot be promoted leaves the block whole
    # (#6154 face 1b): the run-form gate then refuses the unit as before
    if ($force && !$ok
        && (my $blks = $self->{_split_decl_block}{ refaddr($decl) })) {
      $self->{_split_refused}{ refaddr($_) } = 1 for @$blks;
      return;
    }
    die "Parser2 TODO: oversized top-level my extent: $canon not promotable\n"
      if $force && !$ok;
  };
  for my $bare (sort keys %scalar_decl) {
    next if $self->{_file_lex_renamed}{"\$$bare"};          # already promoted by the spanning pass
    for my $decl (@{ $scalar_decl{$bare} }) {
      $promote->($decl, "\$$bare", $bare);
    }
  }
  for my $bare (sort keys %mlist_decl) {
    for my $md (@{ $mlist_decl{$bare} }) {
      my ($decl, $msym) = @$md;
      next if $self->{_file_lex_renamed}{$msym};            # already promoted by the spanning pass
      $promote->($decl, $msym, $bare);
    }
  }
  for my $bare (sort keys %container_decl) {
    for my $cd (@{ $container_decl{$bare} }) {
      my ($decl, $csym) = @$cd;
      next if $self->{_file_lex_renamed}{$csym};            # already promoted by the spanning pass
      $promote->($decl, $csym, $bare);
    }
  }
  # EXPRESSION-EMBEDDED declarations (#2534): `open(my $h, …)`,
  # `foo(my $v)`, `read($fh, my $buf, N)` — a `my` inside a PLAIN statement's
  # arguments, which _scan_lex_facts never offers as a top-level decl (its
  # Statement::Variable, when PPI builds one at all, sits inside the call's
  # List).  Unpromoted, such a decl captured by a named sub fell to
  # _lower_block's embedded-`my` VETO — one forward-defvar'd global for the
  # NAME — so every same-name `open(my $h …)` in another block re-opened the
  # sub's handle (perl `1 5 5`, PCL `1 0 5`).  Promoted here, it takes the
  # route a statement-level captured `my` takes: renamed `$h__file__N`, the
  # sub reads the cell, and the siblings (no longer vetoed, the sub no longer
  # names `$h`) get their own `p-let`.  The candidates are the ONE embedded-
  # decl reading the lowering uses (_embedded_my_syms), so the promoter and
  # the veto cannot disagree about what a declaration is.  Runs after the
  # statement-level loops, so their __file__N numbering is unchanged.
  for my $cand ($self->_embedded_decl_candidates($stmts)) {
    my ($top, $sym) = @$cand;
    my $canon = $sym->content;
    (my $bare = $canon) =~ s/^[\$\@\%]//;
    next if $self->{_file_lex_renamed}{$canon};
    $self->_promote_captured($stmts, \@subs, $top, $canon, $bare, 0, $sym, $pidx);
  }
  # An IDENTITY-promoted file lexical (one declaration file-wide, promoted
  # under its own name) is still a LEXICAL to every string eval in the
  # segment, named subs' evals included.  Its value reaches an eval through
  # the global fall-through (the cell IS the original-name global), but the
  # eval's COMPILER only learns a name is lexical from the capture list — so
  # `eval 'sub { package Other; $c->() }'` re-homed `$c` to `$Other::c`,
  # empty, and died "Undefined subroutine &Other::" (#2285, core Benchmark's
  # timing loop and every package-switching eval'd sub).  Publish the pair
  # beside the span cells: the thunk binds the SAME box the fall-through
  # would have found, so the only change is the compiler's knowledge.
  # (#2633: in a non-program unit the same decl takes the mangle, and the
  # pair names that cell — the value is the CELL, the key the perl name.)
  # #2630 (s543h): the pairs are published per eval WORD now (_publish_eval_cell,
  # in _promote_captured); this segment map is what a site WITHOUT a word list
  # (a fragment) still reads, exactly the cells it carried before.
  my $idcaps = delete $self->{_identity_eval_caps} // {};
  for my $canon (sort keys %$idcaps) {
    $seg->{eval_unit_caps}{$canon} //= cl_sym($idcaps->{$canon});
  }
}

# #2630 (s543h): publish a segment-extent PROMOTED file cell to exactly the
# string-eval words whose pad SEES its declaration -- the binder's answer for
# the canon at the word (perl's pad_findlex at the eval site: not before the
# declaration's statement ends, not in a sub defined above it, not under a
# shadowing `my`).  The eval compiler learns a name is the caller's LEXICAL
# only from the capture names, so every such word's alist carries the pair:
# a `package X;` in the eval text then cannot re-home it (the identity cell's
# #2285 pair, the #2633 mangle's, and the #470 mangle's, which published none:
# `my $d; $Other::d = 1; sub f { $d } eval q{package Other; $d}` read
# $Other::d).  The VALUE is the cell, qualified by the declaring package when
# the word sits in another one (the reader interns it there).  Keyed by
# refaddr of the word; read by eval_site_cells.
sub _publish_eval_cell {
  my ($self, $canon, $cell, $dsym) = @_;
  my $bd = $self->{_binder}
    or die "PCL internal: no binder to publish the eval cell of $canon\n";
  my $b = $bd->decl_binding($dsym)
    or die "PCL internal: the binder holds no declaration of $canon at line "
         . ($dsym->line_number // '?') . " -- its eval pair cannot be published\n";
  my $key = $self->_publish_eval_words($b, $cell);
  # The segment map a word-less site (a fragment, `s///ee`) reads, and the
  # mark that the cell needs no M-F alias in the program unit
  # (_eval_reach_promoted).
  $self->{_identity_eval_caps}{$key} //= $cell;
  $self->{_eval_cell_published}{$cell} = 1;
  return;
}

# The per-WORD half of _publish_eval_cell, shared with the span pass (#5270,
# s543k): binding $b's cell $cell joins the alist of exactly the string-eval
# words whose pad the binder says sees $b.  Returns the KEY: the name the
# source wrote -- the binding's canon, built before any rename (a promoter's
# canon can already be a rename, `$d__excl__0`, the #3080 exception rename of a
# name the file also spells qualified, which no eval text names).
sub _publish_eval_words {
  my ($self, $b, $cell) = @_;
  my $bd   = $self->{_binder};
  my $key  = $b->{canon};
  my $home = $b->{perl_package} // 'main';
  for my $w (@{ $self->{_eval_words} || [] }) {
    my $r = $bd->resolve($w, $key);
    next unless $r && refaddr($r) == refaddr($b);
    my $spell = $bd->pkg_at($w) eq $home ? cl_sym($cell)
              : cl_pkg($home) . '::' . cl_sym($cell);
    $self->{_eval_word_caps}{ refaddr $w }{$key} //= $spell;
  }
  return $key;
}

# The promoted file cells the string eval being lowered NOW can name, as
# [perl name, CL cell] pairs sorted by name (_eval_lexical_alist appends them
# after the let-bound and state pairs): the union over the published words of
# the statement under lowering, or -- a site with no word list -- the segment
# map the #2285 / #2633 publication filled.
sub eval_site_cells {
  my ($self) = @_;
  my $words = $self->{_eval_site_words};
  my %c;
  if ($words) {
    for my $w (@$words) {
      my $m = $self->{_eval_word_caps}{ refaddr $w } or next;
      $c{$_} //= $m->{$_} for keys %$m;
    }
  } else {
    %c = %{ $self->{_eval_unit_caps} // {} };
  }
  return map { [$_, $c{$_}] } sort keys %c;
}

# The SPAN cells the string eval being lowered NOW can name (#5270, s543k), as
# [perl name, qualified CL cell] pairs sorted by name: none at a site with a
# word list -- the span pass published its cells to exactly the words that see
# them (_publish_span_cell), so an eval before the declaration reads the
# package variable -- and the segment map at a word-less site.
sub eval_site_span_cells {
  my ($self) = @_;
  return () if $self->{_eval_site_words};
  my $span = $self->{_eval_span_captures} // {};
  return map { [$_, $span->{$_}] } sort keys %$span;
}

# (#2534) Every PLAIN statement at the top level of its lexical extent — the
# segment, or any Block under it — paired with each declarator symbol of an
# expression-embedded `my` it carries, in document order.  "Plain" is the
# lowering's own test (_lower_block's embedded-`my` arm: a bare
# PPI::Statement or ::Expression), and the symbols are _embedded_my_syms's.
sub _embedded_decl_candidates {
  my ($self, $stmts, $all) = @_;
  my @tops;
  for my $st (@$stmts) {
    next unless ref $st && $st->isa('PPI::Statement');
    push @tops, $st, @{ $st->find(sub {
      $_[1]->isa('PPI::Statement') && $_[1]->parent
        && $_[1]->parent->isa('PPI::Structure::Block') }) || [] };
  }
  my @out;
  for my $top (@tops) {
    # A DECLARATION's initializer carries them too (#3431; a scalar chain
    # `my $S = my $F = 0`, #4544): the declarators its lowering let-binds.
    if ($top->isa('PPI::Statement::Variable') && !Pl::Stmt::is_local_stmt($top)) {
      push @out, map { [$top, $_] } $self->_decl_init_embedded_my_syms($top, $all);
      next;
    }
    next unless ref($top) eq 'PPI::Statement' || ref($top) eq 'PPI::Statement::Expression'
             || ref($top) eq 'PPI::Statement::Break';   # Pl::Stmt's plain (#4304)
    push @out, map { [$top, $_] } $self->_embedded_my_syms($top);
  }
  return @out;
}

# The segment-top-level my/state declarations whose post-decl runtime
# remainder (statement source length, minus hoisted named-sub bodies)
# exceeds $RUN_NEST_MAX — each such decl would nest an oversized `let`.
# Returns the decl statement NODES (callers key sets by refaddr — PPI
# stringification is overloaded to content and must not be a hash key).
# Emitted CL runs 2.2–3.2x the statement source across the corpus, so the
# source-side trigger must sit at ~$RUN_FORM_MAX / 3.2 for the flattening to
# actually keep every emitted form under the gate (pack.t s289: a 37k source
# remainder emitted a 96k form).
our $RUN_NEST_MAX = 20_000;   # chars of post-decl source remainder
# WHAT BOUNDS THE COMPILE IS NOT THE TEXT (task #6154 face 3, s550c): a file
# of 4,673 chars -- 60 `eval { (8 lexicals) = f() }` in one file-level scope --
# exhausts the 1 GB compiler heap, where 180 plain statements in the same scope
# compile at 186 MB.  SBCL's lifetime analysis makes every variable live at a
# non-local-exit entry an ENVIRONMENT TN, live in every block of the function
# (sb-c::setup-environment-tn-conflicts, sb-regalloc::grow-sc: 64 % of the
# compile's allocation measured), so the memory grows with the SQUARE of the
# non-local exits in one form: 20 evals 154 MB, 40 603 MB, 60 out of heap;
# 60 `local` blocks 700 MB, 60 loops 573 MB.  The compile policy does not move
# it (60 evals: 794 MB default, 677 MB at speed 0).  So the eval BLOCKS -- the
# heaviest of the three, two exits each (the handler's and the return catch) --
# are COUNTED in the remainder, a second tail beside the text's, and more than
# $NLX_MAX of them promote the decl (each statement of its remainder then a
# top-level form of its own).  Loops and `local` are not counted: the corpus
# holds files with 41 loops, 21 `local`s and 34 eval blocks after one `my`
# (loopctl.t, magic.t, infnan.t) that compile today, and counting them moved
# eight files' emission for no gain; the threshold sits above all three.
our $NLX_MAX = 40;
sub _nlx_count {
  my ($st) = @_;
  my $n = 0;
  # A named sub's body is its own function: not descended (undef prunes).
  $st->find(sub {
    my $x = $_[1];
    return undef if $x->isa('PPI::Statement::Sub')
      && !$x->isa('PPI::Statement::Scheduled');
    if ($x->isa('PPI::Token::Word') && $x->content eq 'eval') {
      my $nx = $x->snext_sibling;
      $n++ if $nx && $nx->isa('PPI::Structure::Block');
    }
    return 0;
  });
  return $n;
}
# SPLITTING A BARE BLOCK (#6154 face 1b, s550c).  A top-level bare block
# lowers to ONE form, `(let ((*package* ...)) (block nil (tagbody :redo ...)))`,
# however many statements it holds -- Text-Template-Compact's operator table
# block (a 12k-char source, 79 anonymous subs) is a 64.4k-char form, over the
# run-form cap.  On the unit's SECOND attempt (split_oversized_blocks, set by
# _parse_split_retry only after the gate refused the first), such a block's
# statements are spliced into the statement stream instead, each a top-level
# form of its own, where that keeps perl's meaning:
#   - no label, no loop control that could target the block (_block_exit_free),
#     no `local` and no `package` at its own level (their scope is the block),
#     no match-variable writer at its own level (_block_writes_match: the
#     block's p-match-scope would put the capture back at its end, #684);
#   - every declaration at its own level is a plain `my` STATEMENT (a `my` in a
#     compound's head is scoped to that compound): each is PROMOTED to a cell
#     renamed within the block (the extent-scoped promotion), so no `let` of
#     the block reaches past it -- and a segment `my` before the block is
#     promoted too, or its `let` would hold the spliced statements in one form;
#   - a promotion the machinery refuses leaves the block whole
#     (_split_refused): the second attempt then refuses as the first did.
# A top-level block runs once, so a cell and a fresh lexical are the same.
our $SPLIT_MIN = 2_000;     # source chars: a smaller block is not worth a form each
sub _split_block_p {
  my ($self, $st) = @_;
  return 0 unless $self->split_oversized_blocks;
  return 0 unless $st->isa('PPI::Statement::Compound');
  my @k = $st->schildren;
  return 0 unless @k == 1 && $k[0]->isa('PPI::Structure::Block');
  return 0 if $self->{_split_refused}{ refaddr $st };
  return 0 if length($st->content) < $SPLIT_MIN;
  return _split_shape_ok($self, $k[0]);
}
sub _split_shape_ok {
  my ($self, $block) = @_;
  my @inner = grep { $_->significant } $block->children;
  return 0 if grep { $_->isa('PPI::Statement::Package') || $self->_is_local_stmt($_) } @inner;
  return 0 unless _block_exit_free($block, 1);
  return 0 if _block_writes_match($block);       # a match scope stays whole (#684)
  for my $d (_decl_syms_under($block, words => 'my|our|state|local', sub_bounds => 1)) {
    my ($w) = @$d;
    my $st = $w->statement or return 0;
    next if $st->isa('PPI::Statement::Compound') && $st->parent == $block;
    return 0 unless $st->isa('PPI::Statement::Variable') && $st->parent == $block
      && $w->content eq 'my' && $st->schild(0) == $w;
  }
  return 1;
}
# STMTS with every block _split_block_p accepts replaced by its statements
# (recursively); $forced, when given, collects each spliced block's `my`
# statements, and $self->{_split_decl_block} maps each to its block.
sub _split_stmts {
  my ($self, $stmts, $forced) = @_;
  return map {
    my $st = $_;
    if (ref $st && $st->isa('PPI::Statement') && $self->_split_block_p($st)) {
      my @kids = grep { $_->isa('PPI::Statement') && !$_->isa('PPI::Statement::Null') }
                 ($st->schildren)[0]->schildren;
      for my $c (@kids) {
        next unless $forced && $c->isa('PPI::Statement::Variable');
        push @$forced, $c;
        push @{ $self->{_split_decl_block}{ refaddr $c } }, $st;
      }
      $self->_split_stmts(\@kids, $forced);
    } else {
      $st;
    }
  } @$stmts;
}
# Does the unit hold a block the second attempt could split?  (The gate asks
# before it throws the retry; an over-approximation costs one retry of a
# unit that is refused anyway.)
sub _unit_has_split_candidate {
  my ($self) = @_;
  my $doc = $self->{_unit_doc} or return 0;
  for my $st (@{ $doc->find('PPI::Statement::Compound') || [] }) {
    my @k = $st->schildren;
    next unless @k == 1 && $k[0]->isa('PPI::Structure::Block');
    next if length($st->content) < $SPLIT_MIN;
    return 1 if _split_shape_ok($self, $k[0]);
  }
  return 0;
}

sub _oversized_top_decls {
  my ($self, $stmts) = @_;
  my @only = grep { ref $_ && $_->isa('PPI::Statement') } @$stmts;
  # Runtime source weight per top-level statement: named-sub definitions
  # hoist out of the run bucket entirely; subs nested deeper hoist too.
  my (@w, @nlx);
  for my $st (@only) {
    if ($st->isa('PPI::Statement::Sub') && !$st->isa('PPI::Statement::Scheduled')) {
      push @w, 0;
      push @nlx, 0;
      next;
    }
    my $len = length($st->content);
    for my $sub (@{ $st->find('PPI::Statement::Sub') || [] }) {
      $len -= length($sub->content)
        unless $sub->isa('PPI::Statement::Scheduled');
    }
    push @w, $len;
    push @nlx, _nlx_count($st);
  }
  my (@tail, @ntail);   # tail[i] = sum of w[i+1 ..]; ntail the same of nlx
  my ($acc, $nacc) = (0, 0);
  for my $i (reverse 0 .. $#only) {
    ($tail[$i], $ntail[$i]) = ($acc, $nacc);
    $acc += $w[$i];
    $nacc += $nlx[$i];
  }
  my @forced;
  for my $i (0 .. $#only) {
    next unless $only[$i]->isa('PPI::Statement::Variable');
    my $kw = $only[$i]->schild(0);
    next unless $kw && $kw->content =~ /^(?:my|state)$/;
    push @forced, $only[$i]
      if $tail[$i] > $RUN_NEST_MAX || $ntail[$i] > $NLX_MAX;
  }
  # #6154 face 1b: the `my`s of a block the second attempt splits, and every
  # segment `my` before such a block (its `let` would hold the spliced
  # statements in one form) -- see _split_block_p.
  if ($self->split_oversized_blocks) {
    my $last_split = -1;
    my @splits;
    for my $i (0 .. $#only) {
      next unless $self->_split_block_p($only[$i]);
      $last_split = $i;
      push @splits, $i;
      my @in;
      $self->_split_stmts([$only[$i]], \@in);
      push @forced, @in;
    }
    for my $i (0 .. $last_split - 1) {
      next unless $only[$i]->isa('PPI::Statement::Variable');
      my $kw = $only[$i]->schild(0);
      next unless $kw && $kw->content =~ /^(?:my|state)$/;
      push @forced, $only[$i];
      # refused, it leaves every split after it whole (its `let` holds them)
      push @{ $self->{_split_decl_block}{ refaddr $only[$i] } },
        map { $only[$_] } grep { $_ > $i } @splits;
    }
  }
  return @forced;
}

# By-construction backstop for the compiler-heap OOM class: a single emitted
# top-level runtime form past $RUN_FORM_MAX chars is not loadable under the
# standard 1 GB heap (SB-REGALLOC grows superlinearly; pack.t's 162k-char
# form OOMed, the corpus' largest passing form is ~55k).  Refusing beats
# emitting a form that crashes SBCL at load.
#
# RULED REFUSAL (F6/#230, fable-answers-s346.md §2.3; rephrased at the E4.1
# flip, #242).  $RUN_FORM_MAX is never raised.  The one measured event is a
# torture-scale generated source, where one honest loud row is the accepted
# outcome — a pre-flip effort to compile an arbitrarily huge single form is
# not required by any target.
# docs/not-supported.md ns-form-above-64k (rewritten s550c: what is still refused).
our $RUN_FORM_MAX = 64_000;
sub _gate_oversized_run_form {
  my ($self, $text, $size) = @_;
  # $size: layout-invariant (whitespace-collapsed) length — see the caller.
  $size //= length($text);
  if ($size > $RUN_FORM_MAX) {
    (my $head = substr($text, 0, 120)) =~ s/\s+/ /g;
    my $msg = "PCL: unsupported: a single generated top-level form of $size chars"
      . " exceeds the $RUN_FORM_MAX-char limit"
      . " (it would exhaust the SBCL compiler heap at load): $head\n";
    # a unit with a block the second attempt can split is compiled once more
    # (_parse_split_retry, #6154 face 1b)
    die bless({ msg => $msg }, 'Pl::Parser2::SplitRetry')
      if !$self->split_oversized_blocks && $self->_unit_has_split_candidate;
    die $msg;
  }
  return $text;
}

# ONE LARGE SUB BODY (task #6154 face 2, s550c; ir-spec §5.1 "A body too large
# to compile at the default policy").  A named sub is one SBCL function, and
# the default policy's compile of a body past the run-form cap exhausts the
# 1 GB heap: Digest::SHA::PurePerl's string-eval'd, fully unrolled rounds, a
# generated 160-round mixer of 115k chars (heap exhausted at 856 MB RSS).  The
# body is found HERE, before any compile, by the same whitespace-collapsed
# measure the run-form gate reads, and compiled at a CHEAP POLICY instead --
# `(declare (optimize (speed 0) (debug 0) (safety 1) (compilation-speed 3)))`,
# which p-sub lifts to its lambda's head: the same 160 rounds then compile in
# 1.5 s at 229 MB.  Measured before the other two remedies the brief named
# (cutting the body into local functions; evaluating it): the first that
# works is the one kept.  It costs the body its open-coded fast paths (the
# R1 inline ops are not expanded at speed 0) -- only a body that could not
# compile at all pays it.  Past $SUB_BODY_MAX even that policy is not enough,
# and the body is refused, tidily, before SBCL sees it (the floor: never a
# heap abort).  A body at or under $RUN_FORM_MAX is emitted as it always was.
our $SUB_BODY_MAX = 600_000;   # chars, collapsed: the cheap policy's ceiling (640 rounds, 538k: 755 MB)
our @CHEAP_POLICY = (['speed', '0'], ['debug', '0'], ['safety', '1'],
                     ['compilation-speed', '3']);
sub _gate_oversized_sub {
  my ($self, $text, $tree) = @_;
  return $text if length($text) <= $RUN_FORM_MAX;   # collapsing only shrinks it
  (my $collapsed = $text) =~ s/\s+/ /g;
  my $size = length($collapsed) - Pl::CLForm::quoted_weight($tree);
  return $text if $size <= $RUN_FORM_MAX
    || ref $tree ne 'ARRAY' || ($tree->[0] // '') ne 'p-sub' || @$tree < 5;
  if ($size > $SUB_BODY_MAX) {
    (my $head = substr($collapsed, 0, 120)) =~ s/\s+/ /g;
    die "PCL: unsupported: a sub body of $size chars exceeds the"
      . " $SUB_BODY_MAX-char limit (it would exhaust the SBCL compiler heap"
      . " even at the cheap policy): $head\n";
  }
  my ($head, $name, $params, $facts, @body) = @$tree;
  return Pl::CLForm::to_string(
    [$head, $name, $params, $facts,
     ['declare', ['optimize', @CHEAP_POLICY]], @body], 0);
}

# "Which of @$subs lie AFTER $decl in its extent" (#6741) -- the question
# _promote_captured asked, for every declaration, as a grep over every
# statement after the decl per sub, each test a parent walk through PPI's
# overloaded `==` (cubic in a file with many `my`s and named subs).  The
# answer is the same list, read from an index built once per
# _rename_captured_file_lexicals call over the same $stmts and @$subs:
#   inside{P}  for every proper ancestor P of sub k: [k, c], c = P's child on
#              the way down to the sub (the sub itself when P is its parent),
#              pushed in @$subs order;
#   segmax[k]  the largest position in $stmts of a statement that IS sub k or
#              holds it (the segment extent's answer).
# Today's test "sub == p or sub strictly inside p, for some p after the decl"
# is "an ancestor-or-self of the sub sits at a position past the decl's".  In
# a block extent E the statements are E's children, and the only child of E
# that is an ancestor-or-self of a sub is the c recorded under inside{E}; a
# sub outside E has none.  PPI's `==` is refaddr equality (Element.pm
# __equals), so positions keyed by refaddr answer it; $di is the FIRST
# position of the decl, as the grep's first hit was.  The renames that follow
# rewrite token text only, never a statement or a sub, so one index serves the
# whole call.
sub _post_decl_index {
  my ($stmts, $subs) = @_;
  my %last;
  for my $i (0 .. $#$stmts) {
    $last{ refaddr($stmts->[$i]) } = $i if ref $stmts->[$i];
  }
  my (%inside, @segmax);
  for my $k (0 .. $#$subs) {
    my $c = $subs->[$k];
    my $m = $last{ refaddr($c) };
    for (my $p = $c->parent; $p; $c = $p, $p = $p->parent) {
      push @{ $inside{ refaddr($p) } }, [ $k, $c ];
      my $l = $last{ refaddr($p) };
      $m = $l if defined $l && (!defined $m || $l > $m);
    }
    $segmax[$k] = $m;
  }
  return { inside => \%inside, segmax => \@segmax };
}

# ($di, [subs after it]) for $decl in $estmts (its extent's statements: the
# children of block $extent, or the segment's $stmts when $extent is undef).
sub _post_decl_subs {
  my ($pidx, $subs, $extent, $estmts, $decl) = @_;
  my (%first, %last);
  for my $i (0 .. $#$estmts) {
    next unless ref $estmts->[$i];
    my $a = refaddr($estmts->[$i]);
    $first{$a} //= $i;
    $last{$a} = $i;
  }
  my $di = $first{ refaddr($decl) };
  return (undef, []) if !defined $di;
  if (!$extent) {
    my $segmax = $pidx->{segmax};
    return ($di, [ map { $subs->[$_] }
                   grep { defined $segmax->[$_] && $segmax->[$_] > $di } 0 .. $#$subs ]);
  }
  return ($di, [ map { $subs->[ $_->[0] ] }
                 grep { my $l = $last{ refaddr($_->[1]) }; defined $l && $l > $di }
                 @{ $pidx->{inside}{ refaddr($extent) } || [] } ]);
}

# Refusal diagnostic for the capture-promotion path (CAPREFUSE, the analogue of
# the span loop's SPANREFUSE).  Always returns 1 so it can gate a `next if`.
sub _caprefuse {
  my ($canon, $why) = @_;
  warn "CAPREFUSE $canon: $why\n" if $ENV{PCL_SPAN_DEBUG};
  return 1;
}

# Promote ONE captured lexical declaration ($decl, canonical symbol $canon —
# '$x' | '@a' | '%h') to a defvar'd cell, IF it is the sole HARD declaration of
# the bare name within its lexical extent and is captured by a named sub AFTER
# it in that extent.  Perl visibility is honoured positionally: uses BEFORE the
# declaration (earlier statements, the decl's own RHS) denote the OUTER
# variable — package global or an outer lexical — and are left untouched; only
# the declarator symbol and post-declaration uses are renamed.  A same-name
# re-declaration NESTED in a deeper block or named sub is a DISTINCT shadowing
# variable (M-C, the span loop's M3 model): it does not block the rename, and
# the rewrite skips its scope (_symbol_is_declarator + _refers_to_decl).  No-op
# when the guards fail (→ the file keeps its capture gate → v1).
sub _promote_captured {
  # $emb_sym (#2534): $decl is a PLAIN statement carrying an expression-
  # embedded `my`, and this is its declarator symbol (see
  # _embedded_decl_candidates).  Such a promotion never takes the identity
  # branch or the string-eval waivers: both leave the name as it is, which
  # for an embedded decl is exactly the veto path's shared cell today.
  my ($self, $stmts, $subs, $decl, $canon, $bare, $force, $emb_sym, $pidx) = @_;
  my $sig    = substr($canon, 0, 1);
  my $extent = _enclosing_block($decl);                     # block, or undef = segment
  my $estmts = $extent ? [ grep { $_->isa('PPI::Statement') } $extent->schildren ]
                       : $stmts;
  # The promotion is needed only when a named sub AFTER the decl captures it —
  # a sub textually before the decl does not close over it in Perl.
  my ($di, $psubs) = _post_decl_subs($pidx // _post_decl_index($stmts, $subs),
                                     $subs, $extent, $estmts, $decl);
  return if !defined $di && _caprefuse($canon, 'decl not top-level in its extent');
  my @post = @{$estmts}[$di + 1 .. $#$estmts];
  my @psubs = @$psubs;
  # A $force decl (oversized top-level extent — see _oversized_top_decls)
  # must be promoted regardless of capture; every other safety rule below
  # still applies, and the caller gates the file when we return falsy.
  my @cap_subs;
  return if !$force && !$self->_captured_in_subs(\@psubs, $canon, $extent, \@cap_subs)
    && _caprefuse($canon, 'not captured by a named sub after the decl');
  # File-unique variable declared at segment top level: promote under its OWN
  # name (the span pass's identity-unmangle rule).  The defvar cannot poison
  # a sibling `let` (no other declaration of the CANON file-wide -- a `my $x`
  # beside `%x` is another CL symbol, #3061 #6041), and keeping
  # the name neutralises every text hazard at once — interpolation, ${x}
  # deref-blocks and string eval all keep resolving to the same symbol
  # (exactly v1's defvar-under-original-name model).  Block-extent decls stay
  # on the mangled path: an identity defvar would outlive the block and
  # capture post-block package-global uses of the name.
  # #470: "no other declaration" was never the whole condition — the file must
  # not name the PACKAGE variable of that name either ($main::x / $::x /
  # our $x / an interpolated qualified read), or the promoted lexical and the
  # package variable share one cell.  Sigil-exact; when it fires the decl
  # takes the `$name__file__N` mangle below, eval guard included.
  # #2633: … and the unit must be the PROGRAM.  In any other unit the identity
  # cell is shared with the program and every other unit compiled into the
  # package, so the decl tries the MANGLE first (as a #470 name does), with a
  # unit-unique number; identity is only the FALLBACK where the mangle path
  # below would refuse — so nothing that promotes today stops promoting.
  my $id_ok = !$extent && ($self->{_file_decl_count}{$canon} // 0) == 1
    && $self->_own_name_cell_ok($canon);
  my $identity = sub {
    # An embedded decl here is already right on the veto path (one cell under
    # the original name, which is what identity means) — keep its emission.
    return if $emb_sym && _caprefuse($canon, 'embedded decl: identity = veto path');
    $self->{_file_lex_renamed}{$canon} = 1;
    my ($isym) = grep { $_->content eq $canon } @{ $decl->find('PPI::Token::Symbol') || [] };
    die "PCL internal: identity promotion of $canon found no declarator\n" if !$isym;
    # #2285's pair, per eval word since #2630 (and the segment map, by the
    # source name)
    $self->_publish_eval_cell($canon, $canon, $isym);
    $self->_reg_captures($canon, \@cap_subs);
    return 1;
  };
  if ($id_ok && $self->_program_unit) {
    $self->_filecell_note('cap', $canon, 'identity');
    return $identity->();
  }
  # A refusal on the mangle path: the identity fallback where it is eligible
  # (a non-program unit), else the ordinary refusal.  Returns the promotion's
  # result, so every refusal below reads `return $refuse->(WHY) if COND`.
  my $refuse = sub {
    my ($why) = @_;
    if ($id_ok) {
      $self->_filecell_note('cap', $canon, "fallback:$why");
      return $identity->();
    }
    _caprefuse($canon, $why);
    return;
  };
  # From here on the promotion RENAMES.  A capture through the DEFAULT of a
  # signature PPI handed over as ONE TOKEN (Token::Prototype -- the feature
  # pragma on the sub's own line, #455) is renamed in the token's text by
  # `_rewrite_var_uses` (`_rename_in_proto_defaults`, #4545); it refused here
  # before.
  # Sole HARD declaration of the bare name in this extent: only a same-level
  # (extent top-level) re-decl, or one the shadow machinery cannot scope (a
  # Compound head like `foreach my $x`), blocks the rename.  Every canon
  # counts only its OWN sigil (#3061): `$x`, `@x` and `%x` are three
  # variables, and every rewrite this promotion performs keys on the canonical
  # symbol -- token rewrites on ->symbol (PPI answers `@x` for `$x[0]`), the
  # interp fixer's scalar arm carries `(?![\[\{])` -- so a sibling of another
  # sigil can neither be renamed by nor block this one (array.t bug-70171 for
  # the container side; `my $e; my @e; sub rf { $e ? $e[1] : 0 }` for the
  # scalar side, which the old all-sigils count refused, killing the file).
  my $hard = $self->_hard_decl_count($estmts, $bare, $sig);
  return $refuse->("hard-decls=$hard in extent") if $hard != 1;
  # (#254 A-iv, s365: the blanket "family use (@x/%x/$#x) in extent" refusal
  # for a SCALAR promotion is GONE.  It predated the sigil-exact rewriter and
  # duplicated its knowledge as a veto: `$x` and `@x` are two variables, and
  # every rewrite this promotion performs already keys on the CANONICAL symbol
  # — the Symbol loop tests `$s->symbol eq '$x'`, which PPI answers `@x` for
  # the `$x[0]` element spelling; the ArrayIndex loop runs for `@`-canons only;
  # and the interp fixer's scalar arm carries `(?![\[\{])`, so `"$x[0]"` /
  # `"$x{k}"` in a string are left alone too.  Nothing in the rewrite was
  # relying on the veto, so keeping it only refused correct promotions — most
  # of them where the container is a DIFFERENT variable declared inside a sub
  # (`my ($name, $ref, @attrs) = @_;` beside a file `my $attrs`, op/attrproto.t).
  # The genuinely unreachable text shape, `${x}`, keeps its own refusal below.
  # Same sigil-exactness argument the CONTAINER path has used since array.t's
  # bug-70171 block, applied to the scalar side.)
  # (s316: the interp rewrite is shadow-aware — _rewrite_var_uses runs the
  # same $skip predicate over interpolated tokens as over symbols — so an
  # interpolated use alongside a shadow no longer refuses the promotion.
  # The `${x}` deref-block refusal below still stands: that shape is a
  # *text* form the token rewrites cannot reach at all, shadows or not.)
  # (The `${x}` deref-block refusal that sat here is GONE, task #2645: the
  # rewrite below reaches a code-level `${x}` through _brace_name_refs, the
  # helper the span pass has used since #264, and the interp fixer already
  # rewrites the braced spelling inside strings.  It was spelling- and
  # sigil-blind -- `@{x}` refused a promotion of `$x` -- and on refusal the
  # sub silently read the PACKAGE variable.)
  # M-F: a promoted SCALAR cell becomes eval-visible when its renamed decl
  # LOWERS — _reg_eval_capture at the defvar branches emits the alias call
  # (p-alias-eval-cell, ir-spec §9.1) at the decl's run position, and string
  # eval — literal AND dynamic — then reaches the cell by its original name
  # through the lookup's global fall-through.  So no eval refusal is needed,
  # EXCEPT for: containers (only scalar cells are aliased/alist-carried) and
  # the enclosing-outer-lexical shape (an outer `my $x` around the extent —
  # the site alist's let-bound pair precedes the global in lookup order, so
  # the deeper cell could never win; aliasing skips it, so keep the
  # refusal).  For those, a renamed cell stays invisible to string eval's
  # by-name lexical capture — refuse when a post-decl string eval could name
  # it.  eval BLOCKS are fine; a literal eval that never mentions the name
  # is fine.
  # #4461 (s537b): the alias is right only for a SEGMENT-extent cell, whose
  # lifetime is the file's; a BLOCK-extent cell takes the per-site pair (M5)
  # whatever encloses it -- the alias wrote the cell into the original-name
  # global, where it outlived the block (`{ my $got; sub rec {…} eval … }
  # print $got` printed the cell, perl the package variable).
  my $eval_pair = $sig eq '$' && !$extent;
  my $post_eval = 0;
  my $site_pair = 0;
  for my $st (@post) {
    next unless ref $st && $st->isa('PPI::Node');
    for my $w (@{ $st->find(sub { Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] }) {
      my $nx = $w->snext_sibling;
      next if !$nx || $nx->isa('PPI::Structure::Block');    # eval { } — fine
      if ($eval_pair) { $post_eval = 1; next }
      # E4.1 M5 (s353): a BLOCK-extent SCALAR (every one since #4461; the
      # static-variable idiom `my $x; { my $x; sub f { $x } eval q{$x} }`
      # first) does not refuse.  The promoted cell reaches these evals through a
      # PER-SITE capture-alist pair under the original name: registered
      # when the renamed decl lowers (see the _file_lex_renamed my-branch),
      # block-scoped for free by the existing _let_bound_vars save/restore,
      # and emitted innermost-first by the alist builder's __file__N strip
      # rule — so inside the block it precedes the outer let-bound pair,
      # and after the block it is gone.  Containers keep the refusal below:
      # the alist carries scalar cells only.
      if ($sig eq '$') { $site_pair = 1; next }
      my $why = _eval_operand_may_name($nx, $bare) or next;
      return $refuse->($why);
    }
  }
  # The eval waivers above rest on the decl LOWERING to its defvar (M-F), and
  # an embedded decl lowers inside its statement instead — refuse (#2534).
  return $refuse->('embedded decl with a later string eval')
    if $emb_sym && ($post_eval || $site_pair);
  my ($dsym) = $emb_sym ? ($emb_sym)
             : grep { $_->content eq $canon }
               @{ $decl->find('PPI::Token::Symbol') || [] };
  return $refuse->('decl symbol not found') if !$dsym;
  my $newbare = $bare . '__file__' . $self->{_file_lex_counter}++;
  my $skip = sub {
    my ($s) = @_;
    return 1 if $self->_symbol_is_declarator($s);
    return 1 if !$self->_refers_to_decl($s, $canon, $dsym);   # a shadow's use: the binder (1c port 3)
    return 0;
  };
  # Declarator first (its RHS keeps the original name — it reads the OUTER
  # variable), then every post-declaration use, skipping shadow scopes.
  _reg_rename($canon, $sig . $newbare, ':captured');
  $self->_reg_captures($sig . $newbare, \@cap_subs);
  # The declaring STATEMENT is evaluated before the name exists (perl
  # introduces a `my` after its statement; an embedded decl's statement
  # likewise), so the declarator alone is renamed there; its uses are
  # @post's, rewritten next.
  $dsym->set_content($sig . $newbare);
  $self->_rewrite_var_uses(\@post, $canon, $newbare, $extent, $skip);
  $self->{_file_lex_renamed}{ $sig . $newbare } = 1;             # drives the defvar lowering
  # #2644: is every EXECUTION of this declaration a new variable for its
  # helpers?  Read by the decl lowering (_fresh_cell_wrap).
  if (my $kind = $self->_fresh_cell_kind($decl, $extent, \@cap_subs, $force || $emb_sym)) {
    $self->{_fresh_cell}{ $sig . $newbare } = $kind;
  }
  # #2633: a decl that would have been an identity cell (a non-program unit's
  # top-level file lexical) is still a LEXICAL to the segment's string evals —
  # published through the SAME #2285 pair, now naming the mangled cell.
  $self->_filecell_note('cap', $canon, 'mangle') if $id_ok;
  # #2630: every segment-extent SCALAR cell (and the would-be identity cell of
  # any sigil, as before) is published to the eval words that see it -- the
  # #470 mangle of a name the file also spells qualified included.  A block
  # cell takes the M5 site pair instead (_eval_reach_promoted).
  $self->_publish_eval_cell($canon, $sig . $newbare, $dsym)
    if !$extent && ($sig eq '$' || $id_ok);
  $self->{_emb_promoted}{ $sig . $newbare } = 1 if $emb_sym;     # its cell: _lower_block's embedded arm
  # M-F backstop: the eval refusals above were waived on the promise that
  # _reg_eval_capture runs when this decl lowers to its defvar.  If the decl
  # instead lowers inside a v1-seam expression (do-block, anon-sub body, …)
  # the defvar branch never runs and the promise breaks — the end-of-parse
  # check dies (→ v1) on any name still pending.  Only armed when a post-decl
  # string eval actually exists.
  $self->{_pending_eval_caps}{ $sig . $newbare } = 1 if $eval_pair && $post_eval;
  # M5 (s353): the enclosing-outer shape's waiver carries the same promise —
  # the per-site pair is registered only by the native decl lowering, which
  # also clears the pending flag.
  if ($site_pair) {
    $self->{_eval_block_cells}{ $sig . $newbare } = 1;
    $self->{_pending_eval_caps}{ $sig . $newbare } = 1;
  }
  warn "CAPPROMOTE $canon -> $sig$newbare (extent="
    . ($extent ? "block@" . $extent->location->[0] : 'segment')
    . ", eval_pair=$eval_pair, post_eval=$post_eval)\n" if $ENV{PCL_SPAN_DEBUG};
  return 1;
}

# THE CAPTURE MANIFEST (task #1035 step 3, `:captures` on p-sub).  A named sub
# that closes over a file lexical is exactly why that lexical becomes a package
# CELL, and the pair is recorded HERE, where the compiler proves it -- the
# printer never re-derives it from the sub's body.  Keyed by the PPI sub node,
# so two same-named subs in different packages cannot be confused.
# #2644 (s543ab): perl gives EVERY execution of a `my` its own variable, and a
# promoted cell is one global per declaration -- so where the helpers that read
# the cell are themselves created per execution, the declaration's run position
# must install a fresh value (`p-my-cell`, ir-spec 2b.3a).  Two cases, the
# answer is the cell's KIND (undef = the define-once cell, unchanged):
#   'block' -- a BLOCK extent whose every capturer is a `my sub`: perl clones a
#             lexical sub per execution of its scope, bound to that execution's
#             variables (a sub called twice, a recursion, a loop body).  A NAMED
#             capturer is the "will not stay shared" family (it keeps the FIRST
#             instance; docs/not-supported.md ns-will-not-stay-shared) and a
#             BEGIN / END block runs once: both keep the shared cell.
#   'unit'  -- the SEGMENT of a non-program unit (a `do FILE`, an eval STRING, a
#             module): the same text compiled again is a new pad, and its subs
#             (redefined by the new load) bind to it.  The variable is created
#             by the unit's LOAD (_push_promoted_cells), before its BEGIN
#             blocks run -- so `my $x; BEGIN { $x = ... }` (#2633's b2.pl) and a
#             BEGIN calling a sub that writes it keep what BEGIN stored.  The
#             PROGRAM runs once: unchanged.
# $skip: a size-forced or expression-embedded declaration lowers elsewhere.
sub _fresh_cell_kind {
  my ($self, $decl, $extent, $cap_subs, $skip) = @_;
  return undef if $skip;
  return undef if !$decl->isa('PPI::Statement::Variable') || ($decl->type // '') ne 'my';
  return undef if !@$cap_subs;
  if ($extent) {
    return undef if grep { $_->isa('PPI::Statement::Scheduled') || ($_->type // '') ne 'my' }
                    @$cap_subs;
    return 'block';
  }
  return undef if $self->_program_unit;
  return 'unit';
}

sub _reg_captures {
  my ($self, $cell, $subs) = @_;
  push @{ $self->{_capture_manifest}{ refaddr($_) } }, $cell for @$subs;
  return;
}

# True when $canon (sigil-aware, via ->symbol) is used inside a NAMED sub whose
# body lies within $extent (any sub in the segment when $extent is undef).  A
# block-scoped lexical can only be captured by a sub textually inside its block.
# $found (optional, task #1035 step 3): collect EVERY capturing sub instead of
# stopping at the first, so the promotion can record which subs close over the
# cell it is about to mint.  Absent -> the ordinary first-hit answer, unchanged.
sub _captured_in_subs {
  my ($self, $subs, $canon, $extent, $found) = @_;
  (my $bare = $canon) =~ s/^[\$\@\%]//;
  for my $sub (@$subs) {
    next if $extent && !_elem_within($sub, $extent);
    # ONE capture test, the same one the GATE uses (`_check_sub_captures`):
    # Symbol uses, `$#name`, and quoted/heredoc/regex mentions — the last
    # because string eval reaches a lexical by NAME (`eval '$yyy'`), M-F.
    #
    # This function used to run its own Symbol and ArrayIndex loops FIRST,
    # a shadow-BLIND duplicate of what _block_captures_name does two lines
    # later: `$s->symbol eq $canon` counted a sub's OWN `my $x` uses as a
    # capture of a same-named file lexical.  For a `my` the block lowers as
    # a let that shadows the promoted cell, so the extra promotion was
    # merely wasteful — but for a `my` EMBEDDED in another statement
    # (`… if my $x = …`, `++my $x->{k}`) the embedded-my let is skipped for
    # promoted names, and the sub then WROTE THE FILE LEXICAL: state leaked
    # across calls and the outer variable was clobbered (#265, silent wrong).
    # Deleting the blind loops makes the promoter and the gate agree, which
    # is the standing rule (detector and rewriter share one resolver) — and
    # since #485 they agree through ONE function, so the promoter also sees
    # the signature DEFAULTS and discounts the signature PARAMETERS.
    next unless $self->_sub_captures_name($sub, $bare, { $canon => 1 });
    return 1 unless $found;
    push @$found, $sub;
  }
  return $found && @$found ? 1 : 0;
}

# Could the string eval whose operand starts at $nx (the token after `eval`)
# NAME the variable $bare?  A DYNAMIC operand (no literal text) can; a literal
# text can when it spells the name with a sigil (`$x` `@x` `%x` `${x}` ...).
# Returns the refusal reason, or undef.  ONE reading for the capture promoter's
# container refusal and the eval site's `our` alias list (#2557).
sub _eval_operand_may_name {
  my ($nx, $bare) = @_;
  my @q = $nx->isa('PPI::Token::Quote') ? ($nx)
        : $nx->isa('PPI::Structure::List')
          ? @{ $nx->find('PPI::Token::Quote') || [] } : ();
  return 'dynamic string eval after decl' if !@q;
  # `$#name` / `$#{name}` spell the array too (s543h: the `our` alias list
  # reads this; before, `eval q{$#a}` did not count as naming @a).
  return 'string eval names the lexical'
    if grep { $_->content =~ /(?:[\$\@\%]|\$\#)\s*\{?\s*\Q$bare\E\b/ } @q;
  return undef;
}

# M-F (s295 ALIAS rule, ir-spec §9.1): make a renamed (mangled) SCALAR cell
# reachable by string eval under its ORIGINAL name — including from code the
# eval transpile itself emitted (a sub defined inside an eval string whose
# nested eval names it), which no codegen-site alist can ever know about.
# Emits (p-alias-eval-cell '$x $x__file__N) for the decl's RUN position: the
# quoted UNQUALIFIED symbol is interned by the reader under the section's
# in-package = the declaring package, so the alias writes the original-name
# global there — the very slot p-eval-lex-lookup's global fall-through (and
# any plain un-renamed defvar'd lexical) uses.  One storage location per
# name, TIME-ORDERED exactly like v1's defvar model: a later same-name
# declaration takes over the name from the moment it executes.  Returns the
# CLForms.
sub _reg_eval_capture {
  my ($self, @vars) = @_;
  my @forms;
  for my $var (@vars) {
    next unless $var =~ /^\$\w+__file__\d+$/;
    (my $orig = $var) =~ s/__file__\d+$//;
    push @forms, ['p-alias-eval-cell', "'$orig", $var];
    delete $self->{_pending_eval_caps}{$var} if $self->{_pending_eval_caps};
  }
  return @forms;
}

# How a string eval reaches a PROMOTED (renamed) scalar cell -- decided here
# once for every declaration branch that lowers one (_lower_decl_list's
# single-scalar AND multi-name branches; the multi one emitting the alias
# unconditionally kept #4461 alive for `my ($r, $c);`, s537b).  A BLOCK-extent
# cell (`_eval_block_cells`: M5, s353; every block cell since #4461) gets NO
# global alias -- the alias would outlive the block, and a later
# p-alias-eval-cell would clobber an OUTER promotion's alias for the same
# name.  It joins the eval-site capture alists under its ORIGINAL name (the
# alist builder strips __file__N, innermost-first), scoped to the block by the
# enclosing save/restore of _let_bound_vars.  Deliberately NOT _reg_lex:
# _live_lex would re-trip the nested-sub hoist gate, and _seg_lex is unneeded
# (_forward_global_decls already skips _file_lex_renamed names).  Any other
# promoted cell gets the M-F alias (_reg_eval_capture) when the file has a
# string eval.  Returns the CLForms to emit after the assignment.
sub _eval_reach_promoted {
  my ($self, @names) = @_;
  my @forms;
  for my $name (@names) {
    if ($self->{_eval_block_cells} && $self->{_eval_block_cells}{$name}) {
      $self->{_let_bound_vars}{$name} = 1;
      delete $self->{_pending_eval_caps}{$name} if $self->{_pending_eval_caps};
    } elsif ($self->{_eval_cell_published}{$name} && $self->_program_unit) {
      # #2630 (s543h): every eval word whose pad sees the cell carries its pair
      # (_publish_eval_cell), so the PROGRAM needs no alias -- which wrote the
      # lexical's box into the package global of its name: with `$main::d`
      # also spelled (the #470 mangle) the qualified write clobbered the
      # lexical.  A non-program unit keeps it (#2640: a named sub defined in
      # an eval string reaches the unit's lexical no other way, measured).
      delete $self->{_pending_eval_caps}{$name} if $self->{_pending_eval_caps};
    } elsif ($self->{_file_has_str_eval}) {
      push @forms, $self->_reg_eval_capture($name);
    }
  }
  return @forms;
}

# ---- W8.5 shared shadow-rename machinery ----------------------------------
# A `my $x` whose scope is a subtree we can delimit (a fallback block, a
# condition-my's construct) can be renamed to a fresh name so it stops
# colliding with an outer lexical or a package global of the same name.
# Perl visibility rule honoured: uses in the SAME statement after the `my`
# (`my $x = $x`) still see the OUTER variable, so only the declared symbol
# itself and symbols AFTER the declaration statement are renamed.

# A CODE-level brace-deref of the bare name — `${x}` / `@{x}` / `%{x}` /
# `$#{x}` spelled as Cast (or the `$#` Magic) + Block whose sole content is
# the bare word — references the variable through a Word token the symbol
# rewrite never sees, so a rename would split the variable.  The blockers
# refuse on THIS shape only (E4.1 M2, s353); the old whole-content text scan
# also tripped on "${x}" inside string literals, which _interp_fixer now
# rewrites (both live Moo events were that spelling, probed to their source
# lines in Method::Generate::{Constructor,Accessor}).
# `${name}` / `@{name}` / `%{name}` / `$#{name}` written at CODE level is NOT a
# deref of an expression — it is a fancy spelling of `$name` / `@name` /
# `%name` / `$#name`.  PPI spells it Cast + Block-containing-one-Word, so there
# is no Symbol token and every Symbol-driven pass is blind to it: that blindness
# is what made a spanning `${x}` read EMPTY instead of gating (#264).  ONE
# helper answers "which canonical variables does this node mention that way",
# and both the BINDER (its brace refs, so the span detector) and the span
# RENAMER consume it — they must agree about what a use is, which is the whole
# point.
# Returns [ $word_token, $canon ] pairs; the token is the rename target.
# `${ $ref }` / `${\ …}` / `@{[ … ]}` hold a Symbol or an expression, not a
# lone Word, so they are correctly not claimed.
sub _brace_name_refs {
  my ($node) = @_;
  return [ map { brace_name_of($_) // () } @{ $node->find('PPI::Structure::Block') || [] } ];
}

# The ONE reading of a brace NAME, per block: [ $word_token, $canon, $sigil ]
# when the Block $b is the `{name}` of a code-level `${name}` / `@{name}` /
# `%{name}` / `$#{name}` (or an all-digit `{1}`), else undef.  $sigil is the
# spelling's own (`$` `@` `%` `$#`), $canon the variable it names.  Every
# consumer asks this: the binder and the span renamer (through
# _brace_name_refs), the region requalifier, and the `local` plan
# (Pl::Stmt::brace_names_plain, s543l #5372 #5371: `local ${h}{k}` is
# `local $h{k}`).
sub brace_name_of {
  my ($b) = @_;
  my $prev = $b->sprevious_sibling or return undef;
  my $sig = $prev->isa('PPI::Token::Cast') ? $prev->content
          : ($prev->isa('PPI::Token::Magic') && $prev->content eq '$#')
            ? '$#' : return undef;
  my @kids = grep { $_->significant } $b->children;
  return undef unless @kids == 1 && $kids[0]->isa('PPI::Statement');
  my @t = grep { $_->significant } $kids[0]->children;
  # A Word, or an all-DIGIT Number (#5370, s543k: `${1}` is `$1`, never a
  # block -- the lowering's own predicate, PExpr::_block_sole_digits).
  return undef unless @t == 1 && (($t[0]->isa('PPI::Token::Word')
                                   && $t[0]->content =~ /^\w+$/)  # a qualified name is no lexical
                                  || defined Pl::PExpr::_block_sole_digits($b));
  return undef if $sig !~ /^(?:\$|\@|%|\$#)$/;   # `\{name}`, `&{name}`: not ours
  # A SUBSCRIPT after the block names the CONTAINER, exactly as for the
  # unbraced spelling (task #2645): `${x}[1]` is an element of @x, `${x}{k}`
  # and `@{x}{k}` of %x, `%{x}[1]` a kv-slice of @x.  Without this, a rename
  # of `$x` would have rewritten @x's element.
  my $nx  = $b->snext_sibling;
  my $sub = ($nx && $nx->isa('PPI::Structure::Subscript'))
          ? substr($nx->content, 0, 1) : '';
  my $kind = $sig eq '$#'  ? '@'
           : $sub eq '['   ? '@'
           : $sub eq '{'   ? '%'
           : $sig;
  return [ $t[0], $kind . $t[0]->content, $sig ];
}

sub _has_code_brace_deref {
  my ($root, $bare) = @_;
  return scalar grep { $_->[1] =~ /^[\$\@\%]\Q$bare\E$/ }
                @{ _brace_name_refs($root) };
}

# How many `my`/`state` DECLARATION events of $name (sigil'd) sit anywhere
# under $root — nested ones included: two is a re-shadow.  Counts the
# declaring WORDS, so `my ($x, $x)` is one event, as the two blockers always
# counted it.
sub _count_decls_of {
  my ($root, $name) = @_;
  my %seen_word;
  return scalar grep { $_->[1]->content eq $name && !$seen_word{ $_->[0] }++ }
                _decl_syms_under($root, nested => 1);
}

# Reasons renaming `my $x` within $root is NOT safe; undef when safe.
sub _shadow_rename_blocker {
  my ($self, $root, $sym, $eval_ok, $shadow_ok, $eval_root) = @_;
  my $old = $sym->content;
  return "non-scalar" unless $old =~ /^\$\w+$/;
  (my $bare = $old) =~ s/^\$//;
  # More than one my/state declaring this name in $root → nested re-shadow;
  # a single positional rename would merge the scopes — unless the caller
  # renames SHADOW-AWARE ($shadow_ok, #254 B-ii): _rename_binding renames
  # exactly one binding's uses, so an inner declaration and its scope keep
  # theirs and the two variables stay two variables.
  my $decls = _count_decls_of($root, $old);
  return "multiple declarations" if $decls != 1 && !$shadow_ok;
  return "no declaration" if $decls == 0;
  # Interpolated uses ("$x" / /$x/ / "${x}" / heredoc / <$x>) are handled:
  # the rename (_rename_binding) rewrites them via _interp_fixer (M-A;
  # braced spellings since M2, s353).  Only a CODE-level brace-deref
  # (`${x}` as Cast+Block — the name lives in a Word token the symbol
  # rewrite never sees) keeps the refusal; the old whole-content text scan
  # also tripped on "${x}" inside string literals (both live Moo events).
  return "brace-deref" if _has_code_brace_deref($root, $bare);
  # String eval captures lexicals BY NAME (session-250 alist) — the eval'd
  # code would look for the original name.  eval-BLOCKS are fine.  $eval_ok
  # waives this (M-F): the seam my-shadow rename produces a LET-BOUND
  # `$x__shadow__N`, which _eval_lexical_alist strips back to the original
  # key (innermost-first), so string eval — literal and dynamic — still
  # reaches the shadow.  A top-level-of-sub SCALAR state rename waives it
  # too (s418, #401): its cell rides the alist via _eval_state_captures.
  # Other state/cond renames produce cells the alist does not carry, so
  # they keep the refusal.
  # $eval_root narrows the scan to the region the NAME is actually visible in
  # (the state handler passes a decl's own inner block, #1501): a string eval
  # outside that region can never resolve the name, so it is not a blocker.
  unless ($eval_ok) {
    my $er = $eval_root // $root;
    for my $w (@{ $er->find(sub { Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] }) {
      my $nx = $w->snext_sibling;
      return "string eval" unless $nx && $nx->isa('PPI::Structure::Block');
    }
  }
  return undef;
}

# Every occurrence of $name under $root lies inside $region.  The state
# handler's test for "this inner-block declaration's name is not used anywhere
# else in the sub", so its positional rename cannot reach past the block and
# the string-eval refusal only has to look at the block (#1501, s473t4).
# Conservative on purpose: an occurrence is any Symbol token with the name AND
# any token whose TEXT spells it after a `$` (interpolation, "${x}"), so a
# false positive only keeps the existing refusal.
sub _symbol_confined_to {
  my ($root, $region, $name) = @_;
  (my $bare = $name) =~ s/^[\$\@\%]//;
  for my $tok ($root->tokens) {
    next if $tok->isa('PPI::Token::Whitespace') || $tok->isa('PPI::Token::Comment');
    next unless ($tok->isa('PPI::Token::Symbol') && $tok->content eq $name)
             || $tok->content =~ /\$\{?\Q$bare\E\b/;
    my $in = 0;
    for (my $p = $tok; $p; $p = $p->parent) { if ($p == $region) { $in = 1; last } }
    return 0 unless $in;
  }
  return 1;
}

# Container (`state @x` / `state %h`) variant of _shadow_rename_blocker: same
# multiple-declaration and brace-deref refusals (keyed on the full sigil'd
# name), plus the classic string-eval refusal.  Interpolated `@x` text is
# handled by the rename's interp fixer (M-A), like scalars.
sub _state_container_blocker {
  my ($self, $root, $sym, $eval_ok) = @_;
  my $old = $sym->content;
  (my $bare = $old) =~ s/^[\@\%]//;
  my $decls = _count_decls_of($root, $old);
  return "multiple declarations" if $decls != 1;
  return "brace-deref" if _has_code_brace_deref($root, $bare);
  # $eval_ok (s299, __shadow__ renames only): the eval capture alist strips
  # the __shadow__N suffix back to the original name sigil-agnostically, so
  # string eval still reaches a container shadow.  state renames produce
  # cells the alist does not carry, so they keep the refusal.
  unless ($eval_ok) {
    for my $w (@{ $root->find(sub { Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] }) {
      my $nx = $w->snext_sibling;
      return "string eval" unless $nx && $nx->isa('PPI::Structure::Block');
    }
  }
  return undef;
}

# ---------------------------------------------------------------------------
# LEXICAL SUBS — `my sub NAME {…}` / `state sub NAME {…}` (#337).
#
# A lexical sub is a LEXICAL: its name is visible from the declaration to the
# end of the enclosing block, two declarations of the same name in different
# scopes are two DIFFERENT subs, and a call (or `\&NAME`) resolves to the one
# whose scope it sits in.  PCL compiles every named sub as a PACKAGE sub, so
# before this pass the second `my sub x` OVERWROTE the first and every
# reference — including one captured in a closure built before it — resolved
# to whichever was defined LAST.  Silent: no warning, no die, a wrong value
# (probed vs perl 5.40.3: `8 3` there, `3 3` here).
#
# The fix is what the _rename_* family already does for `my $x`: give the
# declaration a scope-unique name and rewrite the uses its region owns.  The
# region runs from the DECLARATION — not from the top of the block: a call
# BEFORE it still reaches the package sub (probed) — to the end of the
# enclosing scope, and STOPS at a sibling redeclaration of the same name in
# that scope (the #296-B2 rule).  Nesting needs no separate shadow test: a use
# is claimed by the covering declaration with the LATEST start, which is by
# construction the innermost one in scope there.
#
# DELIBERATELY unchanged (the last four registered in docs/not-supported.md):
#   * `our sub` — that IS a package sub, and it already matches perl.  (One
#     exception: a keyword-NAMED `our sub if` — its bare uses are not callable
#     by that name, see below.)
#   * a body's call to its own name (`my sub rec { rec(…) }`): perl DIES
#     there (a `my sub` is not in scope inside itself), PCL resolves it to
#     the sub — principle 9, PCL is the more permissive one.
#   * a lexical sub reached from a STRING eval: perl finds it in the pad, PCL
#     cannot see into the string.
#   * a fresh closure per loop iteration (`for my $i (…) { my sub g {…} }`) —
#     the hoisted-CV residue of #347's "will not stay shared" family, sized
#     separately; a rename cannot express it.
#
# A lexical sub named after a STATEMENT-MODIFIER KEYWORD (`state sub if ()
# { 44 }`, which perl allows and t/op/lexsub.t asserts with `my $x = if if if`)
# is renamed POSITION-AWARE, because that is perl's own rule: toke.c looks a
# bareword up as a lexical sub only when it is not in operator position
# (`PL_expect != XOPERATOR`), so the statement deparses as `(my $x = if()) if
# if()` — the first and third `if` are the sub, the middle one stays the
# modifier.  Renaming all three (what this pass did through s428) made it
# three juxtaposed calls no grammar can lower; renaming none (the keyword
# parse) was a zero-condition `(p-if)`.  See _word_in_operator_position.  The
# `our sub if` spelling is the same rule with a different callable name: perl
# aliases the lexical `if` to `&main::if`, and PCL's bare `if` is the keyword
# at every site, so its term-position uses are spelled `main::if` (the
# declaration itself stays `our sub if` — it IS the package sub).  Task
# #374(b), B3.3 of docs/b3-operand-collapse-s428.md.
sub _rename_lexical_subs {
  my ($self, $doc) = @_;
  my @decls;
  for my $st (@{ $doc->find('PPI::Statement::Sub') || [] }) {
    next if $st->isa('PPI::Statement::Scheduled');
    my $type = $st->type // '';
    my $name = $st->name;
    next if !defined $name || $name !~ /^\w+\z/;      # never qualified
    my $keyword = Pl::PExpr::Config::is_statement_modifier($name);
    next if $type ne 'my' && $type ne 'state' && !($type eq 'our' && $keyword);
    # `my sub b;` declares the name but defines nothing — it OPENS a region
    # like a bodied declaration, and the `sub b {…}` that fills it in later is
    # renamed by _lexsub_renamable's package-sub arm, because that is what
    # perl does with it.  This is perlsub's own idiom for mutually recursive
    # lexical subs, and leaving the pair alone left BOTH halves package subs,
    # so two scopes clobbered each other exactly as #337's core bug did
    # (probed: `{ my sub c; sub c {"c1"} print c() } { my sub c; sub c {"c2"}
    # print c() }` — perl `c1 c2`, PCL `c2 c2`).  Task #376(a).
    my $scope = _lexsub_scope($st) or next;
    push @decls, { st => $st, name => $name, scope => $scope,
                   our => $type eq 'our' ? 1 : 0, keyword => $keyword,
                   # a `()` prototype makes every call a TERM (the operator-
                   # position question below) — the same answer
                   # _scan_document_terms gives for a `sub NAME ()`.
                   empty => (grep { $_->isa('PPI::Token::Prototype')
                                    && $_->prototype =~ /^\s*\z/ } $st->schildren) ? 1 : 0 };
  }
  return if !@decls;

  my %idx;
  my $n = 0;
  $idx{ refaddr $_ } = $n++ for $doc->tokens;
  for my $d (@decls) {
    $d->{start} = $idx{ refaddr( ($d->{st}->tokens)[0] ) };
    $d->{stop}  = $idx{ refaddr( _last_token($d->{scope}) ) };
    # `our sub if` keeps its name (it IS the package sub) — only the SPELLING
    # of its uses changes, see _lexsub_spelling.
    $d->{new}   = $d->{our} ? $d->{name}
                : sprintf '%s__lexsub__%d', $d->{name}, ++$self->{_lexsub_counter};
    # A `:prototype(…)` attribute's record (from_attr, left by the pre-pass
    # under the SOURCE name) travels with the rename: sub_proto_text reads it
    # by the definition's name to print the p-sub `:prototype` fact (#2533,
    # s500a — t/op/attrproto.t `my sub lexsub1(bar) : prototype(baz)`).
    my $attr_rec = $self->environment->raw_prototype($d->{name});
    $self->environment->add_prototype($d->{new}, $attr_rec)
      if $d->{new} ne $d->{name} && $attr_rec && $attr_rec->{from_attr};
  }
  # A sibling redeclaration in the SAME scope ends the earlier one's claim
  # (#296-B2).  It ends it AT the declarator, not after the statement: unlike
  # `my $a = "[$a]"`, a sub declaration's own body is the new sub's, which is
  # also what keeps a self-recursive body resolving to itself.
  for my $d (@decls) {
    for my $o (@decls) {
      next if refaddr($o) == refaddr($d) || $o->{name} ne $d->{name};
      next if refaddr($o->{scope}) != refaddr($d->{scope});
      next if $o->{start} <= $d->{start};
      $d->{stop} = $o->{start} - 1 if $o->{start} - 1 < $d->{stop};
    }
  }
  my %by_name;
  push @{ $by_name{ $_->{name} } }, $_ for @decls;

  # The declaration covering a use of $name at token index $i: the one with the
  # LATEST start among those whose region contains it — the innermost in scope.
  my $covering = sub {
    my ($name, $t, $i) = @_;
    my $win;
    for my $d (@{ $by_name{$name} || [] }) {
      next if $i < $d->{start} || $i > $d->{stop};
      next if !_has_ancestor($t, $d->{scope});
      $win = $d if !$win || $d->{start} > $win->{start};
    }
    return $win;
  };

  # The ONE oracle for "is this bareword a term" the operator-position
  # question needs (constants, `()` subs, 0-ary builtins — the repairs' own).
  my $word_is_term = sub { $self->_word_is_term($_[0], $doc) };
  my %call;   # refaddr of a Word this pass made a `()` CALL — it ends a term
  for my $t ($doc->tokens) {
    my ($name, $sigil) = _lexsub_use_name($t);
    if (defined $name) {
      next if !$by_name{$name};
      my $win = $covering->($name, $t, $idx{ refaddr $t }) or next;
      next if !_lexsub_renamable($t, $win->{st});
      _rewrite_lexsub_use($t, $sigil, $win, _lexsub_spelling($win, $t),
                          \%call, $word_is_term);
      next;
    }
    next if !_interp_token_candidate($t);
    my $i = $idx{ refaddr $t };
    my %ren;
    for my $nm (keys %by_name) {
      my $win = $covering->($nm, $t, $i) or next;
      $ren{$nm} = { d => $win, new => _lexsub_spelling($win, $t) };
    }
    next if !%ren;
    _fix_interp_token($t, sub { _fix_lexsub_interp($_[0], \%ren, $word_is_term) });
  }
  return;
}

# One use of a lexical sub, rewritten to its new spelling — unless it is a
# keyword-named sub's Word in OPERATOR position, where perl reads the keyword
# (see _word_in_operator_position).  $call collects the Words this pass turned
# into `()` calls, because the token AFTER such a call is in operator
# position and the classifier must see that before the next token is read.
# Shared by the token stream and the interpolated-code walk (rule 11: one
# classifier).  Returns 1 if the token was rewritten.
sub _rewrite_lexsub_use {
  my ($t, $sigil, $d, $spelling, $call, $word_is_term) = @_;
  if ($sigil eq '' && $d->{keyword}) {
    return 0 if _word_in_operator_position($t, $call, $word_is_term);
    $call->{ refaddr $t } = 1 if $d->{empty};
    _reclass_keyword_call_site($t);
  }
  $t->set_content($sigil . $spelling);
  return 1;
}

# perl's toke.c consults the pad for a lexical sub named by a bareword only
# when `PL_expect != XOPERATOR`; in operator position the word is whatever
# else it is — for the six statement modifiers, the keyword.  That is what
# makes `my $x = if if if` read `(my $x = if()) if if()` (deparsed, perl
# 5.40.3).  Operator position = the previous significant token ENDS A TERM:
# _ends_term (the repairs' oracle: a value, `)`, `]`, a subscript's `}`), a
# bareword TERM (a constant, a `()` sub, a 0-ary builtin — $word_is_term), or
# a `()` call this very pass just produced ($call).  A previous Word that IS a
# modifier keyword is an operator, never a term, whatever the document's
# term set says about the name (the set is by NAME and cannot tell the two
# positions apart).  The PPI statement class is NOT consulted: PPI makes a
# Compound of any statement-initial keyword Word — `(unless, 2)` inside a
# list, a bare `if;` — and perl reads both as the sub; a real `if (…) {…}`
# in the sub's scope is a perl compile error ("Too many arguments for if"),
# so valid input never has one to protect.
# PPI lexed the KEYWORD, and three of its structural decisions are wrong for
# the sub call the Word now is; they are repaired IN PLACE (no reparse — the
# precedent was the label-merge repair in _normalize_anon_sub_attrs, deleted
# s527b when PCL's PPI stopped making `sub :` a label):
#   * a statement-initial one opened a COMPOUND statement (`if;`, `map { if }
#     …`, `(unless, 2)`) — it is an ordinary expression statement, of the
#     class PPI gives the parent's other children;
#   * PPI also ENDS that compound at the first token it cannot fit (`(for,
#     for)` → Compound(for) + Expression(, for)) — the orphan sibling is the
#     rest of the same expression and is joined back, unless a `;` really did
#     end the statement;
#   * a `(…)` right after it was built as a CONDITION (`my $w = if();`) — it is
#     the call's argument list, the shape the term grammar has no case for
#     ("Missing case: [", probed on both trees).
sub _reclass_keyword_call_site {
  my ($t) = @_;
  my $par = $t->parent;
  if ($par && ref($par) eq 'PPI::Statement::Compound'
      && refaddr($par->schild(0)) == refaddr($t)) {
    my $gp = $par->parent;
    bless $par, ($gp && ($gp->isa('PPI::Structure::List')
                      || $gp->isa('PPI::Structure::Condition')
                      || $gp->isa('PPI::Structure::Constructor')))
                ? 'PPI::Statement::Expression' : 'PPI::Statement';
    my $last = ($par->schildren)[-1];
    my $next = $par->snext_sibling;
    if ($next && ref($next) =~ /^PPI::Statement(?:::Expression)?\z/
        && !($last->isa('PPI::Token::Structure') && $last->content eq ';')) {
      for my $c ($next->children) {
        $next->remove_child($c);
        $par->add_element($c);
      }
      $next->delete;
    }
  }
  my $nx = $t->snext_sibling;
  bless $nx, 'PPI::Structure::List'
    if $nx && ref($nx) eq 'PPI::Structure::Condition';
  return;
}

sub _word_in_operator_position {
  my ($t, $call, $word_is_term) = @_;
  my $pv = _prev_sig_token($t) or return 0;
  return 1 if _ends_term($pv);
  return 0 if !$pv->isa('PPI::Token::Word');
  return 1 if $call->{ refaddr $pv };
  return 0 if Pl::PExpr::Config::is_statement_modifier_word($pv);
  return $word_is_term->($pv->content) ? 1 : 0;
}

# Interpolated CODE — `"@{[ f() ]}"`, `"${\ f() }"`, the same inside a heredoc
# or a regex — is compiled from the STRING's TEXT, not from these tokens, so a
# rename that only rewrote the token stream left the embedded call pointing at
# a package sub that no longer exists (loud: "the function main::pl-f is
# undefined" — found by a probe, this pass caused it).  Rewrite the embedded
# code too.  The spans come from Pl::InterpScan (standing rule §8: new
# interpolation behavior lives there or nowhere), and the code inside a span is
# classified by the SAME predicate as the token stream — by parsing it as what
# it is, Perl, rather than by matching the name in text where it could equally
# be a string, a hash key or a method name.
#
# Signature is _interp_fixer's: rewrite $_[0] in place, return a hit count.
sub _fix_lexsub_interp {
  my ($ren, $word_is_term) = @_[1, 2];      # $_[0] is rewritten IN PLACE
  return 0 if !grep { $_[0] =~ /\b\Q$_\E\b/ } keys %$ren;
  my @ev = grep { ($_->{form} // '') eq 'expr' && $_->{expr_span} }
           @{ Pl::InterpScan::scan($_[0]) };
  return 0 if !@ev;
  my $hits = 0;
  for my $ev (reverse @ev) {                # right to left: spans stay valid
    my ($s, $e) = @{ $ev->{expr_span} };
    my $new = _rename_lexsub_in_code(substr($_[0], $s, $e - $s), $ren, $word_is_term);
    next if !defined $new;
    substr($_[0], $s, $e - $s) = $new;
    $hits++;
  }
  return $hits;
}

# One embedded-code span, renamed.  Returns the new text, or undef when
# nothing in it was a use of a lexical sub.
sub _rename_lexsub_in_code {
  my ($code, $ren, $word_is_term) = @_;
  # Lazy: this file is loaded FROM Pl::Parser, so a compile-time
  # `use` would be circular; a runtime require is a %INC lookup once loaded.
  require Pl::Parser;
  my $mini = eval { Pl::Parser::fragment_doc($code) } or return undef;
  my $hit = 0;
  my %call;
  for my $t ($mini->tokens) {
    my ($name, $sigil) = _lexsub_use_name($t);
    next if !defined $name;
    my $r = $ren->{$name} or next;
    next if !_lexsub_renamable($t, $r->{d}{st});
    $hit = 1 if _rewrite_lexsub_use($t, $sigil, $r->{d}, $r->{new}, \%call, $word_is_term);
  }
  return $hit ? $mini->serialize : undef;
}

# The renamed name as THIS token has to spell it.  A lexical sub is scoped to
# the file or block, never to a package — but PCL resolves a bare name in the
# package in effect at the token, so a use (or the definition) written under a
# different `package NAME;` must name the declaring package explicitly, or it
# reaches a sub that does not exist there (probed: `my sub helper {"H"};
# package Other; sub go { helper() }` → perl H, PCL "the function
# Other::pl-helper__lexsub__N is undefined").  The resolver is the one the
# variable-rename family already uses — rule 11: no second package walk.
# Task #376(c).
sub _lexsub_spelling {
  my ($d, $t) = @_;
  my $decl_pkg = _pkg_in_effect_at($d->{st});
  # A keyword-named `our sub if`: the bare name is the keyword at EVERY site,
  # so the only spelling that reaches the package sub is the qualified one —
  # in the declaring package as well (probed: `our sub if() {42} my $z =
  # main::if` is 42 in perl and in PCL).
  return $decl_pkg . '::' . $d->{new} if $d->{our};
  return $d->{new} if $decl_pkg eq _pkg_in_effect_at($t);
  return $decl_pkg . '::' . $d->{new};
}

# The lexical scope a declaration lives in: the nearest enclosing block, or
# the document for a file-level one.
sub _lexsub_scope {
  my ($st) = @_;
  for (my $p = $st->parent; $p; $p = $p->parent) {
    return $p if $p->isa('PPI::Document') || $p->isa('PPI::Structure::Block');
  }
  return undef;
}

sub _has_ancestor {
  my ($t, $node) = @_;
  for (my $p = $t; $p; $p = $p->parent) {
    return 1 if refaddr($p) == refaddr($node);
  }
  return 0;
}

# The sub name a token could be naming, and the sigil to put back: a bare Word
# (`f()`, `\&{…}`-free call, `sort f @l`, the declaration's own name) or an
# unqualified `&f` Symbol (`\&f`, `&f()`, `defined &f`, `goto &f`).
sub _lexsub_use_name {
  my ($t) = @_;
  return ($t->content, '')
    if $t->isa('PPI::Token::Word') && $t->content =~ /^\w+\z/;
  return ($1, '&')
    if $t->isa('PPI::Token::Symbol') && $t->content =~ /^&(\w+)\z/;
  return ();
}

# Is this token in the region really a USE of the lexical sub?  A `&NAME`
# Symbol always is.  A Word is not when it is a method name, a fat-comma or
# bare-subscript hash key, a module name in a `use`/`require`, or the name of
# some OTHER sub declaration — a package `sub f {…}` written inside the
# region still defines the package sub, and a nested `my sub f` is renamed by
# its own declaration, never by this one.
sub _lexsub_renamable {
  my ($t, $decl) = @_;
  return 1 if $t->isa('PPI::Token::Symbol');
  return 0 if _is_method_name_word($t);
  my $stmt = $t->statement;
  return 0 if $stmt && $stmt->isa('PPI::Statement::Include');
  my $nx = _next_sig_token($t);
  return 0 if $nx && $nx->isa('PPI::Token::Operator') && $nx->content eq '=>';
  my $par = $t->parent;
  # `$h{f}` — the Word is the sole content of a subscript's Expression.
  return 0 if $par && $par->isa('PPI::Statement') && $par->parent
           && $par->parent->isa('PPI::Structure::Subscript')
           && !grep { refaddr($_) != refaddr($t) } $par->schildren;
  my $pv = _prev_sig_token($t);
  if ($pv && $pv->isa('PPI::Token::Word')
      && $pv->content =~ /^(?:sub|package|require)\z/) {
    # A keyword-named `our sub if` declaration — this one or a later `sub if`
    # in its region — stays as written: it IS the package sub the uses are
    # spelled to reach (the only `our` declaration this pass collects).
    return 0 if $decl && ($decl->type // '') eq 'our';
    return 1 if $decl && $par && refaddr($par) == refaddr($decl);
    return 0 if $pv->content ne 'sub';      # `package NAME` / `require NAME`
    # A plain `sub NAME …` written INSIDE the region DEFINES THE LEXICAL in
    # perl — that is exactly what makes the forward-declaration idiom work —
    # and no package sub of that name comes into existence.  Probed vs perl
    # 5.40.3: `my sub f {"L"} { package O; sub f {"M"} } print f()` prints M,
    # and `O->can("f")` is false; the same in one package prints M with no
    # main::g.  Task #376(b).  A `my`/`state sub` statement is not this
    # declaration's to rename — its own declaration covers it (the covering
    # rule picks the innermost), and _rename_lexical_subs never reaches here
    # for one, since that token IS its decl.
    return $par && $par->isa('PPI::Statement::Sub')
        && !$par->isa('PPI::Statement::Scheduled')
        && (($par->type // '') eq '') ? 1 : 0;
  }
  return 1;
}

# THE RENAME OF ONE BINDING (1c port 4, s539b; docs/binder-dual-run-s525.md
# §6 item 4): the declarator $sym takes the name $new, and so does EXACTLY
# every use the binder records for its binding (Pl::Binder::uses_of) -- the
# state cells, the exception partition, the re-read and the seam shadows all
# rename through here.  perl's pad, positional: the declaring statement reads
# the OUTER variable (`my $x = $x + 1`, `my ($p, $q) = ($q, $p)`, #2631), a
# nested or a LATER same-name declaration is another binding (#254 B-ii,
# #296-B2), a compound head's `my` covers its whole compound and a foreach
# list runs outside it (#296, #297).  (It replaced _rename_decl_within, a
# forward walk over a ROOT region with a skip region, a stop at the next
# same-scope declaration and a per-token shadow test -- the binder's answer
# had become every one of those.)  Each use is rewritten as it is spelled: a
# Symbol keeps its access sigil (`$x[0]`/`$x{k}`/`@x{...}` of a container, a
# cast's `$$x[0]` of the scalar), `$#x`, the name inside a `${x}` brace,
# interpolated text through _interp_fixer (M-A), a one-token signature's
# default (#4545).  A literal text a string eval may compile is no use the
# rename can reach: the callers' string-eval blockers decide those.
# RULE 12: no binding for $sym, a scope the table does not hold whole (a
# token inserted since the build could spell a use), or a use the rewrite
# cannot reach DIES naming it -- a use left on the old name reads another
# variable, silently.  Returns $new.
sub _rename_binding {
  my ($self, $sym, $new) = @_;
  my $bd = Pl::Binder::for_span($self, $sym);
  my $b  = $bd ? $bd->decl_binding($sym) : undef;
  die sprintf("PCL internal: the binder holds no declaration for `%s` at line %s (renaming it %s)\n",
    $sym->content, $sym->line_number // '?', $new) unless $b;
  my ($r, $toks) = $self->_binding_uses_plan($bd, $b, $sym->content, $new, $sym);
  $sym->set_content($new);
  $self->_rename_binding_use($_, $r, 0) for @$toks;
  return $new;
}

# The rewrite plan for EXACTLY the uses of binding $b ($old -> $new), every use
# first proven reachable (so a die leaves the document as it was): (\%r, \@toks)
# for _rename_binding_use.  $at = a token for the messages.  Shared by the
# declaration rename above and the eval capture rename (#4796), whose binding
# -- the caller's lexical -- has no declarator in the text.
sub _binding_uses_plan {
  my ($self, $bd, $b, $old, $new, $at) = @_;
  die sprintf("PCL internal: the binder does not hold every token of the scope of `%s` (line %s), so a use of it could go unrenamed\n",
    $old, $at->line_number // '?') unless $bd->holds($b->{scope_node});
  my %r = (old => $old, new => $new, fix => _interp_fixer($old, substr($new, 1)));
  ($r{bare} = $old) =~ s/^[\$\@\%]//;
  ($r{newbare} = $new) =~ s/^[\$\@\%]//;
  my (@toks, %seen);
  for my $u ($bd->uses_of($b)) {
    push @toks, $u->{tok} unless $seen{ refaddr $u->{tok} }++;
  }
  for my $t (@toks) {
    my ($kind, $ok) = $self->_rename_binding_use($t, \%r, 1);
    next if $ok;
    die sprintf("PCL internal: the rename of `%s` to %s cannot reach its use at line %s (%s): %s\n",
      $old, $new, $t->line_number // '?', $kind, substr($t->content, 0, 60));
  }
  return (\%r, \@toks);
}

# One use's rewrite: (KIND, OK) -- OK = the token spells the old name where
# the rewrite reaches it ($dry: report only).
sub _rename_binding_use {
  my ($self, $t, $r, $dry) = @_;
  my ($bare, $newbare) = @$r{qw(bare newbare)};
  if ($t->isa('PPI::Token::Symbol')) {
    (my $c = $t->content) =~ s/^([\$\@\%])\Q$bare\E\b/$1$newbare/ or return ('symbol', 0);
    $t->set_content($c) if !$dry;
    return ('symbol', 1);
  }
  if ($t->isa('PPI::Token::ArrayIndex')) {
    return ('arylen', 0) unless $t->content eq "\$#$bare";
    $t->set_content("\$#$newbare") if !$dry;
    return ('arylen', 1);
  }
  if ($t->isa('PPI::Token::Word')) {                            # `${x}`
    return ('brace', 0) unless $t->content eq $bare;
    $t->set_content($newbare) if !$dry;
    return ('brace', 1);
  }
  if ($t->isa('PPI::Token::Prototype')) {                       # #4545
    return ('proto', index($t->content, $bare) >= 0 ? 1 : 0) if $dry;
    return ('proto', $self->_rename_in_proto_defaults($t, @$r{qw(old new)}) ? 1 : 0);
  }
  return (ref($t), 0) unless _interp_token_candidate($t);
  my @text = $t->isa('PPI::Token::HereDoc') ? $t->heredoc : ($t->content);
  my $was = join '', @text;
  my $n = 0;
  $n += ($r->{fix}->($_, $t) || 0) for @text;               # (rewrites the copies)
  return ('interp', $n ? 1 : 0) if $dry || !$n;
  _fix_interp_token($t, $r->{fix});
  my $now = join '', ($t->isa('PPI::Token::HereDoc') ? $t->heredoc : ($t->content));
  die "PCL internal: the interpolation rewrite left " . ref($t) . " unchanged: $was\n" if $now eq $was;
  return ('interp', 1);
}

# The SCOPE of the declarator token $sym: the Block, the Document or the
# Compound (a loop or condition head's `my`, #297) whose end closes its
# binding -- the binder's scope_node (pad_leavemy, pad.c:1503).  undef when
# the binder says $sym declares nothing (`$o->my($x)`); a token the binder
# holds no record of DIES (rule 12).  1c port 4: it replaced
# _lexical_decl_scope, a second reading of the same perly.y rules.
sub _decl_scope {
  my ($self, $sym) = @_;
  my $bd = Pl::Binder::for_span($self, $sym);
  die sprintf("PCL internal: the binder holds no record of `%s` at line %s\n",
    $sym->content, $sym->line_number // '?') unless $bd && defined $bd->{ord}{ refaddr $sym };
  my $b = $bd->decl_binding($sym) or return undef;
  return $b->{scope_node};
}

sub _last_token {
  my ($node) = @_;
  return $node unless $node->isa('PPI::Node');
  return ($node->tokens)[-1];
}

# Rewrite ONE token that USES the variable $old (code symbol, `$#x` array
# index, or interpolating text mentioning it) to $new — the shared body of
# every use-rewrite in the file.  $shadowed answers "does this token belong to
# a different variable of the same name" for its caller's scope model; the
# positional/scope logic stays there, this is only the rewrite.
# (Shared by the free-capture rename -- _rename_free_eval_captures, #296-B1
# -- and the one-token signature default rewrite, #4545.)
sub _rename_use_token {
  my ($t, $old, $new, $interp_fix, $shadowed) = @_;
  my $sigil = substr($old, 0, 1);
  (my $bare    = $old) =~ s/^[\$\@\%]//;
  (my $newbare = $new) =~ s/^[\$\@\%]//;
  _fix_interp_token($t, $interp_fix, $shadowed);
  # `$#x` last-index of a renamed @x (container decls: state @x family)
  if ($sigil eq '@' && $t->isa('PPI::Token::ArrayIndex')
      && $t->content eq "\$#$bare") {
    $t->set_content("\$#$newbare") unless $shadowed->($t);
    return;
  }
  return unless $t->isa('PPI::Token::Symbol') && $t->symbol eq $old;
  return if $shadowed->($t);
  # Sigil-preserving rewrite: a container's element/slice uses keep their
  # access sigil (`$x[0]`/`$x{k}`/`@x{…}` for @x/%x) — only the NAME part
  # changes.  For scalars this is the identity replacement (element tokens
  # of a same-bare container resolve their ->symbol to @x/%x and never
  # match a scalar $old).
  (my $c = $t->content) =~ s/^([\$\@\%])\Q$bare\E\b/$1$newbare/ or return;
  $t->set_content($c);
  return;
}

# ---- state source rewrite (E1-e, s296) -------------------------------------
# Perl `state` outside the classic subset (a scalar/container statement-decl
# at block level in a named sub — _rename_state_vars' territory) is rewritten
# AT SOURCE LEVEL into plain Perl the existing machinery already lowers
# correctly, and the document is reparsed.  Decl sites become guarded-init
# do-blocks over fresh cells:
#     state $s = EXPR   →  do { unless ($FLAG) { $CELL = EXPR; $FLAG = 1 } $CELL }
#     state $s          →  $CELL          (bare cell — undef box, ref-stable)
#     state @a = LIST   →  do { unless ($FLAG) { @CELL = LIST; $FLAG = 1 } @CELL }
#     state ($x, @y)    →  ($CELL1, @CELL2)        (one cell per name)
#     \state @a = REF   →  do { unless ($FLAG) { \@CELL = REF; $FLAG = 1 } \@CELL }
# with every post-decl use of $s in its scope renamed to $CELL; the flag is a
# SCALAR named after the first cell (#314 F-F containers and lists, #1579 the
# refaliasing `\`, moved inside the guard -- it stored the reference before).
# Cell OWNERSHIP decides where the cells live:
#   - nearest enclosing CV is an ANON SUB → the `sub {…}` is wrapped
#     `do { my $CELL; my $FLAG; sub {…} }`.  The do runs per sub{} EVALUATION,
#     so each closure instance gets fresh cells (perl's per-instance state
#     semantics: `push @f, sub { state $x } for 1..2` yields independent
#     cells) — riding entirely on the proven anon-sub-closes-over-block-my
#     seam mechanism.  Containers the same way (`my @CELL;`).
#   - named sub / file CV (including map/grep/sort blocks, which are NOT CVs)
#     → no wrap: the fresh unique names are left undeclared and become
#     defvar'd package globals via _forward_global_decls (boxed cell, raw-nil
#     flag is a boxed global too — the source-level `unless ($FLAG)` unboxes).
#     One shared cell = per-CV semantics for single-instance CVs.  This also
#     covers expression-position decls (`++state $y`, `\state $x`,
#     `my $x = state $y = 42`, `goto state $l = $f`) and decls inside
#     Given/When conditions.
# Not touched here (left for the classic pass or the seam):
#   - the classic named-sub statement subset (see _rename_state_vars);
#   - decls inside a SIGNATURED named sub that _normalize_signature_subs will
#     not rewrite (_sig_classic_plan; a default, a placeholder, a body that
#     observes @_ ...), or inside a signature default: v1 owns the whole
#     definition (_fallback_stmt), and its own state machinery handles them
#     (signatures.t t126/t127);
#   - `state sub NAME` lexical subs (snext is not a Symbol).
# String eval: a renamed cell IS reachable by its original name from eval'd
# code (#4821, s543h): every eval word that sees the declaration carries the
# pair (_state_eval_visibility / _state_eval_publish), scalar or container.
sub _rewrite_state_prepass {
  my ($self, $doc) = @_;
  my $has = $doc->find(sub {
    $_[1]->isa('PPI::Token::Word') && $_[1]->content eq 'state' }) || [];
  return $doc unless ref $has && @$has;
  $doc = $self->_reparse_doc($doc) if $self->_state_normalize_decls($doc);
  $doc = $self->_reparse_doc($doc) if $self->_state_rewrite_routes($doc);
  $self->_state_eval_publish($doc);
  return $doc;
}

# #4821 (s543h): the name a string eval sees for a source-rewritten `state`
# variable is its SOURCE name, mapped to its CELL -- for exactly the eval
# words whose pad sees the declaration (the binder of the document as
# written, before the rewrite: not before the declaring statement ends, not
# outside its block, not under a shadowing `my`).  A PACKAGE cell (file level,
# a loop or bare block, a map block, expression position) is published per
# word like a promoted file cell (_publish_eval_cell, #2630) and spelled
# qualified from another package; an ANON sub's cells are `my`s of its
# wrapper and reach the alist by the let-bound route (the key strips
# __state__N).  Recorded by string-eval word INDEX: the document is re-parsed
# after the rewrite, which neither adds nor removes an eval word.
sub _state_eval_visibility {
  my ($self, $doc, $sites, $cells) = @_;
  my $bd = $self->{_binder} or return;
  my @words = grep { _is_string_eval_word($_) } @{ $doc->find(sub {
                Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] };
  return unless @words;
  my %at;
  for my $i (0 .. $#$sites) {
    my ($w, $syms, $route) = @{ $sites->[$i] };
    next if $route->{route} eq 'anon';
    for my $j (0 .. $#$syms) {
      my $sym  = $syms->[$j];
      my $b    = $bd->decl_binding($sym)
        or die "PCL internal: the binder holds no declaration for state `"
             . $cells->[$i][$j] . "` at line " . ($sym->line_number // '?') . "\n";
      my $home = $b->{perl_package} // 'main';
      my $cell = $cells->[$i][$j];
      for my $k (0 .. $#words) {
        my $r = $bd->resolve($words[$k], $b->{canon});
        next unless $r && refaddr($r) == refaddr($b);
        $at{$k}{ $b->{canon} } //= $bd->pkg_at($words[$k]) eq $home ? cl_sym($cell)
                                   : cl_pkg($home) . '::' . cl_sym($cell);
      }
    }
  }
  $self->{_state_eval_vis} = { n => scalar(@words), at => \%at } if %at;
  return;
}

# ... and onto the re-parsed document's words (rule 12: the same count).
sub _state_eval_publish {
  my ($self, $doc) = @_;
  my $vis = delete $self->{_state_eval_vis} or return;
  my @words = grep { _is_string_eval_word($_) } @{ $doc->find(sub {
                Pl::PExpr::TokenUtils::eval_word($_[1]) }) || [] };
  die "PCL internal: the state rewrite changed the string-eval words ($vis->{n} -> "
    . scalar(@words) . ")\n" if @words != $vis->{n};
  for my $k (sort { $a <=> $b } keys %{ $vis->{at} }) {
    my $m = $vis->{at}{$k};
    $self->{_eval_word_caps}{ refaddr $words[$k] }{$_} //= $m->{$_} for sort keys %$m;
  }
  return;
}

# An `eval` WORD that is a string eval -- not `eval { BLOCK }` (the scan and
# the state rewrite's word list read the same answer).
sub _is_string_eval_word {
  my ($w) = @_;
  my $nx = $w->snext_sibling;
  return !($nx && $nx->isa('PPI::Structure::Block'));
}

# Reparse the document from its own (source-level rewritten) text.  Shared by
# the state prepass and the #270 prototype repair.
sub _reparse_doc {
  my ($self, $doc) = @_;
  # The trailing-tail trim for PPI's global-state bug lives in _ppi_parse (the
  # ONE place either pipeline turns source into a document), so a reparse here
  # inherits it — see the note there and docs/ppi-upstream-bugs.md §13.
  my $new = $self->fallback_parser->_ppi_parse($doc->serialize)
    or die "Parser2: PPI reparse after source-level rewrite failed\n";
  return $new;
}

# `${;EXPR}` — perl's own way to say "this brace is a BLOCK, not a hash
# subscript" (perlref: "you can always use a `;` to force the block reading").
# The leading `;` is an empty statement and carries no value, but PPI keeps it
# as a PPI::Statement::Null child and the expression walker had no case for a
# two-child deref block, so `*{;undef} = 3`, `${;"a"}` and `@{;"z"}` were all
# DROPPED — one message, three sigils (task #463 item 5).
#
# Deleting the Null is most of the fix, and it is safe by PPI's own
# classification: a Null statement is INSIGNIFICANT (`significant` is false,
# which is exactly why `schildren` cannot see it — a first version guarded on
# `schildren > 1` and changed nothing) and it carries no value.
#
# BUT THE `;` MEANS MORE THAN "THIS IS A BLOCK", and deleting it alone was a
# SILENT WRONG.  Inside a forced block a lone bareword is an EXPRESSION, where
# in a plain deref it is the NAME — probed, perl 5.40.3, `sub foo { "bar" }
# our $bar = 5; our $foo = 9`:
#
#     ${foo}   -> 9      the variable $foo          (a NAME)
#     ${;foo}  -> 5      == ${ foo() } == $bar      (a CALL)
#     *{foo}   -> *main::foo        *{;foo} -> *main::bar
#
# so `*{;undef} = 3` (t/op/gv.t:1020, which asserts the DIE) had been emitting
# `(p-glob-assign-dynamic "undef" 3)` — the glob literally named "undef".  The
# bareword is therefore made an explicit call before the `;` goes, and the
# document is reparsed so every consumer sees the call.
sub _normalize_null_statements {
  my ($self, $doc) = @_;
  my $rewrote = 0;
  for my $null (@{ $doc->find('PPI::Statement::Null') || [] }) {
    my $p = $null->parent or next;
    next unless $p->isa('PPI::Structure::Block');
    # `{;}` -- the Null is the ONLY content: deleting it would leave `{}`,
    # which every term-position classifier reads as an EMPTY ANON HASH,
    # while perl reads `{;` as a BLOCK always (#2701).  The block's value
    # is the empty list, so it becomes `{ (); }` (a block by the same
    # classifiers, s507b's `{ (); }` shape) and the document is reparsed.
    if (!$p->schildren) {
      my ($semi) = grep { $_->isa('PPI::Token::Structure') } $null->children;
      if ($semi && !grep { $_ != $null && $_->isa('PPI::Statement::Null') }
                          $p->children) {
        $semi->set_content('();');
        $rewrote = 1;
        next;
      }
    }
    # `{; a => 1 }` STARTING a statement -- the same `;` with content after
    # it: deleting it leaves `{ a => 1 }`, which the statement-start
    # classifier reads as an anon hash, where perl's `{;` is a BLOCK (Fable
    # review F2 on #2701).  The `;` becomes `();` (a statement with no
    # value), so the brace stays a block.  Only a brace that begins its
    # statement: after `do` / a cast the brace is a block anyway, and a
    # deref block (`${; ...}`) keeps the deletion below.  The brace of a map
    # or a grep keeps its `;` untouched: PCL's PPI applies perl's look-ahead
    # there (§50: `map { "$_" => 1 }` is an anon hash), so deleting the `;`
    # of `map {; "$_" => 1 }` would turn the block into a hash on the
    # reparse; its lowering skips the Null statement.  The statement the
    # brace begins is a plain one or (PCL's PPI since s543d, §70: the bare
    # block `{;` ends its statement) a Compound -- the same bare block, the
    # same hazard on a reparse; a compound's keyword block has a sibling
    # before it and is not this shape.
    next if !$null->sprevious_sibling && $p->schildren
         && _brace_of_map_or_grep($p);
    if (!$null->sprevious_sibling && $p->schildren
        && !$p->sprevious_sibling && $p->parent
        && $p->parent->isa('PPI::Statement')) {
      my ($semi) = grep { $_->isa('PPI::Token::Structure') } $null->children;
      if ($semi) {
        $semi->set_content('();');
        $rewrote = 1;
        next;
      }
    }
    $null->delete;
    my @kids = $p->schildren;
    next unless @kids == 1 && $kids[0]->isa('PPI::Statement');
    my @t = $kids[0]->schildren;
    next unless @t == 1 && $t[0]->isa('PPI::Token::Word')
             && $t[0]->content =~ /\A[^\W\d]\w*\z/;
    $t[0]->set_content($t[0]->content . '()');
    $rewrote = 1;
  }
  return $rewrote ? $self->_reparse_doc($doc) : $doc;
}

# Is this brace the block of a map or a grep -- `map { ... } LIST`, or the
# first thing in `map({ ... } LIST)`?
sub _brace_of_map_or_grep {
  my $brace = shift;
  my $prev = $brace->sprevious_sibling;
  if (!$prev) {
    my $stmt = $brace->parent;
    return 0 unless $stmt && $stmt->isa('PPI::Statement');
    my $list = $stmt->parent;
    return 0 unless $list && $list->isa('PPI::Structure::List');
    $prev = $list->sprevious_sibling;
  }
  return $prev && $prev->isa('PPI::Token::Word')
      && $prev->content =~ /\A(?:CORE::)?(?:map|grep)\z/ ? 1 : 0;
}

# `tie my $y, ARGS;` → `my $y; tie $y, ARGS;` (see the parse() comment).
# ── A PLAIN SIGNATURE IS THE CLASSIC SPELLING PLUS AN ARITY CHECK (task #2514) ──
# perlsub: a signature's parameters are COPIES of the arguments, bound in
# order, the slurpy one taking the rest — which is exactly
# `my ($x, $y, @rest) = @_;`, with one addition: the arity check (too few /
# too many / odd name-value count), which perl makes before binding.  v1 owns
# every signature sub (_fallback_stmt), and its binding is all-BOXED — so a
# signature sub got none of the raw verdicts (p-raw-params, raw p-let slots)
# the classic spelling of the SAME sub gets: 0041-Air-mass, every sub a
# signature, ran 1.50 s where the `my (...) = @_` spelling ran 1.08 s.
#
# So the definition is rewritten, IN THE TREE, into the classic spelling — the
# signature node removed and `my (PARAMS) = @_;` made the block's first
# statement — and the arity is recorded against the sub for _lower_sub_inner,
# which adds the check (%_sig_arity).  Every later pass (rename, capture,
# VarAnnotator, sub_info) then sees one shape.  The call-site prototype
# record the signature produced is kept (_sig_normalized), so no CALL parses
# differently.
#
# ONLY the shapes whose meaning IS that rewrite; anything else keeps v1's
# lowering (today's path):
#   - `sub NAME SIGNATURE BLOCK` exactly: no attribute, no `my`/`state` sub, a
#     PPI::Structure::Signature (the #455 same-line Token::Prototype keeps v1);
#   - every part a plain named parameter, distinct, at most one slurpy and
#     only last; the empty `()` keeps v1 (its prototype record makes a call a
#     zero-argument TERM, and `my () = @_` is not a spelling);
#   - no DEFAULT, no placeholder (`$`, `$=`, `@`) — their binding is v1's;
#   - one line (removing a multi-line signature would move every body line);
#   - a body that never observes @_ (@_, $_[, shift, pop, goto, `&name;`, a
#     string eval): inside a signature sub @_ still ALIASES the caller in perl
#     where the classic spelling's @_ does too, and PCL's answer there stays
#     v1's (review probe r501q-sig row 14).
# A body with `state` is one of the shapes since #5507 (s543ab) -- and then the
# rewrite is not an optimisation (_sig_classic_plan).
sub _normalize_signature_subs {
  my ($self, $doc) = @_;
  # Every plan is made before any tree is changed: the capture plan asks a
  # binder of the document as written.
  my @plans = map { my $plan = $self->_sig_classic_plan($_); $plan ? [$_, $plan] : () }
              @{ $doc->find('PPI::Statement::Sub') || [] };
  delete $self->{_sig_plan_binder};
  for my $p (@plans) {
    my ($sub, $plan) = @$p;
    my ($sig, $block, $binding, $arity) = @$plan;
    my $frag = Pl::Parser::fragment_doc($binding) or next;
    my $decl = $frag->schild(0);
    next unless $decl && $decl->isa('PPI::Statement::Variable');
    my @new = $frag->children;
    $_->remove for @new;
    my $first = $block->schild(0);
    my $bad = grep { !($first ? $first->insert_before($_) : $block->add_element($_)) } @new;
    die "PCL internal: cannot place the binding of the signature of " . $sub->name . "\n" if $bad;
    $self->{_sig_normalized}{ refaddr $sub } = $sig->content;
    # The lines a longer signature spanned are in the binding now: the tokens
    # after it are counted from the text, not from a number they already had.
    my $after = $binding =~ /\n/ ? $sig->last_token->next_token : undef;
    $sig->delete;
    $after->_flush_locations if $after;
    $self->{_sig_arity}{ refaddr $sub } = $arity;
  }
  return;
}

# THE normaliser's decision for one sub -- its plan when _normalize_signature_subs
# rewrites it, else undef; ONE answer for the normaliser and the state
# prepass's router (_state_route), which runs first and must leave exactly the
# subs v1 will own.  The rewrite is the `sig-classic` OPTIMISATION for an
# ordinary signature sub, but a body with a `state` declaration is rewritten
# under every PCL_OPT (#5507, s543ab): v1's signature path names the state
# cell for the sub's own statements only, so a named sub nested in it read the
# PACKAGE variable -- the classic spelling's state rename (_rename_state_vars /
# the prepass, through the binder) is the one resolver both see.
#
# A sub with a parameter that a NAMED sub of its body reads (`my sub`, `state
# sub`, `sub`) is rewritten under every PCL_OPT too, for the same reason, and
# with its DEFAULTS and placeholders (_signature_capture_plan, #7403).
sub _sig_classic_plan {
  my ($self, $sub) = @_;
  my $plan = $self->_signature_normal_plan($sub);
  return $plan if $plan && (Pl::Passes::enabled('sig-classic')
                            || $plan->[1]->content =~ /\bstate\b/);
  return $self->_signature_capture_plan($sub);
}

# The plan for a signature sub with a parameter that a nested NAMED sub reads
# (#7403).  A nested named sub is compiled outside the body, so the parameter
# must be a promoted cell, and the promoter -- like every scope pass --
# resolves DECLARATIONS: v1's signature lowering has none, so the nested sub
# read the package variable (`sub f($s, $d=3) { my sub t { "$s$d" } t() }` gave
# "").  The whole signature is written out as perl statements, by the generator
# the anonymous subs use: `my ($s, $d) = @_; $d = (3) if @_ <= 1;`.  undef where
# that is not the signature's meaning: a default that declares or localizes a
# variable (v1 peels those), or one that observes @_ (`shift`) with a default
# after it, whose count test would see the change.
sub _signature_capture_plan {
  my ($self, $sub) = @_;
  return undef if $sub->isa('PPI::Statement::Scheduled') || !$sub->name;
  my ($sig)   = grep { _is_signature_node($_) } $sub->schildren;
  my ($block) = grep { $_->isa('PPI::Structure::Block') } $sub->schildren;
  return undef if !$sig || !$block;
  my $nested = $block->find(sub {
    $_[1]->isa('PPI::Statement::Sub') && !$_[1]->isa('PPI::Statement::Scheduled')
      && defined $_[1]->name && length $_[1]->name && $_[1]->block }) or return undef;
  my $fp   = $self->fallback_parser;
  my $text = $sig->content;
  return undef if $sig->isa('PPI::Token::Prototype')
    && !$fp->head_is_signature($text, $sub);
  return undef if !$self->_nested_subs_read_params($sub, $nested);
  my $bare = $sig->isa('PPI::Node')
    ? join '', map { $_->content } grep { !$_->isa('PPI::Token::Comment') } $sig->tokens
    : $text;
  (my $inner = $bare) =~ s/\A\s*\(\s*|\s*\)\s*\z//g;
  my $specs = $fp->_signature_param_specs($inner);
  return undef if !@$specs || @$specs < grep { /\S/ } _signature_parts($bare);
  my @defaults = grep { defined } map { $_->{default_expr} } @$specs;
  for my $i (0 .. $#defaults) {
    my $frag = Pl::Parser::fragment_doc($defaults[$i]) or return undef;
    # An anonymous sub's body has its own @_, any block its own variables.
    my $drop_blocks = sub {
      my ($which) = @_;
      while (my $b = $frag->find_first(sub { $_[1]->isa('PPI::Structure::Block') && $which->($_[1]) })) {
        $b->delete;
      }
    };
    $drop_blocks->(sub { my $w = $_[0]->sprevious_sibling; $w && $w->content eq 'sub' });
    return undef if $i < $#defaults && _body_observes_args([$frag]);
    $drop_blocks->(sub { 1 });
    return undef if $frag->content =~ /\b(?:my|our|local|state)\b/;
  }
  my $slurpy = $specs->[-1]{name} =~ /\A([\@\%])/ ? $1 : '';
  my $n      = $slurpy ? @$specs - 1 : scalar @$specs;     # the scalar slots
  my $min    = grep { $_->{name} =~ /\A\$/ && !defined $_->{default_expr} } @$specs;
  my @stmts  = Pl::Parser::_signature_binding_stmts($specs);
  # A body of sub definitions alone has no value: the binding is not it.
  push @stmts, '();'
    if !grep { !$_->isa('PPI::Statement::Null') && !$_->isa('PPI::Statement::Sub') }
             $block->schildren;
  # The lines the signature spanned stay in front of the body's.
  my $binding = join ' ', @stmts;
  my $lines   = ($text =~ tr/\n//) - ($binding =~ tr/\n//);
  return [$sig, $block, $binding . ($lines > 0 ? "\n" x $lines : ''),
          [$min, ($slurpy ? 'nil' : $n), ($slurpy || $min < $n ? 't' : 'nil'),
           ($slurpy eq '%' ? $n : 'nil')]];
}

# Does a sub of $nested read a parameter of $sub -- and none of them a variable
# declared in the HEAD of a compound statement (`for my $i`, `while (my $l =
# ...)`)?  The promoter has no cell for the latter (the file is refused,
# "possibly captured by nested sub"), where v1 emits that nested sub in place,
# a closure: such a sub stays v1's.
sub _nested_subs_read_params {
  my ($self, $sub, $nested) = @_;
  my $doc  = $sub->top;
  my $memo = $self->{_sig_plan_binder};
  if (!$memo || refaddr($memo->{doc}) != refaddr($doc)) {
    require Pl::Binder;
    $memo = $self->{_sig_plan_binder}
          = { doc => $doc, binder => Pl::Binder::build_for($self, $doc) };
  }
  my $bd = $memo->{binder} or return 0;
  my %param;
  for my $b (map { $_->{binding} } map { $bd->captures($_) } @$nested) {
    my $scope = $b->{scope_node} or next;
    return 0 if $scope->isa('PPI::Statement::Compound') && _has_ancestor($scope, $sub);
    $param{ $b->{canon} } = 1 if $b->{kind} eq 'param' && refaddr($scope) == refaddr($sub);
  }
  return %param ? 1 : 0;
}

# The rewrite plan for one Statement::Sub: [SIGNATURE, BLOCK, BINDING text,
# [MIN MAX FLEX HASH-START]] (the p-check-arity arguments v1 computes), or
# undef when the sub is not one of _normalize_signature_subs' shapes.
sub _signature_normal_plan {
  my ($self, $sub) = @_;
  return undef if $sub->isa('PPI::Statement::Scheduled') || !$sub->name;
  my @k = $sub->schildren;
  return undef unless @k == 4
    && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'sub'
    && $k[1]->isa('PPI::Token::Word')
    && _is_signature_node($k[2])
    && $k[3]->isa('PPI::Structure::Block');
  my ($sig, $block) = @k[2, 3];
  # An EMPTY body keeps v1: perl's empty signature sub returns nothing
  # (() in list, undef in scalar context), while the classic spelling's
  # inserted `my (PARAMS) = @_;` would become its value (perl-tests
  # signatures.t t116/t117: `scalar(t116(333))` is undef, not 1).
  return undef
    unless grep { !$_->isa('PPI::Statement::Null') } $block->schildren;
  my $text = $sig->content;
  # PPI's Token::Prototype spelling is a SIGNATURE only under v1's own rule
  # (Pl::Parser::_sub_head, #455): named parameters and an enabling pragma
  # at or before the statement — otherwise it is an old-style prototype.
  return undef if $sig->isa('PPI::Token::Prototype')
    && !$self->fallback_parser->head_is_signature($text, $sub);
  return undef if $text =~ /\n/;
  my @parts = _signature_parts($text);
  my (@params, %dup, $slurpy);
  for my $i (0 .. $#parts) {
    return undef unless $parts[$i] =~ /^\s*([\$\@\%])(\w+)\s*$/;
    my ($sigil, $name) = ($1, $2);
    return undef if $dup{"$sigil$name"}++ || $slurpy;
    $slurpy = $sigil if $sigil ne '$';
    push @params, "$sigil$name";
  }
  return undef unless @params;
  return undef if _body_observes_args([$block->schildren]);
  my $min = $slurpy ? @params - 1 : scalar @params;
  return [$sig, $block, 'my (' . join(', ', @params) . ') = @_;',
          [$min, ($slurpy ? 'nil' : $min), ($slurpy ? 't' : 'nil'),
           (($slurpy // '') eq '%' ? $min : 'nil')]];
}

# ── A LITERAL LIST DECLARATION IS ITS DECLARATIONS WRITTEN APART (task #2114) ──
# `my ($s, $i) = ("", 0);` declares and initialises exactly what
# `my $s = ""; my $i = 0;` does — when the right side is all LITERALS.  But
# the list form is lowered through the list-assignment box machinery (D11),
# which cannot store into a raw slot, so VarAnnotator boxes every name in it
# (reason `write-list`) and the str-buffer licence never applies: the shapes
# row `while ($i++ < N) { $s .= "ab" }` is QUADRATIC after the list spelling
# (200k appends: 29 s) and linear after the split one (0.03 s).
#
# The literal restriction is what makes the rewrite exact: with any other
# element the split would let a later element see an EARLIER new variable
# (`my ($a, $b) = (1, $a)` reads the OUTER $a — perl evaluates the whole
# right side first).  Only the statement shape whose value nobody reads:
#   - a Statement::Variable that is exactly `my ( $A, $B … ) = ( L1, L2 … ) ;`
#     directly in a block or the file, and NOT its block's last statement (a
#     sub's or an eval's value would be the list assignment's);
#   - plain distinct scalars, the same count on both sides (no padding, no
#     dropped extras, no `undef` placeholder, no array or hash);
#   - every element a number, a non-interpolating string, or `undef`.
# COMPILE-TIME CONSTANT HANDLERS (#2874; ir-spec §5).  A `use MODULE` whose
# import calls `overload::constant KIND => \&NAME` (the module's import
# effects, Pl::Parser::module_import_effects) makes every numeric literal of
# that KIND inside the `use`'s lexical scope -- after the statement, within
# its enclosing node, until a `no MODULE` -- the call `NAME('TEXT')`: perl
# calls the handler with the literal's SOURCE text, and so does this, so a
# literal never passes through a double first.  KIND: `integer` (decimal
# digits), `float` (a point or an exponent), `binary` (0x / 0b / 0o / a
# leading-zero octal).  A literal inside `use`/`no`/`package`, or a version
# literal, is not a constant perl hands over.  Rewritten as TOKENS, so every
# later pass sees an ordinary call and no numeric fast path can claim it.
sub _apply_constant_handlers {
  my ($self, $doc) = @_;
  my $fp = $self->fallback_parser;
  my @sites;
  for my $st (@{ $doc->find('PPI::Statement::Include') || [] }) {
    my $type = $st->type // '';
    next if ($type ne 'use' && $type ne 'no')
         || !Pl::Parser::include_calls_import($st);
    my $m = $st->module // '';
    next if $m eq '' || $m =~ /\A(?:feature|experimental|lib|strict|warnings|utf8|v?\d)/;
    next if !$fp->_find_module_file($m);
    my $env = eval { $fp->_extract_module_prototypes($m) } or next;
    my $c = ($env->import_effects || {})->{constant};
    next if !$c || !%$c;
    push @sites, [ $st, $type eq 'use' ? $c : undef, $st->location ];
  }
  return if !@sites;
  for my $num (@{ $doc->find('PPI::Token::Number') || [] }) {
    next if $num->isa('PPI::Token::Number::Version');
    my $stmt = $num->statement;
    next if $stmt && ($stmt->isa('PPI::Statement::Include')
                      || $stmt->isa('PPI::Statement::Package'));
    my $handlers = _constant_handlers_at($num, \@sites) or next;
    my $text = $num->content;
    my $neg  = $text =~ s/\A-// ? '-' : '';
    my $kind = $num->isa('PPI::Token::Number::Hex')
            || $num->isa('PPI::Token::Number::Binary')
            || $num->isa('PPI::Token::Number::Octal') ? 'binary'
             : $num->isa('PPI::Token::Number::Float')
            || $num->isa('PPI::Token::Number::Exp')   ? 'float'
             : $text =~ /[.eE]/                         ? 'float'
             :                                            'integer';
    my $name = $handlers->{$kind} or next;
    my $frag = Pl::Parser::fragment_doc($neg ? "-($name('$text'))" : "$name('$text')")
      or die "PCL: constant handler call for '$text' did not parse\n";
    my ($fst) = $frag->schildren;
    my @els = $fst->children;
    $_->remove for @els;
    $num->insert_before($_) for @els;
    $num->delete;
  }
  return;
}

# The handlers in force at $tok: the LATEST `use`/`no` site before it whose
# enclosing node also encloses it (a `no` site = none).
sub _constant_handlers_at {
  my ($tok, $sites) = @_;
  my $loc = $tok->location or return undef;
  my ($best, $best_loc);
  for my $s (@$sites) {
    my ($st, $c, $sl) = @$s;
    next if $sl->[0] > $loc->[0] || ($sl->[0] == $loc->[0] && $sl->[1] >= $loc->[1]);
    my $scope = $st->parent or next;
    my $in = 0;
    for (my $p = $tok->parent; $p; $p = $p->parent) {
      if ($p == $scope) { $in = 1; last }
    }
    next if !$in;
    next if $best_loc && ($best_loc->[0] > $sl->[0]
                          || ($best_loc->[0] == $sl->[0] && $best_loc->[1] > $sl->[1]));
    ($best, $best_loc) = ($s, $sl);
  }
  return $best ? $best->[1] : undef;
}

# `my VAR, TAIL;` (a COMMA after the declarator's operand: `my $count, $sum,
# $sum2;`, `my @raw, @up;`, `my $x, my $y;`, `my ($p, $q), $z;`, the same with
# `state`) is perl's `(my VAR), TAIL` -- VAR is the only operand the
# declarator binds, the comma is the comma OPERATOR, and in void context the
# statement is exactly `my VAR; TAIL;` (the fresh VAR evaluates to nothing
# observable).  The `my-lead` lowering binds VAR in a `let` around the void
# tail, so no promotion offered it as a candidate, and a named sub capturing
# VAR refused the WHOLE FILE ("lexical 'count' possibly captured", #5505,
# Rosetta 0306) where `my VAR;` alone promotes; the list and `state`
# spellings refused as unsupported shapes.  So the shape is rewritten INTO the
# plain declaration, once, before the state prepass, the binder and every
# name pass (rule 11: one shape for the span pass, the capture promoter,
# VarAnnotator).  Not split: a statement in a value position (a sub's or a
# block's last statement: its value is the comma list -- and the LAST
# statement of a unit whose value is used, an eval text, a `do FILE`, a
# required file, _unit_value_stmt: there the trailing-declaration refusal
# stays, RULED s543ab), one with a statement
# modifier or a loose and/or/xor/not (they own the whole list), a non-comma
# tail (`my $a . $foo`: the operator applies to VAR), a heredoc in the tail, a
# tail that opens with `{` (a BLOCK at statement start).
sub _split_my_comma_tail {
  my ($self, $doc) = @_;
  my $uv = $self->_unit_value_stmt($doc);
  for my $s (@{ $doc->find('PPI::Statement::Variable') || [] }) {
    next unless $s->parent;
    next if _stmt_in_value_position($s, $uv);
    my ($pre, $mod) = _stmt_modifier_split($s);
    next if defined $mod;
    my ($kw, $var, $comma, @tail) = @$pre;
    next unless $kw && $kw->isa('PPI::Token::Word') && $kw->content =~ /^(?:my|state)$/
             && $var && ($var->isa('PPI::Structure::List')
                         || ($var->isa('PPI::Token::Symbol') && $var->content =~ /^[\$\@\%]\w+$/));
    next unless $comma && $comma->isa('PPI::Token::Operator')
             && $comma->content =~ /^(?:,|=>)$/ && @tail;
    next if grep { $_->isa('PPI::Token::Operator')
                   && $_->content =~ /^(?:and|or|xor|not)$/ } @tail;
    # a `{` would re-parse as a BLOCK at statement start
    next if $tail[0]->isa('PPI::Structure::Constructor') || $tail[0]->isa('PPI::Structure::Block');
    my $tt = _elements_text(@tail);
    next if !defined $tt;
    # A text that does not re-parse as the two statements keeps the `my-lead`
    # lowering (correct, and loud only where a named sub captures VAR).
    $self->_replace_statement_by($s, $kw->content . ' ' . $var->content . "; $tt;", 2);
  }
  return;
}

sub _split_literal_list_decls {
  my ($self, $doc) = @_;
  return unless Pl::Passes::enabled('list-decl-split');
  for my $stmt (@{ $doc->find('PPI::Statement::Variable') || [] }) {
    my $pairs = _literal_list_decl_pairs($stmt) or next;
    my $frag = Pl::Parser::fragment_doc(
      join(' ', map { "my $_->[0] = $_->[1];" } @$pairs)) or next;
    my @new = $frag->schildren;
    next unless @new == @$pairs
      && !grep { !$_->isa('PPI::Statement::Variable') } @new;
    $_->remove for @new;
    for my $n (@new) {
      $stmt->insert_before($n)
        or die "PCL: internal -- could not split the list declaration at line "
             . ($stmt->line_number // '?') . "\n";
    }
    $stmt->delete;
  }
  return;
}

# A `local` TERM that is not the first term of its statement (#3370, RULED
# s518; docs/ir-spec.md "local").  The local machinery (_lower_local, the
# structured `local` since s533c) only sees a statement that STARTS with `local`;
# a `local` anywhere else used to be stripped by the expression compiler as a
# plain read -- the localisation silently never happened.  This pass rewrites
# the two shapes whose meaning is a sequence of statements the machinery
# already lowers, BEFORE any other pass sees them:
#   (a) a VOID comma list with a `local` term --
#       `$l{o}++, local(*STDOUT), _open(...) if C;`  (Capture::Tiny 344)
#       becomes one statement per term, each guarded by the condition
#       evaluated ONCE into a temporary (the local itself may change it:
#       Capture::Tiny's is `tied *STDOUT`);
#   (b) a `local` that is the FIRST thing its statement evaluates (only an
#       assignment target, call heads or a method invocant precede it, and
#       its operand is not named before it) -- `is(local $h{k} = 19, ...)`,
#       `my $a = local $/ = 7;` -- becomes `local OPERAND;` before the
#       statement, which then runs without the word: observably the same.
# Every other `local` term is a missing case (RULED s519 #4, s520): one
# whose VALUE the statement consumes is a refusal at its statement (recorded
# here, emitted by _lower_block / _lower_stmt); one in a VOID position is
# effect-only -- it keeps the old read, never localized, and is ANNOUNCED
# (rule 12's s329 boundary; Pl::Parser::announce_unlocalized_local).
# Signature defaults are left alone (#3410).
sub _lower_local_terms {
  my ($self, $doc) = @_;
  # One rewrite per round, then the tree is searched again; a round that
  # rewrites nothing is the last, and only it records the misses (an earlier
  # round would announce the same term again).  Every rewrite leaves a LEADING
  # `local` (reached), so the rounds end; the cap is a guard that DIES (#3367,
  # rule 12) -- the old cap of 8 silently left the ninth term unlowered.
  my $cap = 100_000;
  for my $round (1 .. $cap) {
    my @miss;
    my $changed = 0;
    for my $l (@{ $doc->find(\&_is_local_term_word) || [] }) {
      next unless $l->parent;              # deleted by an earlier rewrite
      my $s = _real_statement_of($l) or next;
      next if _local_term_reached($l, $s);
      if ($self->_split_void_local_list($s) || $self->_hoist_local_term($l, $s)) {
        $changed = 1;
        last;                              # the tree moved: find again
      }
      push @miss, [$l, $s];
    }
    next if $changed;
    for my $m (@miss) {
      my ($l, $s) = @$m;
      # a `delete local` the hoist declines in a statement the local machinery
      # owns -- a valued `delete local ELEM;`, `my (…) = delete local …` (the
      # seam) -- keeps that lowering, as before (#5001); only where it IS the
      # statement's operand: one nested deeper (a ternary arm, `&&`) was a
      # silent plain delete on the seam and is refused like any other term
      next if _after_delete($l) && _delete_local_owned($l, $s);
      # a leading `local … = V or TAIL` the hoist declines keeps its own lowering
      next if $s->schild(0) == $l && _local_stmt_splits($l) eq 'tail';
      if (_local_value_consumed($l, $s)) {
        $self->{_local_term_refusal}{ refaddr $s } //=     # holds $s: no address reuse
          [$s, "local in this expression position is not supported (#3370)"];
      } else {
        $self->fallback_parser->announce_unlocalized_local($s, $l->line_number // 0);
      }
    }
    return;
  }
  die "PCL: internal -- the local-term lowering did not settle after $cap rewrites\n";
}

# Is the VALUE of the `local` term $l consumed by its statement $s?  No (0)
# only when the term is a whole item of a VOID comma list -- at $s's top
# level, or inside parentheses that are themselves such an item -- in a
# statement that is not a value position (the last statement of a block) and
# whose only top-level operators are commas (a trailing statement modifier
# allowed).  Anything else -- an argument, an operand, an assignment's right
# side, a subscript -- consumes it (ruling 4: those still refuse).
sub _local_value_consumed {
  my ($l, $s) = @_;
  my @item = ($l, _local_operand($l)) or return 1;
  return 1 if @item == 1;
  my $box = $l->parent;
  while (1) {
    my @k = $box->schildren;
    my ($i) = grep { $k[$_] == $item[0] } 0 .. $#k;
    return 1 if !defined $i;
    my $j = $i + @item - 1;
    return 1 if $j > $#k || $k[$j] != $item[-1];
    my $sep = sub { my $e = shift; !defined $e
      || ($e->isa('PPI::Token::Operator') && $e->content =~ /^(?:,|=>)$/)
      || ($e->isa('PPI::Token::Structure') && $e->content eq ';')
      || Pl::PExpr::Config::is_statement_modifier_word($e) };
    my $lhs = $box == $s && $i == 0 && $item[0]->isa('PPI::Structure::List')
           && $k[$j + 1] && $k[$j + 1]->content eq '=';
    return 1 unless ($i == 0 || $sep->($k[$i - 1])) && ($lhs || $sep->($k[$j + 1]));
    if ($box == $s) {
      # `(my $x, local $_) = @_;`: an lvalue of a top-level list assignment
      # receives a value, it does not hand one on (ExtUtils::CBuilder's
      # Windows.pm 70, dumpvar.pl 70) -- an effect-only miss.
      return 0 if $i == 0 && $item[0]->isa('PPI::Structure::List')
               && $k[$j + 1] && $k[$j + 1]->isa('PPI::Token::Operator')
               && $k[$j + 1]->content eq '=';
      return 1 if _stmt_in_value_position($s);
      my ($pre) = _stmt_modifier_split($s);
      return 1 if grep { $_->isa('PPI::Token::Operator') && $_->content !~ /^(?:,|=>)$/ } @$pre;
      return 0;
    }
    # up one level: the box must be the only statement of a paren list
    my $list = $box->parent;
    return 1 unless $list && $list->isa('PPI::Structure::List') && $list->schildren == 1;
    @item = ($list);
    $box = $list->parent or return 1;
  }
}

# Is statement $s's VALUE used?  Only the LAST statement of a block can be,
# and only when the block's own value is: a sub body (named or anonymous), a
# `do` / `eval` block, or the block of an if / unless / else / bare block that
# is itself in a value position.  A loop body's last statement is void, and
# so is any statement of the file itself -- unless the caller passes $uv, the
# statement whose value is the UNIT's (_unit_value_stmt): then $uv, and the
# value-position statements inside it, are valued too.  (Without $uv: the
# old answer, kept by the `local` term passes.)
sub _stmt_in_value_position {
  my ($s, $uv) = @_;
  my $p = $s->parent or return 1;
  return ($uv && $s == $uv) ? 1 : 0 if $p->isa('PPI::Document');
  return 1 unless $p->isa('PPI::Structure::Block');
  return 0 unless $p->schild(-1) == $s;
  my $owner = $p->parent or return 1;
  return 1 if $owner->isa('PPI::Statement::Sub');
  my $pv = $p->sprevious_sibling;
  return 1 if $pv && $pv->isa('PPI::Token::Word') && $pv->content =~ /^(?:sub|do|eval)$/;
  return 1 if $pv && ($pv->isa('PPI::Structure::Signature') || $pv->isa('PPI::Token::Prototype'));
  return 1 unless $owner->isa('PPI::Statement::Compound');
  my $kw = $owner->schild(0);
  $kw = $kw->snext_sibling if $kw && $kw->isa('PPI::Token::Label');
  return 0 if $kw && $kw->isa('PPI::Token::Word')
           && $kw->content =~ /^(?:while|until|for|foreach)$/;
  return _stmt_in_value_position($owner, $uv);
}

# The document statement whose value is the UNIT's value: a string eval's
# and a `do FILE`'s value (eval mode) and a required file's true value
# (module mode) are their last statement's; a PROGRAM file's last statement
# has no reader (undef).  The last significant child of the document, past
# what does not run as a statement there: a named sub's definition (the
# segment lowering hoists it out of the statement stream, so the statement
# before it is the tail the eval / module tail machinery lowers), a null
# statement, `__END__` / `__DATA__`.
sub _unit_value_stmt {
  my ($self, $doc) = @_;
  return undef if $self->_program_unit;
  for my $k (reverse $doc->schildren) {
    next if $k->isa('PPI::Statement::Null') || $k->isa('PPI::Statement::End')
         || $k->isa('PPI::Statement::Data');
    next if $k->isa('PPI::Statement::Sub') && $k->name
         && !$k->isa('PPI::Statement::Scheduled');
    return $k;
  }
  return undef;
}

# A `local` WORD that is the keyword (not a hash key, method or sub name).
sub _is_local_term_word {
  my $t = $_[1];
  return 0 unless $t->isa('PPI::Token::Word') && $t->content eq 'local';
  my ($n, $p) = ($t->snext_sibling, $t->sprevious_sibling);
  return 0 if $n && $n->isa('PPI::Token::Operator') && $n->content eq '=>';
  return 0 if $p && $p->isa('PPI::Token::Operator') && $p->content eq '->';
  return 0 if $p && $p->isa('PPI::Token::Word') && $p->content eq 'sub';
  my $par = $t->parent;
  return 0 if !$n && $par->isa('PPI::Statement::Expression')
    && $par->parent && $par->parent->isa('PPI::Structure::Subscript');
  return 1;
}

# The statement a block lowers that holds $el: the innermost statement whose
# parent is the document or a statement block (a DEREF block `@{...}` is part
# of an expression, not a statement sequence).
sub _real_statement_of {
  my ($el) = @_;
  for (my $s = $el->statement; $s; $s = $s->parent && $s->parent->statement) {
    my $p = $s->parent or return undef;
    return $s if $p->isa('PPI::Document');
    next unless $p->isa('PPI::Structure::Block');
    my $pv = $p->sprevious_sibling;
    return $s unless $pv && $pv->isa('PPI::Token::Cast');
  }
  return undef;
}

# The `local`s the statement machinery already owns: the statement's own
# leading `local`, `delete local` and a signature default (left alone, #3410).
# An inner `local` of the SAME operand under a leading one (`local @b =
# local(@b) = LIST`, `local $h{k} = local $h{k} = 1`) is NOT: left in the
# statement it lowered as `local X = (X = LIST)`, whose right side wrote the
# OUTER X before the local saved it, so the scope's end restored LIST
# (s544b, #5796: perl `local $x = local $x = 5` restores 1; the scalar, hash
# and element spellings kept 5) -- it is hoisted like any other chain link.
sub _local_term_reached {
  my ($l, $s) = @_;
  return _local_stmt_splits($l) ? 0 : 1 if $s->schild(0) == $l;
  # `delete local ELEM` is the statement machinery's only as a whole VOID
  # statement (Pl::Stmt::local_delete_shape, an if / unless modifier
  # included); as a TERM of an expression, or as a block's VALUED last
  # statement, the hoist gives the term its value -- the deleted element
  # (#5001: the expression lowered as a plain delete, the element gone for good).
  return (_delete_local_stmt($l, $s) && !_stmt_in_value_position($s)) ? 1 : 0
    if _after_delete($l);
  for (my $a = $l->parent; $a && $a != $s; $a = $a->parent) {
    return 1 if $a->isa('PPI::Structure::Signature');
  }
  return 0;
}

# Is the statement that STARTS with the `local` $l a sequence of two (#6993)?
#   'op'    `local OPERAND OP= V`: perl localizes, then applies OP to the fresh
#           value -- `local OPERAND; OPERAND OP= V;` (the lowering stored the
#           localization alone);
#   'tail'  `local OPERAND = LIST or TAIL` (and / or / xor): the assignment is
#           the low operator's LEFT side -- `local OPERAND; OPERAND = LIST or
#           TAIL;` (the lowering took the tail into the right side: `local
#           ($k) = f() or die` called f in scalar context).
# '' = neither.  Both are the term hoist's rewrite (_hoist_local_term).
sub _local_stmt_splits {
  my ($l) = @_;
  my @op = _local_operand($l);
  my $o = @op ? $op[-1]->snext_sibling : $l->snext_sibling;
  my $compound = Pl::PExpr::TokenUtils::compound_assign_text_re();
  # an operand the hoist cannot name twice (`local our $x += 1`, `local
  # $h{$i++} .= V`): 'op' as well -- the hoist declines and the statement is
  # refused, never a lost store
  while (!@op && $o && !($o->isa('PPI::Token::Operator') && $o->content =~ /\A(?:=|$compound)\z/)) {
    $o = $o->snext_sibling;
  }
  return '' unless $o && $o->isa('PPI::Token::Operator');
  return 'op' if $o->content =~ /\A$compound\z/;
  return '' if !@op;
  return '' if $o->content ne '=';
  for (my $t = $o; $t = $t->snext_sibling; ) {
    return ''     if Pl::PExpr::Config::is_statement_modifier_word($t);
    return 'tail' if $t->isa('PPI::Token::Operator') && $t->content =~ /\A(?:and|or|xor)\z/;
  }
  return '';
}

# Does the `local` word $l sit in the INIT statement of the C-style header
# `(INIT; COND; STEP)` of compound statement $s (#5890)?
sub _in_c_for_init {
  my ($l, $s) = @_;
  my ($f) = grep { $_->isa('PPI::Structure::For') } $s->schildren;
  return 0 if !$f;
  my ($init) = $f->schildren;
  return 0 if !$init || !$init->isa('PPI::Statement') || $init->isa('PPI::Statement::Null');
  for (my $a = $l->parent; $a && $a != $f; $a = $a->parent) {
    return 1 if $a == $init;
  }
  return 0;
}

# Is the `local` word $l the operand of a `delete` (`delete local ELEM`)?
sub _after_delete {
  my ($l) = @_;
  my $p = $l->sprevious_sibling;
  return ($p && $p->isa('PPI::Token::Word') && $p->content eq 'delete') ? 1 : 0;
}

# ... and is that `delete` the first word of statement $s (the statement form)?
sub _delete_local_stmt {
  my ($l, $s) = @_;
  return (_after_delete($l) && $s->schild(0) == $l->sprevious_sibling) ? 1 : 0;
}

# Does the statement machinery own the `delete local` at $l outright -- the
# statement form `delete local ELEM`, or a `my` / `our` declaration whose `=`
# is followed directly by the `delete` (Pl::Stmt::is_local_stmt's seam shape)?
# A `delete local` deeper in the expression (`my $t = C ? delete local … : 0`)
# is not: the seam lowered it as a plain delete.
sub _delete_local_owned {
  my ($l, $s) = @_;
  return 1 if _delete_local_stmt($l, $s);
  return 0 unless Pl::Stmt::is_local_stmt($s);
  my $eq = $l->sprevious_sibling->sprevious_sibling;
  return ($eq && $eq->isa('PPI::Token::Operator') && $eq->content eq '=' && $eq->parent == $s) ? 1 : 0;
}

# The elements after a `local` word that form its operand: a variable / glob /
# deref / parenthesised list, then any chain of subscripts and `->`.  () when the shape is anything else, or when the
# operand would do work if evaluated twice (a call, ++/--, an assignment).
sub _local_operand {
  my ($l) = @_;
  my @op;
  my $e = $l->snext_sibling or return ();
  # `local +(EXPR)->[...]`: an element reached through an expression base.
  my $plus;
  if ($e->isa('PPI::Token::Operator') && $e->content eq '+') {
    $plus = $e; $e = $e->snext_sibling or return ();
    return () unless $e->isa('PPI::Structure::List');
  }
  if ($e->isa('PPI::Token::Cast')) {
    push @op, $e; $e = $e->snext_sibling or return ();
    return () unless $e->isa('PPI::Structure::Block') || $e->isa('PPI::Token::Symbol');
  } elsif (!$e->isa('PPI::Token::Symbol') && !$e->isa('PPI::Structure::List')) {
    return ();
  }
  push @op, $e;
  while (my $n = $op[-1]->snext_sibling) {
    if ($n->isa('PPI::Structure::Subscript')
        || ($n->isa('PPI::Token::Operator') && $n->content eq '->')) {
      push @op, $n;
      next;
    }
    last;
  }
  return () if $op[-1]->isa('PPI::Token::Operator');
  return () if $plus && (@op < 3 || $op[1]->content ne '->');
  # a brace NAME (`${h}{k}`, `@{a}[0]`: brace_name_of) is the variable, not a
  # call of the word (#5372, s543l)
  my %bname = map { my $bn = $_->isa('PPI::Structure::Block') ? brace_name_of($_) : undef;
                    $bn ? (refaddr($bn->[0]) => 1) : () } @op;
  for my $el (@op) {
    for my $t ($el->isa('PPI::Node') ? $el->tokens : ($el)) {
      return () if $t->isa('PPI::Token::HereDoc');
      return () if $t->isa('PPI::Token::Operator')
        && $t->content =~ /^(?:\+\+|--|[-+*\/.x%&|^]?=|\*\*=|\/\/=|\|\|=|&&=|<<=|>>=)$/;
      return () if $t->isa('PPI::Token::Word') && !$bname{ refaddr $t }
        && !($t->parent->isa('PPI::Statement::Expression') && $t->parent->schildren == 1
             && $t->parent->parent && $t->parent->parent->isa('PPI::Structure::Subscript'));
    }
  }
  unshift @op, $plus if $plus;
  return @op;
}

# (statement-children-before-the-modifier, modifier-word, condition-elements)
# of a statement; the modifier is the first top-level if/unless/while/until/
# for/foreach word.  The trailing `;` is dropped.
sub _stmt_modifier_split {
  my ($s) = @_;
  my @k = $s->schildren;
  pop @k if @k && $k[-1]->isa('PPI::Token::Structure') && $k[-1]->content eq ';';
  for my $i (1 .. $#k) {
    next unless Pl::PExpr::Config::is_statement_modifier_word($k[$i]);
    return ([@k[0 .. $i - 1]], $k[$i]->content, [@k[$i + 1 .. $#k]]);
  }
  return (\@k, undef, []);
}

# The source text of an element run, or undef when it holds a here-doc (its
# body is not in the token text).
sub _elements_text {
  my (@el) = @_;
  my $from = $el[0];
  my $text = '';
  for (my $e = $from; $e; $e = $e->next_sibling) {
    for my $t ($e->isa('PPI::Node') ? $e->tokens : ($e)) {
      return undef if $t->isa('PPI::Token::HereDoc');
    }
    $text .= $e->content;
    last if $e == $el[-1];
  }
  return $text;
}

# Replace statement $s by the statements in $src (padded so their line numbers
# are $s's).  Returns 1, or 0 when the fragment does not parse back into
# exactly $want statements.
sub _replace_statement_by {
  my ($self, $s, $src, $want) = @_;
  my $line = $s->line_number || 1;
  my $frag = Pl::Parser::fragment_doc(("\n" x ($line - 1)) . $src) or return 0;
  my @new = $frag->schildren;
  return 0 unless @new == $want && !grep { !$_->isa('PPI::Statement') } @new;
  push @{ $self->{_local_term_frags} }, $frag;    # keep the tokens alive
  $_->remove for @new;
  # The replacement keeps $s's NUMBER OF LINES (#3364): PPI numbers every
  # later token by counting newlines in the content, so a shorter text shifts
  # every `at FILE line N` below it (a running total over the file).
  my $lost = ($s->content =~ tr/\n//) - (join(q{}, map { $_->content } @new) =~ tr/\n//);
  for my $i (0 .. $#new) {
    $s->insert_before($new[$i])
      or die "PCL: internal -- could not split the local statement at line $line\n";
    $s->insert_before(PPI::Token::Whitespace->new(
      $i == $#new && $lost > 0 ? "\n" x $lost : ' '));
  }
  $s->delete;
  return 1;
}

# The condition prologue for a modifier: (decl-text, guard-text) -- the
# condition evaluated ONCE into a fresh lexical -- or ('', '') with none.
sub _local_cond_prologue {
  my ($self, $mod, $cond) = @_;
  return ('', '') if !defined $mod;
  my $ct = _elements_text(@$cond);
  return () if !defined $ct;
  my $tmp = $self->_local_cond_tmp;
  my $neg = $mod eq 'unless' ? '!' : '!!';
  return ("my $tmp = $neg($ct);", " if $tmp");
}

# A fresh lexical for a condition evaluated ONCE (the prologue above, the void
# ternary below).
sub _local_cond_tmp {
  my ($self) = @_;
  return '$__pcl_lcond_' . ++$self->{_local_term_n};
}

# THE VOID TERNARY, the third spelling of shape (a) (#5512, s543ab): `COND ? A
# : B;` in a void position IS `A if COND; B unless COND;` with COND evaluated
# ONCE into a temporary -- and a `local` in an arm then lasts to the end of
# the ENCLOSING block, perl's extent (`$#_ > 0 ? @p = @_ : (local *p = shift);`,
# Rosetta 1259: the alias holds for the rest of the sub).  An arm that is one
# parenthesised expression is that expression; an arm that is itself a
# ternary (`C1 ? A : C2 ? B : D`) splits again under its guard.  Returns the
# replacement statements' texts, or () when @$pre is not a top-level ternary
# with a `local` in an arm -- or when COND or the ELSE arm holds an operator
# that binds LOOSER than `?:` (an assignment, a comma, and/or/xor/not: then
# the ternary is that operator's operand), or a part has a heredoc.  $guard:
# the condition text a nested ternary already runs under.
sub _void_ternary_stmts {
  my ($self, $pre, $guard) = @_;
  my ($q, $c) = _top_ternary($pre) or return ();
  my @cond = @$pre[0 .. $q - 1];
  my @a    = @$pre[$q + 1 .. $c - 1];
  my @b    = @$pre[$c + 1 .. $#$pre];
  return () if !@cond || !@a || !@b;
  for my $t (@cond, @b) {
    return () if $t->isa('PPI::Token::Operator')
              && ($t->content =~ /^(?:,|=>|and|or|xor|not)$/
                  || Pl::PExpr::TokenUtils::is_assign_op($t->content));
  }
  my $has_local = sub {
    grep { _is_local_term_word(undef, $_)
           || ($_->isa('PPI::Node') && $_->find_first(\&_is_local_term_word)) } @{ $_[0] };
  };
  return () if !$has_local->(\@a) && !$has_local->(\@b);
  my $ct = _elements_text(@cond);
  return () if !defined $ct;
  my $tmp = $self->_local_cond_tmp;
  my @out = (defined $guard ? "my $tmp = ($guard) && !!($ct);" : "my $tmp = !!($ct);");
  for my $arm ([\@a, $tmp], [\@b, defined $guard ? "($guard) && !$tmp" : "!$tmp"]) {
    my ($toks, $g) = @$arm;
    my $t = _unwrap_paren_term($toks);
    if (_top_ternary($t)) {
      my @n = $self->_void_ternary_stmts($t, $g);
      if (@n) { push @out, @n; next }
    }
    my $tt = _elements_text(@$t);
    return () if !defined $tt;
    push @out, "$tt if $g;";
  }
  return @out;
}

# The top-level `?` of a token run and the `:` that closes it (a `?` inside
# the middle operand opens a nested pair), as indices; () when there is none.
sub _top_ternary {
  my ($pre) = @_;
  my ($q, $depth);
  for my $i (0 .. $#$pre) {
    my $t = $pre->[$i];
    next unless $t->isa('PPI::Token::Operator');
    if ($t->content eq '?') { $q //= $i; $depth++; next }
    return ($q, $i) if $t->content eq ':' && defined $q && --$depth == 0;
  }
  return ();
}

# Shape (a): a void comma list with a top-level `local` term -- and (RULED
# s519 #3, DECIDED ## s519) its logical spelling `COND and (LIST);` /
# `COND && (LIST);` (`or` / `||`: unless), which IS the statement-modifier
# shape `(LIST) if COND;` and takes the same split: COND evaluated once into a
# temporary, each term guarded by it, a `local` term then a leading local
# under a modifier, restored at the ENCLOSING block's end exactly as perl's is
# (Role::Tiny 307: `$x = $h{$k} and ((local @{$x}{@c}), (delete @{$x}{@c}),);`).
# Its third spelling is the void TERNARY `COND ? A : B;` (#5512,
# _void_ternary_stmts): each arm a statement under COND evaluated once.
sub _split_void_local_list {
  my ($self, $s) = @_;
  return 0 unless ref($s) eq 'PPI::Statement' || ref($s) eq 'PPI::Statement::Expression';
  return 0 if _stmt_in_value_position($s);
  my ($pre, $mod, $cond) = _stmt_modifier_split($s);
  return 0 if defined $mod && $mod !~ /^(?:if|unless)$/;
  my $logical = 0;
  if (!defined $mod) {
    # the ternary's value is the UNIT's when it ends an eval text / `do FILE`
    # / required file: no split there, the #3370 refusal stays (s543ab)
    if (!_stmt_in_value_position($s, $self->_unit_value_stmt($s->top))
        && (my @st = $self->_void_ternary_stmts($pre))) {
      return $self->_replace_statement_by($s, join(' ', @st), scalar @st);
    }
    my ($m, $c, $items) = _logical_local_list($pre);
    ($pre, $mod, $cond, $logical) = ($items, $m, $c, 1) if $m;
  }
  my (@terms, @cur);
  for my $k (@$pre) {
    if ($k->isa('PPI::Token::Operator') && $k->content =~ /^(?:,|=>)$/) {
      push @terms, [@cur] if @cur; @cur = ();
      next;
    }
    push @cur, $k;
  }
  push @terms, [@cur] if @cur;
  # `(local X)` as a term of the logical shape is the term `local X`.
  @terms = map { _unwrap_paren_term($_) } @terms if $logical;
  return 0 unless @terms > 1 || $logical;
  return 0 unless grep { $_->[0]->isa('PPI::Token::Word') && $_->[0]->content eq 'local' } @terms;
  # The list must be the statement's OWN (#3363): a loose and/or/xor/not at
  # its top level owns the commas (`$ok or h(), local $x` is `$ok or (h(),
  # local $x)` -- _logical_local_list lowers the shapes it recognises), and so
  # does a paren-less list operator in any term but the last (`print "a",
  # local $x = 5` is ONE call; the hoist lowers it).
  return 0 if !$logical && grep { $_->isa('PPI::Token::Operator')
                                  && $_->content =~ /^(?:and|or|xor|not)$/ } @$pre;
  for my $t (@terms[0 .. $#terms - 1]) {
    return 0 if grep { $_->isa('PPI::Token::Word') && $self->_word_takes_list($_) } @$t;
  }
  my ($decl, $guard) = $self->_local_cond_prologue($mod, $cond) or return 0;
  my @stmts = length $decl ? ($decl) : ();
  for my $t (@terms) {
    my $tt = _elements_text(@$t);
    return 0 if !defined $tt;
    push @stmts, "$tt$guard;";
  }
  return $self->_replace_statement_by($s, join(' ', @stmts), scalar @stmts);
}

# The logical spelling of shape (a): the statement's children are
# `COND OP (LIST)` with OP and/&&/or/||, or `COND OP … local …` with OP the
# low-precedence and/or, whose right operand is then the whole comma list
# after it (B::Deparse 6279 `$cv and local($self->{curcv}) = $cv, local(…);`,
# YAML::PP::Emitter 508 `DEBUG and local $Data::Dumper::Useqq = 1;`).
# Returns (modifier, COND-elements, LIST-items) -- 'if' for and/&&, 'unless'
# for or/|| -- or () when the shape is anything else, or when COND holds an
# operator binding LOOSER than OP (then OP's left operand is not COND:
# `$x = A && (L)` assigns the `&&`).
sub _logical_local_list {
  my ($pre) = @_;
  my @k = @$pre;
  for my $i (1 .. $#k - 1) {
    next unless $k[$i]->isa('PPI::Token::Operator') && $k[$i]->content =~ /^(?:and|or)$/;
    my @c = @k[0 .. $i - 1];
    my @r = @k[$i + 1 .. $#k];
    # the right operand is a comma list with a top-level `local` term (#3363:
    # `$ok or h(), local $x = 9` -- not only a list that STARTS with it)
    next unless grep { $_->isa('PPI::Token::Word') && $_->content eq 'local' } @r;
    my $loose = qr/^(?:and|or|xor)$/;
    return () if grep { $_->isa('PPI::Token::Operator') && $_->content =~ $loose } @r;
    return () if $k[$i]->content eq 'and'
              && grep { $_->isa('PPI::Token::Operator') && $_->content =~ /^(?:or|xor)$/ } @c;
    return ($k[$i]->content eq 'and' ? 'if' : 'unless', \@c, \@r);
  }
  return () unless @k >= 3 && $k[-1]->isa('PPI::Structure::List')
                && $k[-2]->isa('PPI::Token::Operator');
  my $op = $k[-2]->content;
  return () unless $op =~ /^(?:and|&&|or|\|\|)$/;
  my @c = @k[0 .. $#k - 2];
  my $looser = $op eq 'or' ? qr/^$/
             : $op eq 'and' ? qr/^(?:or|xor)$/
             : qr/^(?:[-+*\/.x%&|^]?=|\*\*=|\/\/=|\|\|=|&&=|<<=|>>=|\?|:|,|=>|\.\.\.?|not|and|or|xor|\|\||\/\/)$/;
  for my $t (@c) {
    return () if $t->isa('PPI::Token::Operator') && $t->content =~ $looser;
  }
  my $list = $k[-1];
  return () unless $list->find_first(\&_is_local_term_word);
  my @in = $list->schildren;
  return () unless @in == 1 && $in[0]->isa('PPI::Statement');
  return ($op =~ /^(?:and|&&)$/ ? 'if' : 'unless', \@c, [$in[0]->schildren]);
}

# A term that is exactly one parenthesised single-statement list, as that
# statement's children; any other term unchanged.
sub _unwrap_paren_term {
  my ($t) = @_;
  return $t unless @$t == 1 && $t->[0]->isa('PPI::Structure::List');
  my @in = $t->[0]->schildren;
  return $t unless @in == 1 && $in[0]->isa('PPI::Statement');
  my @k = $in[0]->schildren;
  return @k ? [@k] : $t;
}

# Shape (b): the statement's first evaluation is the `local` term.
# THE HOIST INVARIANT (RULED s519 #1; docs/ir-spec.md "A `local` TERM"):
# `local OPERAND;` moved to just before the statement is the same program,
# because (1) nothing the statement evaluates before the term can observe the
# pre-local value -- CHECKED, not assumed (#3363): every word before the term
# is asked _word_before_local and a call that runs FIRST refuses (a method
# INVOCANT is bound to a temporary before the local instead), a comma only
# separates the arguments of a call owning the term, the other tokens must be
# _token_inert_before_local, the operand is not named before it, and an
# assignment's right side is checked too when the term is in its left
# operand -- (2) the restore point is the enclosing block's end in both
# readings (a `while` / `until` condition's: the LOOP's end, so the loop is
# wrapped in a bare block, #3368), and (3) the term's VALUE is the localized
# variable's new value in both.  Guards: Pl/t/local-term-01.t rows 6 and 12
# (`f(local $x = 1)` passes 1; in `(local $x = 2) + g()` g reads 2), 17-21, 26.
# The term's own RIGHT side runs before the localization in perl: one that can
# read the operand is computed into a lexical first (#6706, _local_rhs_*).
sub _hoist_local_term {
  my ($self, $l, $s) = @_;
  return 0 if $s->isa('PPI::Statement::Sub')
           || $s->isa('PPI::Statement::Include') || $s->isa('PPI::Statement::Package');
  my $compound = $s->isa('PPI::Statement::Compound');
  my $kwtok = $compound ? $s->schild(0) : undef;
  $kwtok = $kwtok->snext_sibling if $kwtok && $kwtok->isa('PPI::Token::Label');
  my $kw = $kwtok ? $kwtok->content : '';
  # The INIT of a C-style `for (INIT; COND; STEP)` is the first thing the
  # statement evaluates, and perl restores a `local` there at the END OF THE
  # ENCLOSING BLOCK -- measured (s545c, #5890): after the loop the localized
  # value is still in force, and it is back at the enclosing block's end --
  # which is the hoist's own restore point; the keyword (and a label) before
  # it evaluate nothing.  A term in COND or STEP is not first: not hoisted.
  my $cfor_kw = ($compound && $kw =~ /^(?:for|foreach)$/
                 && _in_c_for_init($l, $s)) ? $kwtok : undef;
  for (my $a = $l->parent; $a && $a != $s; $a = $a->parent) {
    # a DEREF block `@{local X}` is part of the expression ...
    next if $a->isa('PPI::Structure::Block') && $a->sprevious_sibling
         && $a->sprevious_sibling->isa('PPI::Token::Cast');
    # ... and so is the FIRST condition of if/unless/while/until, which the
    # statement evaluates first (perl's local there lasts to the block end).
    next if $compound && $a->isa('PPI::Structure::Condition') && $a->parent == $s
         && $kw =~ /^(?:if|unless|while|until)$/
         && $s->find_first('PPI::Structure::Condition') == $a;
    # ... and a statement modifier's condition, PPI's Condition too (below)
    next if !$compound && $a->isa('PPI::Structure::Condition') && $a->parent == $s;
    return 0 if $a->isa('PPI::Structure::Condition') || $a->isa('PPI::Structure::Block');
  }
  my @op = _local_operand($l) or return 0;
  my %names = map { $_->symbol => 1 }
              grep { $_->isa('PPI::Token::Symbol') } map { $_->isa('PPI::Node') ? $_->tokens : ($_) } @op;
  # ... and the variable a brace NAME in it spells (`${h}{k}` names %h, s543l)
  $names{ $_->[1] } = 1 for map { $_->isa('PPI::Structure::Block') ? (brace_name_of($_) // ()) : () } @op;
  # The left operand of an assignment runs AFTER its right side, so the right
  # side is checked like the tokens before the term: `(local $g) = ($g + 1)`
  # reads the OLD $g (#3363); `@{local $x[0][0]} = 1` may hoist.
  for (my $a = $l->parent; $a && $a != $s; $a = $a->parent) {
    my $n = $a->snext_sibling;
    next unless $n && $n->isa('PPI::Token::Operator')
             && $n->content =~ /^(?:[-+*\/.x%&|^]?=|\*\*=|\/\/=|\|\|=|&&=|<<=|>>=)$/;
    for (my $r = $n->next_sibling; $r; $r = $r->next_sibling) {
      for my $t ($r->isa('PPI::Node') ? $r->tokens : ($r)) {
        return 0 if $t->isa('PPI::Token::Word') ? $self->_word_before_local($t, $l) ne 'inert'
                  : !_token_inert_before_local($t, \%names);
      }
    }
  }
  # A CHAIN of locals (#5796, s544b; ir-spec 7.2): `local $SIG{INT} = local
  # $SIG{TERM} = sub {...}`.  perl runs an assignment's RIGHT side first, so
  # (a) the term's OWN right side runs before its localization -- hoisted, it
  # would run after and read the new undef: one that reads what the term
  # localizes is evaluated into a TEMPORARY before the local, perl's own order
  # (#6706; `$rhs` below) --
  # and (b) the LEFT side of a plain `=` chain whose right side holds the
  # term runs AFTER the term, as it does once the term is hoisted: those
  # tokens are not asked (the outer `local $SIG{INT}`, `$h{a} =`).
  my @rhs = _local_rhs_region(\@op);
  my $reads = !@rhs ? '' : _local_rhs_reads_operand(\@op, \%names, \@rhs) ? 'named'
            : $self->_local_rhs_may_read(\%names, \@rhs) ? 'call' : '';
  if ($kw =~ /^(?:while|until)$/) {    # evaluated per iteration: no temporary before the loop
    return 0 if $reads eq 'named';
    $reads = '';
  }
  my %after = map { refaddr($_) => 1 }
              map { $_->isa('PPI::Node') ? $_->tokens : ($_) } _local_lhs_after_term($l, $s);
  my ($pre, $mod, $cond) = $compound ? ([$s->schildren], undef, []) : _stmt_modifier_split($s);
  return 0 if defined $mod && $mod !~ /^(?:if|unless)$/;
  # A term in the statement's own MODIFIER condition (`die "deep\n" if (local
  # $D = $D + 1) > MAX`, #6706): the condition runs first, so it becomes a
  # statement of its own -- the next round hoists the term there -- and the
  # guarded part asks its value; the restore stays the enclosing block's end.
  if (defined $mod && grep { $_ == $l || ($_->isa('PPI::Node') && $l->descendant_of($_)) } @$cond) {
    return 0 if $s->find_first('PPI::Token::HereDoc');
    my ($decl, $guard) = $self->_local_cond_prologue($mod, $cond) or return 0;
    my $text = _elements_text(@$pre);
    return 0 if !defined $text;
    return $self->_replace_statement_by($s, "$decl $text$guard;", 2);
  }
  # A method invocant that runs calls (`cfg()->m(local …)`, `$o->get->m(…)`)
  # is evaluated ONCE into a temporary BEFORE the local, as perl does (#3363).
  my @inv = $compound ? () : $self->_local_invocant($l, $pre);
  my %inv = map { refaddr($_) => 1 } map { $_->isa('PPI::Node') ? $_->tokens : ($_) } @inv;
  my $owner;      # a comma separates ARGUMENTS only after the call owning them
  my %pass;       # an earlier delete of another literal key of the term's aggregate
  my $computed;   # an operator / a subscript before the term computes from variables
  # The #5330 widening (value operators, element commas, an other-key delete)
  # only where the restore point is the hoist's: not inside a DEREF block,
  # which is a scope of its own in perl (#5381).
  my $wide = 1;
  for (my $a = $l->parent; $a && $a != $s; $a = $a->parent) {
    $wide = 0 if $a->isa('PPI::Structure::Block');
  }
  for my $t ($s->tokens) {
    last if $t == $l;
    next if $inv{ refaddr $t } || $pass{ refaddr $t } || $after{ refaddr $t };
    if ($t->isa('PPI::Token::Word')) {
      next if $cfor_kw && $t == $cfor_kw;
      if ($wide and my @d = _other_key_delete($t, \@op)) { $pass{ refaddr $_ } = 1 for @d; next }
      my $k = $self->_word_before_local($t, $l);
      return 0 if $k eq 'first';
      $owner = 1 if $k eq 'owner';
      next;
    }
    return 0 if $t->isa('PPI::Token::Operator') && $t->content =~ /^(?:,|=>)$/ && !$owner
             && !_decl_list_comma($t) && !($wide && _nested_element_comma($t));
    $computed = 1 if $t->parent->isa('PPI::Structure::Subscript');
    if ($wide && _value_operator($t)) { $computed = 1; next }
    return 0 if !_token_inert_before_local($t, \%names);
  }
  # The temporary moves the right side above what stands before the term; a
  # right side with an EFFECT of its own (`$i++`, a call) may not pass a value
  # already computed there (`$i * 10 + (local $D = $D + $i++)`).
  if ($reads && $computed && _has_effect(@rhs)) {
    return 0 if $reads eq 'named';
    $reads = '';
  }
  my ($decl, $guard) = $self->_local_cond_prologue($mod, $cond) or return 0;
  my $optext = _elements_text(@op);
  return 0 if !defined $optext;
  my @decls = length $decl ? ($decl) : ();
  my $invtmp;
  if (@inv) {
    my $it = _elements_text(@inv);
    return 0 if !defined $it;
    $invtmp = '$__pcl_linv_' . ++$self->{_local_term_n};
    my ($cv) = $guard =~ /(\$\w+)$/;
    push @decls, defined $cv ? "my $invtmp = $cv ? scalar($it) : undef;" : "my $invtmp = $it;";
  }
  if ($op[0]->isa('PPI::Token::Operator')) {   # +(EXPR)->...: name the base once
    my $b = '$__pcl_lbase_' . ++$self->{_local_term_n};
    push @decls, "my $b = " . $op[1]->content . ";";
    $optext = $b . _elements_text(@op[2 .. $#op]);
  }
  # The right side that reads its own target, evaluated once BEFORE the local
  # (#6706; perl: right side, save, assign) in the context the operand gives it.
  my ($rhstmp, %rhs);
  if ($reads) {
    my $rt = _elements_text(@rhs);
    return 0 if !defined $rt;
    my $list = $op[0]->isa('PPI::Structure::List') || $optext =~ /^[\@%]/;
    $rhstmp = ($list ? '@' : '$') . '__pcl_lrhs_' . ++$self->{_local_term_n};
    push @decls, length $guard ? ("my $rhstmp;", "$rhstmp = $rt$guard;") : ("my $rhstmp = $rt;");
    for (my $e = $rhs[0]; $e; $e = $e->next_sibling) {
      $rhs{ refaddr $_ } = 1 for $e->isa('PPI::Node') ? $e->tokens : ($e);
      last if $e == $rhs[-1];
    }
  }
  # The statement without the word (and the whitespace after it).  A HEREDOC
  # keeps its `<<TAG` token in the text; its BODY is not token text, so it is
  # appended after the rebuilt statement (#3512) -- perl reads a here-doc body
  # from the lines after its `<<TAG` line.  The operand / invocant / condition
  # copies decline on a here-doc before this point; one outside the rebuilt
  # text (after a modifier) declines here.
  my @heredocs;
  my $hd_line_ends;     # a newline after a here-doc: its body would land mid-statement
  my $ws = $l->next_sibling;
  $ws = undef unless $ws && $ws->isa(q{PPI::Token::Whitespace});
  my $body = q{};
  my $stop = !defined $mod ? undef
            : $pre->[-1]->isa(q{PPI::Node}) ? ($pre->[-1]->tokens)[-1] : $pre->[-1];
  for my $t ($s->tokens) {
    last if !defined $stop && $t->isa(q{PPI::Token::Structure}) && $t->content eq q{;}
         && $t->parent == $s;
    if ($inv{ refaddr $t }) {
      $body .= $invtmp if !length $body || $body !~ /\Q$invtmp\E\z/;
    } elsif ($rhs{ refaddr $t }) {
      $body .= $rhstmp if $body !~ /\Q$rhstmp\E\z/;
    } elsif (!($t == $l || ($ws && $t == $ws))) {
      $hd_line_ends = 1 if @heredocs && $t->content =~ /\n/;
      $body .= $t->content;
      push @heredocs, $t if $t->isa(q{PPI::Token::HereDoc});
    }
    last if defined $stop && $t == $stop;
  }
  $body .= "$guard;" if !$compound;
  return 0 if @heredocs != grep { $_->isa(q{PPI::Token::HereDoc}) } $s->tokens;
  return 0 if @heredocs && ($compound || $hd_line_ends);
  my $hdtext = @heredocs ? "\n" . join(q{}, map { join(q{}, $_->heredoc) . $_->terminator . "\n" } @heredocs) : q{};
  # `delete local ELEM` (#5001): the hoisted local keeps the element's value
  # and the term left behind is `delete ELEM` -- its value the OLD element(s),
  # the element gone until the block's end, as perl's.  The old value is
  # COPIED into a temporary first (`my $t = ELEM; local ELEM = $t;`): a tied
  # element read in the local's own right side is FETCHed only after the local
  # stored undef (perl's order too), so `local ELEM = ELEM` lost it
  # (perl-tests/local.t's tied rows); under a modifier the copy is taken only
  # when the condition holds.  The operand is side-effect free
  # (_local_operand), so reading it again is the same program.
  my $keep = '';
  if (_after_delete($l)) {
    my $sig = substr($optext, 0, 1);
    return 0 if $sig ne '$' && $sig ne '@';
    my $tmp = ($sig eq '@' ? '@' : '$') . '__pcl_ldel_' . ++$self->{_local_term_n};
    my ($cv) = $guard =~ /(\$\w+)$/;
    push @decls, !defined $cv ? "my $tmp = $optext;"
               : $sig eq '@' ? "my $tmp = $cv ? ($optext) : ();" : "my $tmp = $cv ? $optext : undef;";
    $keep = " = $tmp";
  }
  if ($kw =~ /^(?:while|until)$/) {
    # perl restores a LOOP condition's local per iteration and when the loop
    # ends (RT #7615's to-the-block-end reading is if / unless only).  Wrapped
    # in a bare block, the local lasts exactly the loop; the per-iteration
    # restore is unobservable unless the condition itself reads the variable
    # again -- that shape is not lowered (#3368).
    my %own = map { refaddr($_) => 1 } map { $_->isa('PPI::Node') ? $_->tokens : ($_) } @op;
    my $c = $s->find_first('PPI::Structure::Condition') or return 0;
    return 0 if grep { !$own{ refaddr $_ } && $_->isa('PPI::Token::Symbol') && $names{ $_->symbol } }
                $c->tokens;
    return $self->_replace_statement_by($s, join(' ', '{', @decls, "local $optext$keep;", $body, '}') . $hdtext, 1);
  }
  my @stmts = (@decls, "local $optext$keep$guard;", $body);
  return $self->_replace_statement_by($s, join(' ', @stmts) . $hdtext, scalar @stmts);
}

# (#5796) The elements left of the `local` term $l that are the LEFT side of
# a plain `=` chain whose right side holds the term, level by level up to
# statement $s: `local $SIG{INT} =` before `local $SIG{TERM} = ...`, `$h{a} =`,
# `my $v =`.  perl evaluates a plain assignment's right side first, so they
# run AFTER the term.  Between the term and the nearest `=` only operands of
# the right side may stand (a comma, `=>` or low-precedence word there means
# the term is not in that right side); left of an `=` only an lvalue's parts
# (a variable, deref, subscript, list, `->`, a declarator or `local`); an
# op-assignment (`+=`: its left side runs first) or anything else ends it.
sub _local_lhs_after_term {
  my ($l, $s) = @_;
  my @lhs;
  for (my $c = $l; $c && $c != $s; $c = $c->parent) {
    my $in_lhs = 0;
    for (my $p = $c->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
      my $op = $p->isa('PPI::Token::Operator') ? $p->content : undef;
      if (defined $op && $op eq '=') { push @lhs, $p; $in_lhs = 1; next; }
      if (!$in_lhs) {
        last if defined $op && $op =~ /^(?:,|=>|and|or|xor|not)$/;
        last if ($p->isa('PPI::Token::Structure') && $p->content eq ';')
             || Pl::PExpr::Config::is_statement_modifier_word($p);
        next;
      }
      last unless $p->isa('PPI::Token::Symbol') || $p->isa('PPI::Token::Cast')
               || $p->isa('PPI::Structure::Block') || $p->isa('PPI::Structure::Subscript')
               || $p->isa('PPI::Structure::List')
               || (defined $op && $op eq '->')
               || ($p->isa('PPI::Token::Word') && $p->content =~ /^(?:my|our|state|local)$/);
      push @lhs, $p;
    }
  }
  return @lhs;
}

# The elements of the right side of the `local` term's OWN plain assignment
# (`local OPERAND = RHS`, the operand @$op); () without one.  It ends where a
# lower-precedence operator does: the next argument (`is(local $h{k} = 19,
# $h{k})`), a low `and` / `or`, a modifier.
sub _local_rhs_region {
  my ($op) = @_;
  my $eq = $op->[-1]->snext_sibling;
  return () unless $eq && $eq->isa('PPI::Token::Operator') && $eq->content eq '=';
  my @region;
  for (my $r = $eq->snext_sibling; $r; $r = $r->snext_sibling) {
    last if ($r->isa('PPI::Token::Operator') && $r->content =~ /^(?:,|=>|and|or|xor|not)$/)
         || ($r->isa('PPI::Token::Structure') && $r->content eq ';')
         || Pl::PExpr::Config::is_statement_modifier_word($r);
    push @region, $r;
  }
  return @region;
}

# The tokens of those elements that RUN with the right side: all but the body
# of an anonymous sub (a closure is made, not run).
sub _local_rhs_running_tokens {
  my ($region) = @_;
  my %closure;
  for my $e (@$region) {
    for my $w ($e->isa('PPI::Node') ? @{ $e->find('PPI::Token::Word') || [] } : ($e)) {
      next unless $w->isa('PPI::Token::Word') && $w->content eq 'sub';
      my $b = $w->snext_sibling;
      $b = $b->snext_sibling while $b && ($b->isa('PPI::Structure::Signature')
                                          || $b->isa('PPI::Token::Prototype'));
      $closure{ refaddr $_ } = 1 for $b && $b->isa('PPI::Structure::Block') ? $b->tokens : ();
    }
  }
  return grep { !$closure{ refaddr $_ } } map { $_->isa('PPI::Node') ? $_->tokens : ($_) } @$region;
}

# Can the right side @$region read what the term localizes (%$names) WITHOUT
# naming it -- through a call (`local $D = depth()`: a user sub, a method, a
# code reference, `do FILE`, `eval TEXT`) or through a builtin / match whose
# default operand it is (`local $_ = lc`, `local $_ = /x(.)/ ? $1 : ''`)?
# A builtin with operands, a constant and a hash key read nothing else.
sub _local_rhs_may_read {
  my ($self, $names, $region) = @_;
  my $arity = Pl::PExpr::Config->new->known_no_of_params;
  for my $t (_local_rhs_running_tokens($region)) {
    my ($p, $n) = ($t->sprevious_sibling, $t->snext_sibling);
    my $after = $p && $p->isa('PPI::Token::Operator') ? $p->content : '';
    if ($t->isa('PPI::Token::Symbol')) {
      return 1 if $t->content =~ /^&/ && $after ne '\\';
    } elsif ($t->isa('PPI::Token::Operator') && $t->content eq '->') {
      return 1 if $n && ($n->isa('PPI::Structure::List') || $n->isa('PPI::Token::Word')
                         || $n->isa('PPI::Token::Symbol'));
    } elsif ($t->isa('PPI::Token::Regexp')) {
      return 1 if $names->{'$_'} && $after !~ /^[=!]~$/;
    } elsif ($t->isa('PPI::Token::Word')) {
      next if $n && $n->isa('PPI::Token::Operator') && $n->content =~ /^(?:=>|->)$/;
      next if !$p && !$n && $t->parent->parent && $t->parent->parent->isa('PPI::Structure::Subscript');
      my $w = $t->content;
      next if $w =~ /^(?:my|our|state|local|sub|return)$/;
      if ($w =~ /^(?:do|eval)$/) {
        return 1 if !($n && $n->isa('PPI::Structure::Block'));
        next;
      }
      if (exists $arity->{$w}) {
        next unless $names->{'$_'} || $names->{'@_'};
        my $spec = $arity->{$w};
        my ($default) = grep { $_ == -2 || $_ == -3 } ref $spec ? @$spec : ($spec);
        next if !defined $default || !$names->{ $default == -2 ? '$_' : '@_' };
        my $none = !$n || $n->isa('PPI::Token::Structure')
                || ($n->isa('PPI::Token::Operator') && $n->content !~ /^(?:\\|!|-|\+|~|<)$/)
                || ($n->isa('PPI::Structure::List') && !$n->schildren);
        return 1 if $none;
        next;
      }
      next if $self->_word_is_term($w, $t->top);
      next if Pl::PExpr::Config::is_statement_modifier_word($t);
      return 1;
    }
  }
  return 0;
}

# Does running these elements change something -- an assignment, `++` / `--`,
# a call or any other word that is not a hash key, a substitution?
sub _has_effect {
  my (@el) = @_;
  for my $t (_local_rhs_running_tokens(\@el)) {
    return 1 if $t->isa('PPI::Token::Operator')
             && $t->content =~ /^(?:\+\+|--|[-+*\/.x%&|^]?=|\*\*=|\/\/=|\|\|=|&&=|<<=|>>=)$/;
    return 1 if $t->isa('PPI::Token::Word') || $t->isa('PPI::Token::Regexp::Substitute')
             || ($t->isa('PPI::Token::Symbol') && $t->content =~ /^&/);
    return 1 if $t->isa('PPI::Token::Operator') && $t->content eq '->' && $t->snext_sibling
             && $t->snext_sibling->isa('PPI::Structure::List');
  }
  return 0;
}

# (#5796, #6706) Does the right side @$region of the `local` term's own plain
# assignment read what the term localizes --
# a variable of %$names, as a whole or as the same element -- outside an
# anonymous sub's body (a closure is made, not run)?  A constant-key element
# of the operand's aggregate under ANOTHER key is not the operand (`local
# $h{b} = local $h{c} = 1`).  An interpolating string naming the variable
# counts as a read.  Calls are not asked (a hoist never could see into them).
sub _local_rhs_reads_operand {
  my ($op, $names, $region) = @_;
  my $mine = @$op == 2 ? _const_elem_key($op->[0], $op->[1]) : undef;
  # by the LAST component: `$P::D` and package P's `$D` are one variable (one of
  # another package read as the same costs a temporary, never a wrong value)
  my $last = sub { $_[0] =~ s{^([\$\@%*]).*(?:::|')(?=\w)}{$1}sr };
  my %mine = map { $last->($_) => 1 } keys %$names;
  my @base = map { substr($_, 1) } keys %mine;
  for my $t (_local_rhs_running_tokens($region)) {
    if ($t->isa('PPI::Token::Symbol')) {
      next unless $mine{ $last->($t->symbol) };
      my $theirs = $mine && $t->content =~ /^\$/ ? _const_elem_key($t, $t->snext_sibling) : undef;
      return 1 unless $theirs && $theirs->[0] eq $mine->[0] && $theirs->[1] ne $mine->[1];
    } elsif ($t->isa('PPI::Token::Quote::Double') || $t->isa('PPI::Token::Quote::Interpolate')
             || $t->isa('PPI::Token::QuoteLike::Command') || $t->isa('PPI::Token::QuoteLike::Backtick')
             || $t->isa('PPI::Token::QuoteLike::Regexp') || $t->isa('PPI::Token::Regexp')
             || $t->isa('PPI::Token::HereDoc')) {
      my $text = $t->isa('PPI::Token::HereDoc') ? join('', $t->heredoc) : $t->content;
      return 1 if grep { $text =~ /[\$\@]\s*\{?\s*(?:\w+::)*\Q$_\E(?:(?<=\W)|\b)/ } @base;
    }
  }
  return 0;
}

# [AGGREGATE, KEY] when $sym (a `$` symbol) and $sub (its subscript) are an
# element with a CONSTANT key -- a bareword, a non-interpolating or sigil-free
# string, a non-negative integer index -- else undef.
sub _const_elem_key {
  my ($sym, $sub) = @_;
  return undef unless $sym && $sym->isa('PPI::Token::Symbol') && $sub
                   && $sub->isa('PPI::Structure::Subscript');
  my @k = $sub->schildren;
  return undef unless @k == 1 && $k[0]->isa('PPI::Statement::Expression');
  my @e = $k[0]->schildren;
  return undef unless @e == 1;
  my $e = $e[0];
  my $key = $e->isa('PPI::Token::Word') ? $e->content
          : ($e->isa('PPI::Token::Number') && $e->content =~ /^\d+$/) ? 0 + $e->content
          : ($e->isa('PPI::Token::Quote::Single') || $e->isa('PPI::Token::Quote::Literal')) ? $e->string
          : ($e->isa('PPI::Token::Quote::Double') && $e->content !~ /[\$\@\\]/) ? $e->string
          : undef;
  return defined $key ? [$sym->symbol, $sub->start->content . $key] : undef;
}

# A comma that separates the variables of a declaration's list (`my ($x, $y)
# = delete local @a[1, 2]`): it evaluates nothing (#5001).
sub _decl_list_comma {
  my ($t) = @_;
  my $e = $t->parent;
  my $list = $e && $e->parent;
  return 0 unless $e->isa('PPI::Statement::Expression') && $list && $list->isa('PPI::Structure::List');
  my $w = $list->sprevious_sibling;
  return ($w && $w->isa('PPI::Token::Word') && $w->content =~ /^(?:my|our|state)$/) ? 1 : 0;
}

# A token before the `local` term that the hoist may move the local above
# without changing what it observes: layout, structure, casts, a literal that
# reads no variable, a variable other than the operand's, and the operators
# that do no work of their own (`=` `->` `\` `,` `=>`).  WORDS are asked
# separately (_word_before_local).
sub _token_inert_before_local {
  my ($t, $names) = @_;
  return 1 if $t->isa('PPI::Token::Whitespace') || $t->isa('PPI::Token::Comment');
  return 1 if $t->isa('PPI::Token::Structure') || $t->isa('PPI::Token::Cast')
           || $t->isa('PPI::Token::Label');
  return 1 if $t->isa('PPI::Token::Number') || $t->isa('PPI::Token::Quote::Single')
           || $t->isa('PPI::Token::Quote::Literal') || $t->isa('PPI::Token::QuoteLike::Words');
  return 1 if ($t->isa('PPI::Token::Quote::Double') || $t->isa('PPI::Token::Quote::Interpolate'))
           && $t->content !~ /[\$\@]/;
  # a here-doc is a quote whose text is its BODY (#3512): the same rule
  return 1 if $t->isa('PPI::Token::HereDoc') && join('', $t->heredoc) !~ /[\$\@]/;
  return !$names->{ $t->symbol } if $t->isa('PPI::Token::Symbol');
  return 1 if $t->isa('PPI::Token::Operator') && $t->content =~ /^(?:=|->|\\|,|=>)$/;
  # a logical NOT applies to the value after the term is evaluated
  return 1 if $t->isa('PPI::Token::Operator') && $t->content =~ /^(?:!|not)$/;
  return 0;
}

# (#5330, s543l) A VALUE operator applies after BOTH its operands are
# evaluated, unconditionally, and evaluates nothing of its own: `1 + delete
# local $h{k}` -- the left operand's tokens are asked one by one.  Never a
# short-circuit / ternary / range (they decide whether the term runs), never
# an assignment operator (it reads its left side).
sub _value_operator {
  my ($t) = @_;
  return ($t->isa('PPI::Token::Operator')
          && $t->content =~ /^(?:[-+*\/%x.&|^]|\*\*|<<|>>|==|!=|<=>|<=|>=|<|>|eq|ne|lt|gt|le|ge|cmp)$/) ? 1 : 0;
}

# (#5330, s543l) A comma or `=>` NESTED in a parenthesised list or an
# anonymous constructor separates ELEMENTS: it evaluates nothing, and every
# element before the term is asked token by token (`my @v = (1, delete local
# $h{k})`, `($x, $y) = (delete local $h{b}, 5)`, `{ k => delete local $h{b}
# }`).  The statement's own top-level comma stays the void comma list's
# (_split_void_local_list) or a paren-less list operator's (the owner rule).
sub _nested_element_comma {
  my ($t) = @_;
  return 0 unless $t->isa('PPI::Token::Operator') && $t->content =~ /^(?:,|=>)$/;
  my $e = $t->parent or return 0;
  my $box = $e->parent or return 0;
  return ($box->isa('PPI::Structure::List') || $box->isa('PPI::Structure::Constructor')) ? 1 : 0;
}

# (#5330, s543l) `delete SYM{KEY}` / `delete SYM[KEY]` before a `delete
# local` term of the SAME aggregate whose key is statically DIFFERENT: the
# earlier delete cannot observe the term's element (`my @v = (delete local
# $h{a}, delete local $h{b})`, after the first term's hoist).  Returns the
# tokens of that delete (the word, the symbol, the subscript's) to pass, or ()
# -- only literal keys (a bareword, a quote without a sigil, a number) on both
# sides, so the answer is static.
sub _other_key_delete {
  my ($w, $op) = @_;
  return () unless $w->isa('PPI::Token::Word') && $w->content eq 'delete';
  my $s = $w->snext_sibling;
  my $sub = $s && $s->snext_sibling;
  return () unless $s && $s->isa('PPI::Token::Symbol') && $sub && $sub->isa('PPI::Structure::Subscript');
  return () unless @$op == 2 && $op->[0]->isa('PPI::Token::Symbol')
                && $op->[1]->isa('PPI::Structure::Subscript');
  return () unless $s->symbol eq $op->[0]->symbol
                && $sub->start->content eq $op->[1]->start->content;
  my ($k1, $k2) = (_static_key($sub), _static_key($op->[1]));
  return () unless defined $k1 && defined $k2 && $k1 ne $k2;
  my $n = $sub->snext_sibling;
  return () if $n && !($n->isa('PPI::Token::Operator') && $n->content =~ /^(?:,|=>)$/);
  return ($w, $s, $sub->tokens);
}

# The one literal key of a subscript (`{a}`, `{'a'}`, `{"a"}`, `[2]`), or undef.
sub _static_key {
  my ($sub) = @_;
  my @g = Pl::Stmt::subscript_key_groups($sub);
  return undef unless @g == 1 && @{ $g[0] } == 1;
  my $t = $g[0][0];
  return $t->content if $t->isa('PPI::Token::Word') || $t->isa('PPI::Token::Number');
  return $t->string if $t->isa('PPI::Token::Quote::Single') || $t->isa('PPI::Token::Quote::Literal');
  return $t->string if ($t->isa('PPI::Token::Quote::Double') || $t->isa('PPI::Token::Quote::Interpolate'))
                    && $t->content !~ /[\$\@\\]/;
  return undef;
}

# THE ONE QUESTION of #3363 (rule 11): what does a WORD that precedes the
# `local` term $l in its statement do?  'inert' -- not a call: a declarator,
# a compound keyword, a hash key, a class name before `->`; 'owner' -- a call
# whose ARGUMENTS hold $l, which perl runs AFTER the term (`f(local …)`,
# `print "a", local …`, `->m(local …)`); 'first' -- a call that runs BEFORE
# the term (`cfg()` in `cfg()->m(local …)`, `get` in `$o->get->m(…)`, a term
# word).  The hoist asks it of every word before the term; the void comma-list
# split asks its paren-less half, _word_takes_list (such an operator owns
# every comma after it).
sub _word_before_local {
  my ($self, $w, $l) = @_;
  return 'inert' if $w->content =~ /^(?:my|our|state|local|if|unless|elsif|while|until)$/;
  my ($p, $n) = ($w->sprevious_sibling, $w->snext_sibling);
  return 'inert' if $n && $n->isa('PPI::Token::Operator') && $n->content eq '=>';
  my $par = $w->parent;
  return 'inert' if !$p && !$n && $par->isa('PPI::Statement::Expression')
    && $par->parent && $par->parent->isa('PPI::Structure::Subscript');
  my $holds = sub { my $box = shift;
    for (my $a = $l->parent; $a; $a = $a->parent) { return 1 if $a == $box } 0 };
  if ($p && $p->isa('PPI::Token::Operator') && $p->content eq '->') {     # a method name
    return $n && $n->isa('PPI::Structure::List') && $holds->($n) ? 'owner' : 'first';
  }
  return 'inert' if $n && $n->isa('PPI::Token::Operator') && $n->content eq '->';  # a class
  return $holds->($n) ? 'owner' : 'first' if $n && $n->isa('PPI::Structure::List');
  return $holds->($par) ? 'owner' : 'first' if $self->_word_takes_list($w);
  return 'owner' if $n && $n == $l;                      # a named unary of the term
  return 'first';
}

# Is the word $w a call taking a PAREN-LESS argument list -- `print "a", …`,
# `return 1, …`, `push @l, …`, a declared `foo 1, …` -- which then owns every
# comma after it in its expression?  A named unary (one operand) and a term
# word (a constant, a zero-arity builtin) do not.
sub _word_takes_list {
  my ($self, $w) = @_;
  my $n = $w->snext_sibling or return 0;
  my $p = $w->sprevious_sibling;
  return 0 if $p && $p->isa('PPI::Token::Operator') && $p->content eq '->';
  return 0 if $w->content =~ /^(?:my|our|state|local|if|unless|elsif|while|until|for|foreach|sub|do|eval)$/;
  return 0 if $n->isa('PPI::Structure::List') || $n->isa('PPI::Token::Structure');
  return 0 if $n->isa('PPI::Token::Operator') && $n->content !~ /^(?:\\|!)$/;
  my $pe = $self->{_local_term_pexpr} ||= Pl::PExpr->new(
    environment => $self->environment, parser => $self->fallback_parser, analysis_only => 1);
  return 0 if $pe->is_named_unary($w->content, $w);
  return 0 if $self->_word_is_term($w->content, $w->top);
  return 1;
}

# The method INVOCANT before the call that owns the `local` term's argument
# list, when it runs calls: the statement's leading elements `INV -> NAME
# (… local …)` with NAME the last thing before any modifier, INV made of
# variables, words, lists, subscripts and `->` only (no assignment, no
# declarator) and holding at least one 'first' word.  () otherwise.
sub _local_invocant {
  my ($self, $l, $pre) = @_;
  my @k = @$pre;
  return () unless @k >= 4 && $k[-1]->isa('PPI::Structure::List')
                && $k[-2]->isa('PPI::Token::Word')
                && $k[-3]->isa('PPI::Token::Operator') && $k[-3]->content eq '->';
  return () unless $self->_word_before_local($k[-2], $l) eq 'owner';
  my @inv = @k[0 .. $#k - 3];
  for my $e (@inv) {
    return () if $e->isa('PPI::Token::Operator') && $e->content ne '->';
    return () if $e->isa('PPI::Token::Word') && $self->_word_before_local($e, $l) eq 'inert'
              && !($e->snext_sibling && $e->snext_sibling->content eq '->');
    return () unless $e->isa('PPI::Token::Symbol') || $e->isa('PPI::Token::Word')
                  || $e->isa('PPI::Token::Operator') || $e->isa('PPI::Structure::List')
                  || $e->isa('PPI::Structure::Subscript') || $e->isa('PPI::Token::Cast');
  }
  return () unless grep { $_->isa('PPI::Token::Word') && $self->_word_before_local($_, $l) eq 'first' }
                   map { $_->isa('PPI::Node') ? $_->tokens : ($_) } @inv;
  return @inv;
}

# [[NAME, LITERAL-TEXT] …] for a statement _split_literal_list_decls may
# rewrite, else undef.
sub _literal_list_decl_pairs {
  my ($stmt) = @_;
  my $parent = $stmt->parent or return undef;
  return undef unless $parent->isa('PPI::Structure::Block')
                   || $parent->isa('PPI::Document');
  my @k = $stmt->schildren;
  return undef unless @k == 5
    && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'my'
    && $k[1]->isa('PPI::Structure::List')
    && $k[2]->isa('PPI::Token::Operator') && $k[2]->content eq '='
    && $k[3]->isa('PPI::Structure::List')
    && $k[4]->isa('PPI::Token::Structure') && $k[4]->content eq ';';
  my @names = _comma_items($k[1]) or return undef;
  my @vals  = _comma_items($k[3]) or return undef;
  return undef unless @names == @vals;
  my %dup;
  for my $n (@names) {
    return undef unless $n->isa('PPI::Token::Symbol')
                     && $n->content =~ /^\$\w+$/ && !$dup{ $n->content }++;
  }
  for my $v (@vals) {
    next if $v->isa('PPI::Token::Number');
    next if $v->isa('PPI::Token::Quote::Single');
    next if $v->isa('PPI::Token::Quote::Double') && $v->content !~ /[\$\@\\]/;
    next if $v->isa('PPI::Token::Word') && $v->content eq 'undef';
    return undef;
  }
  # Asked LAST: the only test that walks the whole block (#6720).
  my @sib = $parent->schildren;
  return undef if $sib[-1] == $stmt;
  return [map { [$names[$_]->content, $vals[$_]->content] } 0 .. $#names];
}

# The comma-separated ITEMS of a parenthesised list, each exactly one token,
# or () when an item is anything else (an expression, a nested list).
sub _comma_items {
  my ($list) = @_;
  my @kids = $list->schildren;
  return () unless @kids == 1 && $kids[0]->isa('PPI::Statement::Expression');
  my @t = $kids[0]->schildren;
  my @items;
  for my $i (0 .. $#t) {
    if ($i % 2) {
      return () unless $t[$i]->isa('PPI::Token::Operator') && $t[$i]->content eq ',';
    } else {
      push @items, $t[$i];
    }
  }
  return () if @t % 2 == 0;    # a trailing comma
  return @items;
}

sub _normalize_tie_my {
  my ($self, $doc) = @_;
  my $changed = 0;
  for my $stmt (@{ $doc->find('PPI::Statement') || [] }) {
    next unless ref($stmt) eq 'PPI::Statement';   # plain statements only
    my @k = _strip_semi($stmt->schildren);
    next unless @k >= 3
      && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'tie'
      && $k[1]->isa('PPI::Token::Word') && $k[1]->content eq 'my'
      && $k[2]->isa('PPI::Token::Symbol') && $k[2]->content =~ /^\$\w+$/;
    my $sym = $k[2]->content;
    $k[0]->set_content('my');
    $k[1]->delete;
    $k[2]->set_content("$sym ; tie $sym");
    $changed++;
  }
  return $changed ? $self->_reparse_doc($doc) : $doc;
}

# PPI LEXER BUG (1.291, #268).  At the START of an expression — right after
# `(`, `[`, `{` or a `,` that opens a fresh Statement::Expression — an
# anonymous sub carrying an ATTRIBUTE is tokenized as a LABEL:
#
#     (sub :lvalue { 1 })       Label('sub :')  Word('lvalue')  Block
#     (sub :lvalue :method {})  Label('sub :')  Label('lvalue :') Word('method')
#     (sub :prototype($$) {})   Label('sub :')  Word('prototype') List('($$)')
#
# Mid-expression the SAME text tokenizes correctly (Word/Operator/Attribute),
# which is why `my $f = sub :lvalue {…}` parsed and `(sub :lvalue {…})` did
# not: the token run never reached the anon-sub handler, the expression fell
# through to "Missing case: [", and the whole statement was replaced by a
# PARSE ERROR comment — silently dropping code (op/sub_lval.t).
#
# Rewrite the mis-lexed run back into the plain `sub` Word the ordinary
# anon-sub path already consumes.  The attributes are DROPPED, exactly as the
# named-sub path and PExpr's sibling strip drop them (:lvalue/:method carry no
# CL meaning here; a :prototype on an ANON sub cannot be consulted by the
# caller-side parser, which keys on a declared name).  Registered upstream in
# docs/ppi-upstream-bugs.md §7.
# ── THE LOOP-CONTROL BOUNDARY (task #1022 half (a)) ─────────────────────────
# perl's UNLABELLED `last`/`next`/`redo` exits the innermost DYNAMICALLY
# enclosing loop, so a bare `last` in a sub called from a loop exits the
# CALLER's loop.  PCL lowers it to a LEXICAL CL exit, which is not that, and
# both failure modes are bad:
#
#   sub do_last { last }  for my $i (1..3) { $n++; do_last(); $n += 100 }
#     perl: n=1     PCL: n=303   -- the `last` did NOTHING, in silence
#   sub do_next { next }  while ($g++ < 3) { $n++; do_next(); $n += 100 }
#     perl: n=3     PCL: SBCL "attempt to GO to nonexistent tag: :next"
#
# The s329 rule-12 boundary ("an EFFECT-only missing case announces and
# continues") does NOT cover this, and the ruling says so (Fable, s470): it
# covers code that otherwise runs correctly, and an UNTAKEN loop exit changes
# the CALLER's control flow -- `while (1) { f() }` with `sub f { last }` never
# ends, a `for` over-runs, and every value computed after the call is wrong.
# So until the dynamic half (#1022 (b)) ships, such a statement DIES: a
# run-time, trappable, perl-shaped die at the exit's own site.
#
# The verdict rides the TOKEN (@PPI_ADHOC_KEYS) rather than the statement,
# because the same keyword reaches the emitter by several parse paths -- a
# Statement::Break, a statement modifier, the right side of an `or`.  ONE
# document walk here, ONE emission site in ExprToCL.
#
# WHAT COUNTS AS AN ENCLOSING LOOP -- PPI's own type names, every one of
# them probed against PPI 1.291 rather than read off the docs:
#   `for`       a C-style `for (INIT; COND; STEP)`
#   `foreach`   `for`/`foreach` over a list, labelled or not
#   `while`     `while` AND `until`
#   `continue`  a BARE BLOCK -- ALWAYS this type, labelled or not, first
#               statement or not; perl runs it as a loop-once loop, so a bare
#               `last` inside one is a legal exit
#   `label`     included for safety; the probed labelled forms all came back
#               as one of the above, and a wrong YES only declines to die
# An `if`/`unless` block is type `if` and is NOT one, nor is `try`.  Missing
# `for` here was a real bug caught by corpus-diff: perl-tests/my.t and time.t
# both put a `last` in a C-style for and would have DIED.
# `do BLOCK while (…)` is NOT a loop in perl either ("Can't \"last\" outside a
# loop block"), and PPI gives its block a plain Statement parent, so the walk
# passes through it -- which is the right answer.
my %LOOP_COMPOUND = map { $_ => 1 } qw(for foreach while continue label);

# A `for`/`foreach` STATEMENT MODIFIER is a loop for `last` too, and PPI puts
# no Compound around it -- the whole thing is one plain Statement, so the
# ancestry walk sees nothing.  That is not a corner: core Exporter.pm's
# `import` is written `($heavy = /\W/) and last foreach (@_);` precisely to
# avoid entering a block scope, and marking it would have made every `use`
# die.  Caught by the emission A/B, not by a probe.
#
# `while`/`until` modifiers are NOT in the set, and that is measured, not
# symmetry: perl answers `Can't "last" outside a loop block` for
# `$i++ and last while $i < 5` while the foreach modifier above exits
# normally -- the same rule that makes `do BLOCK while (…)` not a loop.
my %LOOP_MODIFIER = (for => 1, foreach => 1);

# A trailing `for`/`foreach` modifier on THIS statement.  Direct children only,
# so a `for` that is a hash key or lives inside a nested structure cannot fire;
# a wrong YES only declines to die, which is the safe direction.
sub _has_loop_modifier {
  my ($stmt) = @_;
  for my $c ($stmt->schildren) {
    return 1 if $c->isa('PPI::Token::Word') && $LOOP_MODIFIER{$c->content};
  }
  return 0;
}

sub _mark_dynamic_loop_exits {
  my ($doc) = @_;
  my $words = $doc->find(sub {
    $_[1]->isa('PPI::Token::Word')
      && $_[1]->content =~ /\A(?:last|next|redo)\z/ }) || [];
  for my $w (@$words) {
    delete $w->{_pcl_dyn_loop_exit};
    next unless _is_bare_loop_control($w);
    my ($in_loop, $sub_name) = _loop_scope_of($w);
    next if $in_loop;
    $w->{_pcl_dyn_loop_exit} = defined $sub_name ? $sub_name : '';
  }
  return _may_dyn_exit_set($doc);
}

# MAY-DYN-EXIT — the set of this unit's NAMED subs that can perform a dynamic
# loop exit (the #1162 licence, ruled by Fable in s470).  A loop is framed
# only when its body can REACH one of them, which is what keeps the frame off
# the 88 loops of `t/op/loopctl.t` (they all call `ok`/`is`/`cmp_ok`, which
# this unit does not declare) and off essentially every ordinary file.  The
# frame costs ~4.8 MB of SBCL COMPILE IR per `catch` — that is task #1162's
# measurement, and it is why the licence is a reachability question and not
# "does the body call anything".
#
# Seed: a sub whose block contains a MARKED exit token, or a STRING EVAL
# (#1244 (b) — its text is another unit and perl lets a `last` in it out).
# Step: a sub that names a sub already in the set.  All three readings are
# deliberately GENEROUS — a nested sub's site counts for its enclosing sub, and
# any mention of a declared name counts as a call — because being wrong that
# way costs one catch per loop entry, never a missing frame.
#
# WHAT IT CANNOT SEE, and this is the ruled residue: a dynamic exit reached
# from ANOTHER compilation unit (a `use`d module) meets no frame, so the site
# takes the perl-shaped `Can't "last" outside a loop block` die — LOUD, and
# `docs/not-supported.md` names it.
sub _may_dyn_exit_set {
  my ($doc) = @_;
  my %body;
  for my $s (@{ $doc->find('PPI::Statement::Sub') || [] }) {
    next if $s->can('forward') && $s->forward;
    my $name = $s->name;
    next unless defined $name && length $name;
    $name =~ s/.*:://;                       # the tables are keyed BARE (#413)
    my ($blk) = grep { $_->isa('PPI::Structure::Block') } $s->schildren;
    $body{$name} = $blk if $blk;
  }
  return {} unless %body;

  my (%set, %names);
  for my $n (keys %body) {
    my @w = @{ $body{$n}->find('PPI::Token::Word') || [] };
    $set{$n} = 1 if grep { defined $_->{_pcl_dyn_loop_exit}
                           || Pl::PExpr::TokenUtils::is_string_eval_word($_) } @w;
    $names{$n} = { map  { $_->content => 1 }
                   grep { exists $body{ $_->content } } @w };
  }
  my $changed = 1;
  while ($changed) {
    $changed = 0;
    for my $n (keys %body) {
      next if $set{$n};
      next unless grep { $set{$_} } keys %{ $names{$n} };
      $set{$n} = 1;
      $changed = 1;
    }
  }
  return \%set;
}

# Is this Word the loop-control KEYWORD, with no label?  A labelled exit
# already works (it lowers to the labelled catch/tagbody), and the negatives
# are the ordinary bareword ones: a method name, a hash key, a sub of that
# name being defined, a fat-comma left side.
sub _is_bare_loop_control {
  my ($w) = @_;
  my $prev = $w->sprevious_sibling;
  return 0 if $prev && $prev->isa('PPI::Token::Operator')
              && ($prev->content eq '->' || $prev->content eq '&');
  return 0 if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
  my $nx = $w->snext_sibling;
  return 0 if $nx && $nx->isa('PPI::Token::Operator')
              && ($nx->content eq '=>' || $nx->content eq '::');
  # A LABEL argument: the next word that is not a statement modifier.
  return 0 if $nx && $nx->isa('PPI::Token::Word')
              && !Pl::PExpr::Config::is_statement_modifier_word($nx);
  return 1;
}

# Walk out from the loop-control word.  Returns (IN_LOOP, SUB_NAME): IN_LOOP
# true when a lexically enclosing loop is reached first; otherwise SUB_NAME is
# the enclosing sub's name ('__ANON__' for a `sub {…}`) or undef at file level.
sub _loop_scope_of {
  my ($w) = @_;
  for (my $p = $w->parent; $p; $p = $p->parent) {
    # ORDER IS LOAD-BEARING: PPI::Statement::Sub and ::Compound are both
    # PPI::Statement, so the two specific arms must be asked first — with the
    # generic one on top, the sub boundary was never reached and `sub f
    # { last }` came back "file level, no loop" (it then took perl's own
    # outside-a-loop text instead of naming the sub).
    if ($p->isa('PPI::Statement::Sub')) {
      return (0, $p->name // '__ANON__');
    }
    if ($p->isa('PPI::Statement::Compound')) {
      my $t = $p->type // '';
      return (1, undef) if $LOOP_COMPOUND{$t};
      next;
    }
    if ($p->isa('PPI::Statement')) {
      return (1, undef) if _has_loop_modifier($p);
      next;
    }
    next unless $p->isa('PPI::Structure::Block');
    my $prev = $p->sprevious_sibling;
    $prev = $prev->sprevious_sibling
      if $prev && ($prev->isa('PPI::Token::Prototype')
                   || $prev->isa('PPI::Structure::Signature'));
    return (0, '__ANON__')
      if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
  }
  return (0, undef);
}

# PPI LEXER BUG (task #327): `for \my %e (@list) {…}` — the refaliasing
# foreach.  PPI only lexes `foreach [my] $scalar (LIST) BLOCK`; both the
# `\`-cast and a non-scalar loop variable break it, and the damage is not
# local — the Statement::Compound comes out holding ONLY the word `for`, with
# the rest of the construct AND EVERY FOLLOWING STATEMENT swallowed into one
# flat sibling.  So no tree edit can repair it: like #270, this runs on the RAW
# TOKEN STREAM (unaffected by the lexing) and reparses.
#
# The rewrite is a pure RE-SPELLING into the alias assignment the compiler
# already has (p-setf's \-cast place, task #325):
#
#     for \my %e (@list) { BODY }
#       ⇒  for my $__PCL_RA0 (@list) { \my %e = $__PCL_RA0; BODY }
#
# so there is no new foreach macro and no VarAnnotator work: %e is an ordinary
# block-level declaration, scoped to the body and fresh per iteration, which is
# exactly perl's scoping.  A PACKAGE loop variable needs no save/restore —
# probed on 5.40.3, perl does NOT restore an aliased package loop variable
# after the loop (`our $s; for \$::s (\"a",\"b") {} print $s` prints "b"), so
# the alias persisting IS the perl behaviour.
sub _repair_alias_foreach {
  my ($self, $doc) = @_;
  my ($n, $repaired) = (0, 0);
  for my $w (@{ $doc->find('PPI::Token::Word') || [] }) {
    next unless $w->content =~ /^for(?:each)?$/;
    my $cast = _next_sig_token($w);
    my $decl;
    # `for my \%e (…)` (the declared_refs spelling) is the same loop as
    # `for \my %e (…)`: the declarator may stand before the cast or after it.
    if ($cast && $cast->isa('PPI::Token::Word') && $cast->content =~ /^(?:my|our|state)$/) {
      $decl = $cast;
      $cast = _next_sig_token($decl);
    }
    next unless $cast && $cast->isa('PPI::Token::Cast') && $cast->content eq '\\';
    my $t = _next_sig_token($cast);
    if (!$decl && $t && $t->isa('PPI::Token::Word') && $t->content =~ /^(?:my|our|state)$/) {
      $decl = $t;
      $t = _next_sig_token($t);
    }
    next unless $t && $t->isa('PPI::Token::Symbol');
    my $var  = $t;
    my $open = _next_sig_token($var);
    next unless $open && $open->isa('PPI::Token::Structure') && $open->content eq '(';
    # The list and block structures ARE built (only the compound statement is
    # not), so the block's opening brace is reachable from the list's finish.
    my $list = $open->parent;
    next unless $list && $list->isa('PPI::Structure::List') && $list->finish;
    my $brace = _next_sig_token($list->finish);
    next unless $brace && $brace->isa('PPI::Token::Structure') && $brace->content eq '{';
    my $tmp  = '$__PCL_RA' . $n++;
    my $name = $var->content;
    my $dw   = $decl ? $decl->content : '';
    # `our` spells the cast INSIDE the declaration (`our \$T = …`); the other
    # declarators spell it outside (`\my %e = …`, `\state @a = …`).
    my $alias = $dw eq 'our' ? "our \\$name = $tmp;"
              : $dw          ? "\\$dw $name = $tmp;"
              :                "\\$name = $tmp;";
    $cast->set_content('my ');       # the trailing space matters: `for \%_ (…)`
    $decl->set_content('') if $decl; # has no whitespace of its own to reuse
    $var->set_content($tmp);
    $brace->set_content("{ $alias");
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# THE N-AT-A-TIME FOREACH (task #329): `for my ($q, $r) (LIST) {…}` — perl
# 5.36.  A DESUGAR, not a PPI repair (s543i): PPI 1.291 kept only `for my` in
# the compound and flattened the rest into a sibling, PCL's PPI builds the
# compound since group U (docs/ppi-upstream-bugs.md §10), and what is left is
# the lowering -- a re-spelling of the loop into constructs PCL already has.
#
# IT STAYS A DOCUMENT REWRITE + REPARSE (measured s543i), not a desugar inside
# _lower_foreach_stmt: (1) the setup declarations below scope to the END OF
# THE ENCLOSING BLOCK, and the binder, VarAnnotator (the loop index's raw
# verdict) and the file-scope declaration hoist (`p-defcell`) all read the
# document before any statement is lowered, so a lowering-time fragment would
# change the emission; (2) a here-doc body inside the loop is not in its
# token's content -- only the document serializer interleaves it -- so the
# loop's text cannot be re-parsed as a fragment (op/for-many.t: 46 loops).
#
# The re-spelling is a `while` loop over a list of REFERENCES, which is what
# makes the loop variables ALIAS the list elements the way perl's do:
#
#     for my ($q, $r) (@a) { BODY } continue { CONT }
#       ⇒  my @L = map \$_, (@a);               # one ref per ELEMENT
#          my @PD; push @L, \$PD[scalar @PD] while @L % 2;   # short last chunk
#          my $I = 0;
#          while ($I < @L) { \my $q = $L[$I]; \my $r = $L[$I+1]; BODY }
#          continue { CONT; $I += 2 }
#
# Every piece is a mechanism PCL already has: `map \$_, LIST` gives one
# write-through ref per element because map ALIASES $_ to each element (probed
# against perl for arrays, several arrays, a hash, literals and `reverse` — all
# six identical), and `\my $q = REF` is the refaliasing declaration from #325.
# NOT `\(LIST)`: that distributes over the list's TERMS, so `\(@Q, @A)` is two
# ARRAY refs (perl's own answer, probed) — right for `\(…)`, wrong here.
#
# `while`, not a C-style `for`: perl allows a `continue` block on this loop
# (op/for-many.t uses one together with redo/next) and a C-style for cannot
# carry one.  The three non-local exits then land where perl puts them —
# `next` runs the continue block and the step, `redo` runs neither, `last`
# leaves — because the step IS in the continue block.
#
# The PAD array gives the short final chunk its own writable slots, one per
# missing variable, which is perl's answer (`for my ($q,$r,$s) (@a)` with 7
# elements leaves $s undef on the last pass) — a single shared pad would make
# two loop variables the same variable.
sub _desugar_nary_foreach {
  my ($self, $doc) = @_;
  my ($n, $repaired) = (0, 0);
  for my $w (@{ $doc->find('PPI::Token::Word') || [] }) {
    next unless $w->content =~ /^for(?:each)?$/;
    my $my = _next_sig_token($w);
    next unless $my && $my->isa('PPI::Token::Word') && $my->content eq 'my';
    my $o1 = _next_sig_token($my);
    next unless $o1 && $o1->isa('PPI::Token::Structure') && $o1->content eq '(';
    my $vars = $o1->parent;
    next unless $vars && $vars->isa('PPI::Structure::List') && $vars->finish;
    my @names = map { $_->content } @{ $vars->find('PPI::Token::Symbol') || [] };
    # Scalars only — perl rejects every other spelling of this list, so a
    # non-scalar here is not this construct and must not be rewritten.
    next unless @names && !grep { !/^\$\w+$/ } @names;
    my $o2 = _next_sig_token($vars->finish);
    next unless $o2 && $o2->isa('PPI::Token::Structure') && $o2->content eq '(';
    my $list = $o2->parent;
    next unless $list && $list->isa('PPI::Structure::List') && $list->finish;
    my $brace = _next_sig_token($list->finish);
    next unless $brace && $brace->isa('PPI::Token::Structure') && $brace->content eq '{';
    my $block = $brace->parent;
    next unless $block && $block->isa('PPI::Structure::Block') && $block->finish;

    my $k = @names;
    my ($L, $PD, $I) = ("\@__PCL_FL$n", "\@__PCL_PD$n", "\$__PCL_FI$n");
    (my $Ls = $L) =~ s/^\@/\$/;
    my $setup = "my $L = map \\\$_, " . $list->content . "; my $PD; "
              . "push $L, \\$PD\[scalar $PD] while $L % $k; my $I = 0; ";
    # A label belongs to the LOOP, not to the setup statements in front of it.
    my $label = '';
    if (my $prev = _prev_sig_token($w)) {
      if ($prev->isa('PPI::Token::Label')) {
        $label = $prev->content . ' ';
        $prev->set_content('');
      }
    }
    $w->set_content($setup . $label . 'while ');
    $my->set_content('');
    $_->set_content('') for $vars->tokens;
    $_->set_content('') for $list->tokens;
    $o2->set_content("($I < $L)");
    $brace->set_content('{ ' . join('', map {
      "\\my $names[$_] = $Ls\[$I" . ($_ ? " + $_" : '') . "]; " } 0 .. $k - 1));
    # The step goes in the continue block so `next` reaches it; an existing
    # continue block keeps its own statements and gains the step after them,
    # which is the order perl runs them in.
    my $cont_w = _next_sig_token($block->finish);
    my $cont_b = $cont_w && $cont_w->isa('PPI::Token::Word')
              && $cont_w->content eq 'continue' ? $cont_w->snext_sibling : undef;
    if ($cont_b && $cont_b->isa('PPI::Structure::Block') && $cont_b->finish) {
      $cont_b->finish->set_content("; $I += $k; }");
    } else {
      $block->finish->set_content("} continue { $I += $k; }");
    }
    $n++;
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# A PUNCTUATION-named hash after a DECLARED TERM (task #550, docs/ppi-upstream-
# bugs.md §24; rewritten s527b).  PCL's PPI lexes `%?` `%.` `%~` `%=` … in term
# position as ONE Magic token (s527b, group D) and keeps `%` the modulo operator
# after every term end it can see -- a symbol, a `)` `]`, a subscript's `}`, a
# builtin without an operand (`time %.5e1`).  What it cannot see is a word that
# is a term only by DECLARATION: a constant or a `()`-prototyped sub.  perl reads
# `use constant N => 7; N %.5e1` as a modulo (probed 5.40.3: 2), and only PCL's
# prototype table knows N is a term -- the word-is-a-term family, which stays
# PCL's (docs/ppi-fix-at-source-s527.md §5.6).  So the Magic is split back into
# the operator and the character (`%.` -> `% .`), the same text rewrite in the
# other direction; `%-` `%+` `%!` and `%^` after such a word are the same shape.
#
# (A SECOND arm rewrote `% ^` in term position into the block spelling `%{^}`:
# PPI handed the punctuation hash `%^` over as two operators.  PCL's PPI reads
# it as ONE Magic since s543f, group BH (docs/ppi-upstream-bugs.md §74), and
# the arm -- 0 fires over the 2,053-file wide A/B list (s543d) -- is DELETED.)
sub _repair_punct_hash_name {
  my ($self, $doc) = @_;
  my $repaired = 0;
  for my $m (@{ $doc->find('PPI::Token::Magic') || [] }) {
    my ($c) = $m->content =~ /\A%([^\w\s{])\z/ or next;   # %X, X punctuation
    my $prev = _prev_sig_token($m);
    next unless $prev && $prev->isa('PPI::Token::Word')
             && $self->_word_is_declared_term($prev->content, $doc);
    $m->set_content("% $c");
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# PPI LEXER BUG (task #351, docs/ppi-upstream-bugs.md §11).  A bare `/PATTERN/`
# as the first argument of a PAREN-LESS call is tokenized as DIVISION:
#
#     ok /foo/, "desc";   =>  Word(ok) Operator(/) Word(foo) Operator(/) …
#
# so the statement is dropped whole, and with a modifier letter (`ok /foo/x`)
# it compiles to real division and dies at run time.
#
# THE USER-WORD HALF ONLY (s543f).  After a BUILTIN that takes an operand --
# `print /foo/`, `when /…/`, `1 while /…/g`, `sin /;/` -- PCL's PPI reads the
# whole match itself since group BE (§71: the `/` arm asks `_term_expected`),
# so this pass never sees one; it fires after a USER'S word (`ok`, `is`,
# `like`, imported or declared), where only a declaration says the word takes
# a list -- the prototype table's question, never PPI's.
#
# THE CONDITION IS PERL'S, and it is a NEGATIVE, which is what makes it safe:
# perl reads `/` after a bareword as division only when the word is a TERM (a
# constant, a `()`-prototyped sub, or a 0-ary builtin).  For anything else perl
# does not fall back to division — it is a SYNTAX ERROR (measured: `ok /foo/`
# with no `sub ok` above it, and with `ok` declared BELOW, are both syntax
# errors; `sub f {…} print f / 2` reads the `/` as a match; `sub g () {…}` and
# `use constant PI => 6` read it as division).  PCL assumes valid Perl input
# (principle 9), so "not a term" is exactly the right test.
#
# Measured over both populations (657 files, 28 `WORD /` sites): the shapes were
# `ok`, `while` and `when` (the last two are §71's now) — all repairs — plus one
# that must NOT be touched,
# `map { … } <op/*>`, where PPI derails a GLOB into `< Word / * >`.  Hence the
# `<` guard, which no amount of reading would have suggested.
#
# TO FIXPOINT, for the same reason `_repair_glob_pattern_cascade` is (s449),
# and found the same way — by a file with TWO of them (task #931).  The derail
# does not stop at the statement: PPI scans for the closing `/` and, having
# passed it, is back in term position, so the NEXT `/` starts a `Regexp::Match`
# that swallows every following statement up to the one after it.  In
#
#     ok /a+b?c+/, "one";
#     ok /a*b?c*/, "two";
#
# the second `ok` is not a Word token at all — it is text inside
# `Regexp::Match</, "one";\n ok /a>` — so a single pass repairs line 1, and
# line 2 is only a `WORD /` site AFTER that pass's reparse.  One pass therefore
# fixes the first of a run and drops the rest (t/re/pat.t:106 lost three
# statements to this, one of them a whole `$_ = …` reset).  Each iteration
# repairs at least one `/` or stops, and a file's `/` characters are finite;
# the round cap is a belt, not the argument.
sub _repair_word_match {
  my ($self, $doc) = @_;
  for my $round (1 .. 20) {
    my $pass = $self->_repair_word_match_pass($doc);
    last if !$pass;
    $doc = $pass;
  }
  return $doc;
}

sub _repair_word_match_pass {
  my ($self, $doc) = @_;
  my @tok = grep { $_->significant } $doc->tokens;
  my $repaired = 0;
  for my $i (1 .. $#tok) {
    my ($prev, $t) = @tok[$i - 1, $i];
    next unless $t->isa('PPI::Token::Operator') && $t->content eq '/';
    next unless $prev->isa('PPI::Token::Word');
    next if $i >= 2 && $tok[$i - 2]->isa('PPI::Token::Operator')
                    && $tok[$i - 2]->content eq '<';       # <op/*> glob run
    next if _is_method_name_word($prev);                # $o->w / $o->h: division
    # The slot right after print / printf / say (#5231): there a bareword
    # that no declaration makes a term is a FILEHANDLE, and after it perl
    # expects a term (toke.c: the indirect object right after a list
    # operator sets XTERM), so `print STDOUT /x/` prints a match.  The
    # lowering's ONE handle question decides it, never the ALL-CAPS guess
    # of _word_is_term, which reads STDOUT as a constant.
    my $pw = $i >= 2 ? $tok[$i - 2] : undef;
    my $print_slot = $pw && $pw->isa('PPI::Token::Word')
                  && $pw->content =~ /\A(?:print|printf|say)\z/;
    my $env = $print_slot ? $self->environment : undef;
    my $handle = $env && $env->print_slot_handle(
      $prev->content, sub { $self->_word_is_declared_term($prev->content, $doc) });
    next if !$handle && $self->_word_is_term($prev->content, $doc);
    # A match needs a closing delimiter; without one this is not the shape and
    # the statement is left to the ordinary error path to name.
    next unless _match_close_after(\@tok, $i);
    $t->set_content('m/');
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : undef;
}

# Does a closing `/` follow the mis-lexed one at $i?  Everything between them is
# PATTERN TEXT that PPI has lexed as perl, so the two things this scan must not
# be fooled by are exactly the two the pattern can contain (task #872):
#
#   * a `;` inside a `(?{ … ; … })` code block — PPI built a real Block for it,
#     so the `;` is a Structure token like any other.  Only a `;` at the
#     statement's OWN nesting depth ends the search.
#   * the closing `/` swallowed INTO a LONGER token.  Three spellings seen:
#     it stays a bare `Operator(/)`; it merges with what follows into another
#     operator (`\/` + `/g` gives `Cast(\) Operator(//)`); or, after a `(…)`
#     group, PPI is back in term position and reads it as the START of a match,
#     taking the rest of the FILE with it (`1 while /(a+b?)x/g;` ends in one
#     `Regexp::Match </g;\nprint …>`).  In every one the token BEGINS with the
#     delimiter, which is the whole test — this scan answers yes/no, never
#     WHERE, so a `/` that is pattern text rather than the true close is still
#     the right answer.
#
# Both left `1 while /…/g;` — the shape `t/re/pat.t` and `t/re/pat_advanced.t`
# use for a `(?{…})` counting loop — declining the repair and dropping whole.
sub _match_close_after {
  my ($tok, $i) = @_;
  # A FOURTH spelling of the swallowed close, and the only one where the
  # swallower is a token the derail ITSELF manufactured (task #940).  When the
  # pattern starts with a quote-like LETTER, PPI — already in term position
  # after reading the `/` as division — reads `q*…*` / `m*…*` and runs to the
  # next delimiter or to EOF, taking the closing `/` and the rest of the file
  # inside ONE token, so the scan below sees nothing.  Every quote-like letter
  # does it (q qq qw m s y tr, probed); `x` does not, because `x` is not one.
  # PERL'S OWN LEXER IS THE LICENCE, probed rather than assumed:
  # `sub w {8} print w / 2, " a/b\n";` is a SYNTAX ERROR in perl ("Unknown
  # regexp modifier \"/b\""), i.e. perl reads that `/` as a match too.
  # STRICTLY THE NEXT TOKEN, and that is not a tidiness rule — a scan of the
  # whole statement is WRONG and was measured so: `ok /bcd|xyz/, qq [… /…/];`
  # (t/re/pat.t:113) ends in a `qq` string that contains `/`, and a loose test
  # then repaired the CLOSING `/` too (`xyz` is a Word before it), producing
  # `m/bcd|xyzmmmm/` — one `m` per fixpoint round.
  return 1 if _manufactured_quote_close($tok->[$i + 1]);
  my $depth = 0;
  for my $j ($i + 1 .. $#$tok) {
    my $t = $tok->[$j];
    if ($t->isa('PPI::Token::Structure')) {
      my $c = $t->content;
      $depth++, next if $c =~ /^[({\[]\z/;
      $depth--, next if $c =~ /^[)}\]]\z/;
      last if $c eq ';' && $depth <= 0;
      next;
    }
    return 1 if ($t->isa('PPI::Token::Operator') || $t->isa('PPI::Token::Regexp'))
             && $t->content =~ m{\A/};
  }
  return 0;
}

# Is T the quote-like token the WORD-/ derail manufactured, with the closing
# `/` swallowed inside it?  Three conjuncts, all necessary: it is a quote-like
# token, it is spelled with an OPERATOR letter and a non-word delimiter (a bare
# `'…'`/`"…"` string cannot be what PPI read INSTEAD of the pattern), and it
# holds a `/` — the delimiter the token scan could not find.
sub _manufactured_quote_close {
  my ($t) = @_;
  return 0 unless defined $t
               && ($t->isa('PPI::Token::Quote') || $t->isa('PPI::Token::QuoteLike')
                || $t->isa('PPI::Token::Regexp'));
  my $c = $t->content;
  return 0 unless $c =~ /\A(?:qq|qw|tr|q|m|s|y)[^\w\s]/;
  return index($c, '/') >= 0 ? 1 : 0;
}


# A term-initial `~~` after a SUB NAME (task #370, docs/ppi-upstream-bugs.md
# §21).  `~~` is ONE token to PPI and the smart-match operator only where an
# OPERATOR may stand; where a TERM is expected it is two complements (`~~$y`,
# the "numify" idiom).  PCL's PPI decides that itself (s527a group E, s527b
# group J) everywhere it can know the position -- after an operator, a bracket,
# a core list operator, and not after any term end.  The one place it cannot is
# after a bare word naming a USER sub: `sub f {…} print f ~~$y` calls f(~~$y)
# in perl (probed 5.40.3: `f(3)`), and only PCL's prototype table knows f is a
# list operator rather than a term (the word-is-a-term family, which stays
# PCL's -- docs/ppi-fix-at-source-s527.md §5.6).  So this repair fires after a
# Word that is not a method name; everything else is PPI's.
sub _repair_term_initial_complement {
  my ($self, $doc) = @_;
  my $repaired = 0;
  for my $op (@{ $doc->find('PPI::Token::Operator') || [] }) {
    next unless $op->content eq '~~';
    my $prev = _prev_sig_token($op);
    next unless $prev && $prev->isa('PPI::Token::Word');
    next if _ends_term($prev);                  # a method name: smart match
    $op->set_content('~ ~');
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# PPI LEXER BUG (task #479, docs/ppi-upstream-bugs.md §14, the CASCADE half).
# §14 is the readline `<…>` read as `<` … `>` in term position, and PCL has
# lived with it since s404 because `Pl::PExpr::_fix_ppi_glob_after_block`
# rebuilds the token afterwards.  That workaround cannot reach ONE consequence,
# because the damage is not in the three tokens it repairs: with the `>` taken
# for an operator, the NEXT `/` is in term position too, so PPI reads it as a
# MATCH and swallows whatever follows —
#
#     my $so = $ok ? <$f> // "" : "";
#         => … Operator(?) Operator(<) Symbol($f) Operator(>)
#                          Regexp::Match(//) Quote::Double("") …
#     my $so = $ok ? <$f> / 2 : "";
#         => …           Operator(>) Regexp::Match(/ 2 : "";)      <- the REST
#
# By the time PExpr rebuilds `<$f>` the `//` is a Regexp token where an
# operator belongs, and the statement is DROPPED (#138).  It is our own
# harness's shape: `perl-tests/t/test.pl`'s runperl_and_capture, re-transpiled
# by every sweep file, was the first thing the #472 child-drop instrument found.
#
# The cascade cannot be undone token by token (`/ 2 : "";` is ONE token now),
# so this repair works at SOURCE level like _rewrite_state_prepass: it spells
# the diamond as the call perlop says it is — `<$f>` is `readline($f)` — and
# reparses, after which PPI tokenizes the whole statement correctly.  The two
# spellings are interchangeable in every context this can fire in (probed vs
# perl: scalar and list context, a bareword handle, an undef handle with `//`).
#
# THE CONDITION IS THE FAMILY'S NEGATIVE plus the cascade itself, which is what
# keeps it narrow: the `<` must be in TERM position (`_ends_term` says no —
# `$a < $b > /x/` keeps its comparisons), the body must be exactly what perlop
# calls a readline (empty is left out: `<>` is ARGV magic, and PExpr's rebuild
# skips it too), and the token after the `>` must be the Regexp the mis-lex
# created.  Nothing else in the document is touched, so a shape PPI got right
# cannot be disturbed — measured: ZERO sites in all four populations, which is
# why `Pl/t/readline-ternary-01.t` is the guard.
sub _repair_readline_cascade {
  my ($self, $doc) = @_;
  my @tok = grep { $_->significant } $doc->tokens;
  my $repaired = 0;
  for my $i (2 .. $#tok - 1) {
    my ($lt, $body, $gt, $nx) = @tok[$i - 2, $i - 1, $i, $i + 1];
    next unless $gt->isa('PPI::Token::Operator')  && $gt->content eq '>';
    next unless $lt->isa('PPI::Token::Operator')  && $lt->content eq '<';
    next unless $nx->isa('PPI::Token::Regexp')    && $nx->content =~ m{\A/};
    my $name = $body->content;
    next unless ($body->isa('PPI::Token::Symbol')
                 && $name =~ /\A\$(?:[^\W\d]\w*::)*[^\W\d]\w*\z/)   # <$fh>
              || ($body->isa('PPI::Token::Word')
                 && $name =~ /\A[^\W\d]\w*(?:::[^\W\d]\w*)*\z/);    # <FH>
    next if _ends_term(_prev_sig_token($lt));
    $lt->set_content('readline(');
    $gt->set_content(')');
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# PPI LEXER BUG (task #563, docs/ppi-upstream-bugs.md §14c) — the same §14
# cascade one step further out, and the worst member of the family.
# `_repair_readline_cascade` above repairs the case where the `>` SURVIVED as
# an operator and only the token after it was mis-lexed.  When the body is a
# GLOB PATTERN rather than a readline body, the `/` inside the pattern itself
# starts the match, so the `>` is swallowed too:
#
#     my @f = sort <./nope-*-xyz>;
#         => Word(sort) Operator(<) Operator(.) Regexp::Match(/nope-*-xyz>;)
#
# and the Regexp keeps eating until it finds a closing `/` — which is usually
# LINES away, so this one drop takes whole statements, sometimes the rest of
# the file, with it (measured: `sort <./a-*>; print "y"; print "z";` is FOUR
# tokens, the last of them a Regexp holding both prints).
# `Pl::PExpr::_fix_ppi_glob_after_block` cannot reach it, because its rebuild
# needs the `<` … `>` run to still be a run.
#
# WHY A TERM-POSITION `<` MAY BE REWRITTEN AT ALL: perl does exactly the same
# thing.  Probed 5.40.3 — `sub foo { 3 } if (foo < 5) { $s =~ s/a/->b/ }` is a
# SYNTAX ERROR ("Bareword found where operator expected … near `< 5) { $s =~
# s/a/->b`"), i.e. perl also reads the `<` as a diamond and scans to the first
# `>`.  So under principle 9 (valid Perl input) a `<` where a term is expected
# IS a diamond, and the only question is where it ends: perl says the first
# `>`, and so does this repair.  The one reading that is NOT a diamond is a `<`
# after a bareword perl already knows is a TERM (`use constant N => 5; N < 9`,
# or a zero-arity builtin like `time`), which is why the same predicate
# `_repair_word_x_call` uses guards this — the ALL-CAPS-free half, because an
# ALL-CAPS word before a diamond is a FILEHANDLE (`print STDERR <./a-*>`).
#
# THE DERAIL PROOF is that the first `>` is found INSIDE a Regexp token: when
# the `>` is still an Operator the run was not derailed and the existing rebuild
# handles it (`<./x/*>` and `<op/*.t>` both transpile correctly today and are
# left alone here).  The rewrite is perlop's own equivalence — `<PATTERN>` is
# `glob("PATTERN")`, the contents being subject to double-quote interpolation in
# both spellings, so the only character that needs escaping is `"` — and it goes
# through `_reparse_doc` like the other source-level repairs, after which PPI
# tokenizes the whole region correctly.
sub _repair_glob_pattern_cascade {
  my ($self, $doc) = @_;
  # TO FIXPOINT, because one derail HIDES the next (s449 review fix): the first
  # glob's runaway Regexp swallows everything to the next `/` — which, in a file
  # with two glob statements, is the SECOND glob's own pattern, so that `<` is
  # not an Operator token until the first repair's reparse frees it.  A single
  # pass fixed glob one and left glob two to drop (measured: two `sort <./x-*>`
  # statements with no other `/` between them).  Each iteration repairs at
  # least one `<` or stops, and the `<` characters in a file are finite; the
  # count bound is a belt, not the argument.
  for my $round (1 .. 20) {
    my $pass = $self->_repair_glob_pattern_cascade_pass($doc);
    last if !$pass;
    $doc = $pass;
  }
  return $doc;
}

sub _repair_glob_pattern_cascade_pass {
  my ($self, $doc) = @_;
  my $repaired = 0;
  for my $lt (@{ $doc->find('PPI::Token::Operator') || [] }) {
    next if $lt->content ne '<';
    my $prev = _prev_sig_token($lt);
    next if _ends_term($prev);
    next if $prev && $prev->isa('PPI::Token::Word')
                  && $self->_word_is_declared_term($prev->content, $doc);
    my ($pat, $close, @blank) = ('', undef);
    for (my $t = $lt->next_token; $t; $t = $t->next_token) {
      my $c = $t->content;
      $c = '' if !defined $c;
      my $k = index($c, '>');
      if ($k >= 0) { $close = $t; $pat .= substr($c, 0, $k); last }
      $pat .= $c;
      push @blank, $t;
    }
    # Derailed, and bounded: the closing `>` is inside the Regexp the mis-lex
    # created (a `/` in the pattern started it — when the `>` survived as an
    # operator the run was NOT derailed and PExpr's rebuild owns it), and the
    # pattern is ONE CONTIGUOUS WORD.  The contiguity is the belt to
    # `_ends_term`'s braces: perl's own glob patterns are written that way, and
    # the shapes a wrong "term position" could otherwise reach — `$#a < 3 && $s
    # =~ /a>b/` was the breaking case — all have spaces in them.
    # The Regexp need not start with the `/`: a `-DIGIT` in the path makes the
    # `/` after it a division and a following `y/` (or `s/`, `tr/`, `m/`) the
    # quote-like that swallows the `>` (#4100: `foo </tmp/x-1/y/*.pl>` after a
    # USER sub -- after a builtin PCL's PPI lexes the glob itself, §14d).
    next unless $close && $close->isa('PPI::Token::Regexp')
             && $close->content =~ m{\A(?:/|(?:y|tr|s|m)\W)};
    next if $pat eq '' || $pat =~ /[\s<]/;
    (my $esc = $pat) =~ s/"/\\"/g;
    $lt->set_content('glob("' . $esc . '")');
    $_->set_content('') for @blank;
    $close->set_content(substr($close->content, index($close->content, '>') + 1));
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : undef;
}

# PPI LEXER BUG (task #361, docs/ppi-upstream-bugs.md §19).  `x` is both an
# operator and a legal sub name, and PPI decides which by looking at the token
# before it — a Word counts as a complete term, so:
#
#     sub x { "PKG" }  print x(), "|\n";
#         => Word(print) Operator(x) Structure(() …      WRONG
#
# and the statement compiles to `(print $_) x ()` — the print of $_ repeated
# zero times.  It prints NOTHING and announces nothing: silent wrong, rc 0.
# perl reads it as the call (measured: "PKG|"), because `print` is a list
# operator and cannot be the left operand of `x`.
#
# SAME CONDITION AS _repair_word_match, and the same reason it is safe: the
# previous Word must not be a TERM.  `print FOO x 3` (a constant), `print "-" x
# 5`, `print $s x 3` and `print g() x 3` all keep the operator reading, because
# the token before `x` is a term in each.  `x` is the only member of this
# family that is legal perl at all — every other operator-shaped name (eq, lt,
# cmp, and, …) is a compile error as a sub name, and `not` is a named unary
# that PPI already gets right (both probed s406).
#
# The repair is perl's own disambiguator: a unary `+` in front of the call,
# which is a documented no-op and makes PPI lex the word as a word.  PCL
# already emits `+x()` as a plain call, so the fix costs no emission shape.
#
# (A SECOND arm repaired the `x` that STARTS a statement after a sub
# definition's `}` -- `sub x { 1 } x`, §19b.  PCL's PPI lexes that `x` as a
# Word since s536j (group AW, §63: after the `}` of a block that ends a
# statement perl does not expect an operator), and the arm, instrumented to
# die, never fired over the wide A/B population and the gate: DELETED.)
sub _repair_word_x_call {
  my ($self, $doc) = @_;
  my @tok = grep { $_->significant } $doc->tokens;
  my $repaired = 0;
  for my $i (1 .. $#tok) {
    my ($prev, $t) = @tok[$i - 1, $i];
    next unless $t->isa('PPI::Token::Operator') && $t->content eq 'x';
    next unless $prev->isa('PPI::Token::Word');
    # A METHOD NAME is a term (`$o->name x 3` repeats the method's value; it
    # was mis-repaired into `$o->name + x(3)` — s407 review, a regression of
    # this repair), and the repair only makes sense at all when this document
    # DECLARES a sub named `x`: without one, valid perl cannot be calling it.
    next if _is_method_name_word($prev);
    next unless $self->_document_declares_sub('x', $doc);
    # DECLARED terms only: an ALL-CAPS word that this document does not declare
    # as a constant is a FILEHANDLE here (`print STDOUT x(), …`), and a handle
    # is not an operand, so perl reads the `x` as the call.  A declared
    # constant (`use constant FOO => "-"; print FOO x 3`) keeps the operator.
    next if $self->_word_is_declared_term($prev->content, $doc);
    $t->set_content('+x');
    $repaired = 1;
  }
  return $repaired ? $self->_reparse_doc($doc) : $doc;
}

# Is this bareword a TERM — the half of perl's rule that keeps `time / 60` and
# `PI / 2` division?  Three sources, in the order they are cheap:
#   * the 0-ary builtins (time, times, wantarray, __PACKAGE__, …);
#   * a constant or `()`-prototyped sub DECLARED IN THIS DOCUMENT — perl learns
#     both at compile time, and so can we, from the raw tokens;
#   * the ALL-CAPS convention, which is what the compiler already assumes for a
#     constant it cannot place (the call guess of PExpr::_all_caps_guess_here).  An
#     imported constant (`use POSIX qw(DBL_MAX); DBL_MAX / 2`) is invisible to
#     a token scan, and this is the cheap way not to break it.  Unicode-aware
#     (#820): under `use utf8` a mis-lexed `Ạ / 2` is a whole DROPPED
#     statement, which is strictly worse than a division that was meant to be
#     a match — the same trade the ASCII arm already makes.
sub _word_is_term {
  my ($self, $name, $doc) = @_;
  return 1 if Pl::Environment::all_caps_shape($name);
  return $self->_word_is_declared_term($name, $doc);
}

# The same question WITHOUT the ALL-CAPS guess, for the callers where an
# ALL-CAPS bareword is more likely a FILEHANDLE than a constant.  `print FOO x
# 3` needs the guess (FOO is a constant if it is anything); `print STDOUT x()`
# needs its absence, because a handle is not an operand and perl reads the `x`
# as a call.  Splitting the predicate keeps ONE copy of each half.
sub _word_is_declared_term {
  my ($self, $name, $doc) = @_;
  my $zero = $self->_zero_arity_builtins;
  return 1 if $zero->{$name};
  my $terms = $self->_doc_term_words($doc);
  return 1 if $terms->{$name};
  # An IMPORTED term — `use Math::Trig; pi / 2` — is in no token of this
  # document at all: its empty prototype crossed the `use` into the shared
  # Environment (#365), which is why the pre-merge now runs before the repairs
  # that ask this question (#484).  ONE reading of that record shape
  # (Pl::Environment::proto_is_zero_arg), the same one PExpr::_is_zero_arg_func
  # uses to decide the bareword is a term — the two must never disagree.
  my $env = $self->environment or return 0;
  return 0 unless $env->has_prototype($name);
  return $env->proto_is_zero_arg($env->get_prototype($name)) ? 1 : 0;
}

# The two per-document name sets ONE token walk produces (_scan_document_terms):
# the words this document makes a TERM, and the subs it DECLARES by any `sub
# NAME` — cached together, because a second scan for the second answer is how
# the two drift apart.
sub _doc_term_words {
  my ($self, $doc) = @_;
  $self->_scan_terms_and_subs($doc) unless $self->{_doc_term_words};
  return $self->{_doc_term_words};
}

# Does this document declare `sub NAME` at all (any prototype, or none)?  The
# question the `x` repair must ask before it turns `WORD x` into a CALL: perl
# reads `x` after a list operator as a term start — a call to sub x — and valid
# perl can only mean that when a sub named x exists.  With no `sub x` in the
# document (an imported one is invisible; accepted), `WORD x N` is the
# repetition operator whatever WORD is, and the repair must not fire — it turned
# `$o->name x 3` into `$o->name + x(3)` (s407 review).
sub _document_declares_sub {
  my ($self, $name, $doc) = @_;
  $self->_scan_terms_and_subs($doc) unless $self->{_doc_sub_words};
  return $self->{_doc_sub_words}{$name} ? 1 : 0;
}

sub _scan_terms_and_subs {
  my ($self, $doc) = @_;
  my ($terms, $subs) = _scan_document_terms($doc);
  $self->{_doc_term_words} = $terms;
  $self->{_doc_sub_words}  = $subs;
  return;
}

# A Word that is a METHOD NAME — the significant token before it is `->` — is a
# TERM in perl's operator-vs-term state (`$o->w / $o->h`, `$o->name x 3`,
# `$o->w*w()`), and none of the three repairs may read the operator after it as
# anything else.  Found in the s407 review: two of the repairs (#351, #361)
# regressed exactly these shapes, and #354's _ends_term never knew the third.
sub _is_method_name_word {
  my ($t) = @_;
  return 0 unless $t && $t->isa('PPI::Token::Word');
  my $prev = _prev_sig_token($t);
  return ($prev && $prev->isa('PPI::Token::Operator') && $prev->content eq '->') ? 1 : 0;
}

sub _zero_arity_builtins {
  my ($self) = @_;
  return $self->{_zero_arity} ||= do {
    # The builtins that take NO operand are a CLASS (s543ag): perl's FUNC0
    # keywords, the class table's (Pl::PExpr::Config::keyword_class) -- after
    # one of them toke.c expects an OPERATOR, so a `/` is division.  Never a
    # second list of builtin names here, and not the arity table either.
    +{ map { $_ => 1 }
       grep { (Pl::PExpr::Config::keyword_class($_) // '') eq 'FUNC0' }
       keys %Pl::PExpr::Config::KEYWORD_TOKE };
  };
}

# Names this DOCUMENT makes a term: `use constant NAME =>`, the hash form
# `use constant { A => …, B => … }`, and `sub NAME ()` (the empty prototype IS
# what makes perl read the next `/` as division — measured).  Returns that set
# AND the set of every `sub NAME` the document declares, from the one walk.
sub _scan_document_terms {
  my ($doc) = @_;
  my (%term, %sub);
  my @tok = grep { $_->significant } $doc->tokens;
  for my $i (0 .. $#tok) {
    my $t = $tok[$i];
    next unless $t->isa('PPI::Token::Word');
    if ($t->content eq 'constant' && $i > 0
        && $tok[$i - 1]->isa('PPI::Token::Word') && $tok[$i - 1]->content eq 'use') {
      for my $j ($i + 1 .. $#tok) {
        last if $tok[$j]->isa('PPI::Token::Structure') && $tok[$j]->content eq ';';
        # the one NAME reading of a constant (a bare word or a quoted
        # identifier, #5703), asked of the token before each `=>`
        my $name = Pl::Parser::_use_constant_name($tok[$j]);
        $term{$name} = 1
          if defined $name
          && $tok[$j + 1] && $tok[$j + 1]->isa('PPI::Token::Operator')
          && $tok[$j + 1]->content eq '=>';
      }
    }
    elsif ($t->content eq 'sub' && $tok[$i + 1]
           && $tok[$i + 1]->isa('PPI::Token::Word')) {
      # `sub NAME` / `my sub NAME` / `sub NAME ($$)`: a declared sub of any
      # arity (the `x` repair asks this); with an EMPTY prototype it is also a
      # term (the `/` repair asks that).
      $sub{ $tok[$i + 1]->content } = 1;
      $term{ $tok[$i + 1]->content } = 1
        if $tok[$i + 2] && $tok[$i + 2]->isa('PPI::Token::Prototype')
        && $tok[$i + 2]->prototype =~ /^\s*\z/;
    }
  }
  return (\%term, \%sub);
}

# Does this token END A TERM?  That is perl's own operator-vs-term state, and
# it is what decides both repairs below: after a term, `*` and `/` are
# ARITHMETIC; before one, they start a glob or a match.
#
# `}` is deliberately ambiguous and is only counted when it closes a SUBSCRIPT:
# `$h{x}*foo()` is multiplication, but `sub f {…} *bar = \&f;` is a real glob,
# and the tree is what tells them apart (measured, both spellings).
sub _ends_term {
  my ($t) = @_;
  return 0 unless $t;
  return 1 if _is_method_name_word($t);              # $o->w*w(): multiplication
  return 1 if $t->isa('PPI::Token::Symbol')          # $x @a %h *glob, and Magic
           # `$#a` is a VALUE and is NOT a Symbol to PPI — it has its own class,
           # which is how it fell out of this list (s449s, found by the #563
           # repair's breaking case: `$#a < 3 && $s =~ /a>b/` is valid perl, and
           # without this arm the `<` reads as a term-position diamond).  Every
           # caller asks the same question in the same direction, so the arm can
           # only stop a repair from firing on a term — `$#a*f()` (§12),
           # `$#a-name` (§25), `$#a ~~ @b` (§21) are all right for the same
           # reason.
           || $t->isa('PPI::Token::ArrayIndex')
           || $t->isa('PPI::Token::Number')
           || $t->isa('PPI::Token::Quote')           # '…' "…" q qq
           || $t->isa('PPI::Token::QuoteLike::Words')
           # A match, a substitution, a heredoc, `…`/qx… and <FH> all YIELD a
           # value, so what follows them is an operator (s415, found by the
           # drop census: without the Regexp arm, #370's repair read
           # `/X/ ~~ @a` as a term-initial `~~` and split perl's smart match
           # into two complements — a silent wrong in t/op/smartmatch.t).
           || $t->isa('PPI::Token::Regexp')
           || $t->isa('PPI::Token::HereDoc')
           || $t->isa('PPI::Token::QuoteLike::Backtick')
           || $t->isa('PPI::Token::QuoteLike::Command')
           || $t->isa('PPI::Token::QuoteLike::Readline');
  if ($t->isa('PPI::Token::Structure')) {
    return 1 if $t->content eq ')' || $t->content eq ']';
    return 1 if $t->content eq '}'
             && $t->parent && $t->parent->isa('PPI::Structure::Subscript');
    # A DEREF BLOCK yields a value too — `${$x}`, `@{$h}`, `%{$h}`, `*{$n}` —
    # and the gap was already known: the comment of `_repair_punct_glob_name`
    # (deleted s527b, PCL's PPI lexes those globs) named `@{$h} * (…)` as a site where "`_ends_term` wrongly says the
    # term has not ended because a deref block's `}` is not a subscript's", and works around
    # it with a whitelist.  PPI marks the difference itself: a deref block's
    # previous sibling is the Cast, a map/grep/sort block's is not — which is
    # what keeps `map { … } <op/*>` a diamond (s449s, found by the #563
    # repair's breaking case `${$x}<3&&$s=~/a>b/`).
    if ($t->content eq '}' && $t->parent && $t->parent->isa('PPI::Structure::Block')) {
      my $ps = $t->parent->previous_sibling;
      return 1 if $ps && $ps->isa('PPI::Token::Cast');
    }
  }
  # A POSTFIX `++`/`--` ends the term it steps (`$i++ while …`, `$n++*foo`);
  # the prefix spelling (`++$i`) opens one.  Which it is is the same question
  # one token back: postfix follows a term, prefix does not (s430, found by the
  # keyword-named lexical sub's operator-position classifier).
  return _ends_term(_prev_sig_token($t))
    if $t->isa('PPI::Token::Operator') && ($t->content eq '++' || $t->content eq '--');
  return 0;
}

# The previous significant token in DOCUMENT order — the raw stream twin of
# _next_sig_token.
sub _prev_sig_token {
  my ($t) = @_;
  while ($t = $t->previous_token) {
    return $t if $t->significant;
  }
  return undef;
}

# The next significant token in DOCUMENT order (structure starts and finishes
# included) — the raw stream, not the sibling chain.
sub _next_sig_token {
  my ($t) = @_;
  while ($t = $t->next_token) {
    return $t if $t->significant;
  }
  return undef;
}

# True for a `state` Word that heads a declaration (mirrors the classic
# pass's exclusions: `->state`, `state =>`, `sub state`, hash-key uses).
sub _state_declarator_word {
  my ($w) = @_;
  my $prev = $w->sprevious_sibling;
  return 0 if $prev && $prev->isa('PPI::Token::Operator')
           && $prev->content =~ /^(?:->|=>)$/;
  return 0 if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
  return 1;
}

# Shape normalizations so downstream passes see only `state $x [= INIT];`:
#   - attributes:  `state $a :shared = 3`  →  `state $a = 3`   (attr dropped —
#     single-threaded PCL has no shared semantics to honour)
#   - single-scalar list + compound assign:  `state ($t) //= 3;`
#       →  `state $t ; $t //= 3;`   (decl + per-call defaulting, perl's rule)
#   - trailing ++/--:  `state $z ++;`  →  `state $z ; $z ++;`
sub _state_normalize_decls {
  my ($self, $doc) = @_;
  my $changed = 0;
  for my $stmt (@{ $doc->find('PPI::Statement::Variable') || [] }) {
    my @k = _strip_semi($stmt->schildren);
    next unless @k >= 2 && $k[0]->isa('PPI::Token::Word')
             && $k[0]->content eq 'state' && _state_declarator_word($k[0]);
    # attribute strip: `: word` pairs directly after the declared symbol/list
    my $t = $k[1]->snext_sibling;
    while ($t && $t->isa('PPI::Token::Operator') && $t->content eq ':'
           && $t->snext_sibling && $t->snext_sibling->isa('PPI::Token::Word')) {
      my $attr = $t->snext_sibling;
      my $next = $attr->snext_sibling;
      $t->delete; $attr->delete;
      $t = $next; $changed++;
    }
    if ($k[1]->isa('PPI::Structure::List')) {
      # single scalar in parens?
      my @syms = @{ $k[1]->find('PPI::Token::Symbol') || [] };
      next unless @syms == 1 && $syms[0]->content =~ /^\$\w+$/
        && !grep { $_->isa('PPI::Token::Operator') && $_->content eq ',' }
            map { $_->tokens } $k[1];
      my $op = $k[1]->snext_sibling;
      # #140: the one `OP=` set — the hand-rolled regex here omitted
      # `&.= |.= ^.=`, so `state ($u) |.= "a"` was never normalized and
      # yielded undef instead of perl's "a".
      if ($op && $op->isa('PPI::Token::Operator')
          && Pl::PExpr::TokenUtils::is_compound_assign($op->content)) {
        $op->set_content('; ' . $syms[0]->content . ' ' . $op->content);
      }
      $k[1]->start->set_content('');
      $k[1]->finish->set_content('') if $k[1]->finish;
      $changed++;
    } elsif ($k[1]->isa('PPI::Token::Symbol') && @k >= 3
             && $k[2]->isa('PPI::Token::Operator')
             && $k[2]->content =~ /^(?:\+\+|--)$/) {
      $k[2]->set_content('; ' . $k[1]->content . ' ' . $k[2]->content);
      $changed++;
    }
  }
  return $changed;
}

# Route a state decl by ownership.  Returns:
#   { route => 'skip' }                      — signatured sub / sig default: v1 owns
#   { route => 'classic' }                   — _rename_state_vars' subset
#   { route => 'anon', cv_block, subword }   — nearest CV is an anon sub
#   { route => 'expr' }                      — rewrite with package cells
sub _state_route {
  my ($self, $w) = @_;
  my $stmt = $w->parent;
  my $stmt_shaped = $stmt && $stmt->isa('PPI::Statement::Variable')
    && do { my @k = _strip_semi($stmt->schildren); @k && $k[0] == $w }
    && $stmt->parent
    && ($stmt->parent->isa('PPI::Structure::Block')
        || $stmt->parent->isa('PPI::Document'));
  my $in_mgs = 0;
  for (my $n = $w->parent; $n && !$n->isa('PPI::Document'); $n = $n->parent) {
    return { route => 'skip' }
      if $n->isa('PPI::Structure::List') && $n->parent
      && $n->parent->isa('PPI::Statement::Sub');
    if ($n->isa('PPI::Structure::Block')) {
      my $p = $n->sprevious_sibling;
      $p = $p->sprevious_sibling
        while $p && ($p->isa('PPI::Token::Prototype')
                  || $p->isa('PPI::Token::Attribute')
                  || ($p->isa('PPI::Token::Operator') && $p->content eq ':'));
      if ($p && $p->isa('PPI::Token::Word')) {
        my $c = $p->content;
        return { route => 'anon', cv_block => $n, subword => $p } if $c eq 'sub';
        $in_mgs = 1 if $c =~ /^(?:map|grep|sort)$/;
      }
    }
    if ($n->isa('PPI::Statement::Sub') && !$n->isa('PPI::Statement::Scheduled')
        && $n->name) {
      # 'skip' = the sub definition is v1-owned (signature); a pure-prototype
      # sub lowers natively (#126), so its state decls route like any other --
      # and so does a signature sub _normalize_signature_subs will rewrite into
      # the classic spelling (#5507: then the classic state rename names the
      # variable for the nested named subs too).
      return { route => 'skip' }
        if defined $self->_proto_or_sig_str($n) && !$self->_is_pure_prototype($n)
        && !$self->_sig_classic_plan($n);
      return { route => ($stmt_shaped && !$in_mgs) ? 'classic' : 'expr' };
    }
  }
  return { route => 'expr' };
}

# Reasons the source rewrite of one state decl is unsafe; undef when safe.
# Unlike _shadow_rename_blocker: no string-eval refusal (the cell is a
# package global the eval could never have reached under v1 either), and
# sibling STATE re-decls of the name are tolerated — the caller processes
# decls in REVERSE document order, so an earlier decl's walk finds the later
# scope already renamed (perl's masking semantics fall out positionally).
sub _state_rw_blocker {
  my ($self, $root, $sym) = @_;
  my $old = $sym->content;
  (my $bare = $old) =~ s/^[\$\@\%]//;
  # NO `my`/`our`/`local` re-declaration refusal any more (s415, task #401).
  # It existed because a positional rename of every `$y` in $root would merge
  # two different variables, but the rename has been SHADOW-AWARE since
  # #254 B-ii and region-limited since #296-B2, and since 1c port 4 it renames
  # exactly the declaration's binding (_rename_binding): a nested
  # re-declaration's scope and a LATER declaration of the same name are other
  # bindings.  So the three orderings all come
  # out as perl reads them (probed s415: an unrelated `my $y` later in the
  # file, a `my $y` before the state decl, and an inner `my $y` inside a block
  # under it).  Keeping the refusal cost t/opbasic/concat.t its whole run
  # (248 rows) the moment `CORE::state` began normalising.
  return "brace-deref" if $root->content =~ /[\$\@\%]\{\s*\Q$bare\E\s*\}/;
  return undef;
}

# (s543h, #4821: `_state_eval_blocker` -- a state CONTAINER a later string
# eval may name refused the file -- is gone: the eval words that see a
# rewritten declaration carry its cell, scalar or container alike, per word
# (_state_eval_visibility); an anon sub's wrapper cells ride the alist.)

# The last token of the init expression that starts after `$sym = ` — the
# sibling run up to a `;`, a low-precedence / statement-modifier word, or the
# end of the enclosing node (PPI keeps statements flat, so nested structures
# are single siblings).  A top-level `,` ends the init only in EXPRESSION
# position (`foo(state $x = 5, $y)`); in a statement-shaped decl the commas
# belong to a paren-less list operator's arguments and are part of the init
# (`state $c = \substr $tintin, $x, 1;`).
sub _state_init_end {
  my ($self, $sym, $stmt_shaped) = @_;
  # Only statement-modifier WORDS are matched here; `or`/`and`/`xor`/`,`/`=>`
  # are PPI Operators and come from the one shared below-assignment table
  # (#138 — this scan used to list them as words, which never matched).  In a
  # statement-shaped decl a depth-0 comma ends the init only when it is not a
  # parenless list operator's argument separator; in expression position it
  # always does (`foo(state $x = 5, $y)`).
  my %stop = map { $_ => 1 } qw(if unless while until for foreach when);
  my @toks;
  my $t = $sym->snext_sibling;                 # the `=`
  $t = $t && $t->snext_sibling;                # first init token
  while ($t) {
    last if $t->isa('PPI::Token::Structure') && $t->content eq ';';
    last if $t->isa('PPI::Token::Word') && $stop{ $t->content };
    push @toks, $t;
    $t = $t->snext_sibling;
  }
  if (defined(my $lp = _lowprec_idx(\@toks, 0))) {
    splice(@toks, $lp)
      if !$stmt_shaped || _lowprec_split_safe(\@toks, 0, $lp);
  }
  die "Parser2 TODO: empty state initializer\n" unless @toks;
  return $toks[-1];
}

sub _state_rewrite_routes {
  my ($self, $doc) = @_;
  my @sites = $self->_state_rewrite_sites($doc);
  return 0 unless @sites;
  # The renames ask the binder for each declaration's uses (_rename_binding,
  # 1c port 4), and this prepass runs BEFORE the main build point: a binder of
  # THIS document answers, as written (the document is re-parsed right
  # after).  EVERY site is renamed before ANY declaration is rewritten -- the
  # rewrite inserts tokens the binder does not hold, inside an earlier site's
  # scope (rule 12, Binder::holds) -- in reverse document order, which keeps
  # the cell numbering.
  require Pl::Binder;
  local $self->{_binder} = Pl::Binder::build_for($self, $doc);
  my @cells = map { [ $self->_state_rename_site($_, $doc) ] } reverse @sites;
  $self->_state_eval_visibility($doc, [ reverse @sites ], \@cells);
  my %anon;
  $self->_state_rewrite_site($_, \%anon, shift @cells) for reverse @sites;
  for my $a (values %anon) {
    my $fin = $a->{block}->finish
      or die "Parser2 TODO: unterminated anon sub in state rewrite\n";
    $a->{subword}->set_content(
      'do { ' . join('', map { "my $_; " } @{ $a->{cells} }) . 'sub');
    $fin->set_content('} }');
  }
  return 1;
}

# The declarations the rewrite owns, in document order: [WORD, [SYMBOLS],
# ROUTE, LIST, CAST].  A container (`state @a [= LIST]`, `state %h`) takes the
# scalar's route (#314 F-F): the cell `@a__state__N` / `%h__state__N` with the
# SCALAR once-flag `$a__state__N__init`.  A LIST declaration (`state ($x, @y);`,
# legal without an initializer) is the rewrite's in a named sub too -- the
# classic pass reads one name.  CAST is the `\` of a REFALIASING declaration
# (`\state @a = [1..3]`, `\state($b) = \3`, #1579): the aliasing assignment is
# the once-guarded initializer.  A shape that is not plain names dies.
sub _state_rewrite_sites {
  my ($self, $doc) = @_;
  my @sites;
  for my $w (@{ $doc->find(sub { $_[1]->isa('PPI::Token::Word')
                 && $_[1]->content eq 'state' }) || [] }) {
    next unless _state_declarator_word($w);
    my $nx = $w->snext_sibling or next;
    my $list = $nx->isa('PPI::Structure::List') ? $nx : undef;
    next unless $list || $nx->isa('PPI::Token::Symbol');
    my $route = $self->_state_route($w);
    next if $route->{route} eq 'skip' || ($route->{route} eq 'classic' && !$list);
    my @syms = $list ? _state_list_syms($list) : ($nx);
    for my $sym (@syms) {
      die "Parser2 TODO: unsupported state declaration: " . $sym->content . "\n"
        unless $sym->content =~ /^[\$\@\%]\w+$/;
    }
    my $pv   = $w->sprevious_sibling;
    my $cast = $pv && $pv->isa('PPI::Token::Cast') && $pv->content eq '\\' ? $pv : undef;
    my $after = ($list // $nx)->snext_sibling;
    die "Parser2 TODO: unsupported state declaration: initialized list "
      . $list->content . "\n"
      if $list && !$cast && $after && $after->isa('PPI::Token::Operator')
      && $after->content eq '=';
    push @sites, [$w, \@syms, $route, $list, $cast];
  }
  return @sites;
}

# The names a `state (…)` list declares: its Symbols; `undef` and commas are
# the only other tokens it may hold.
sub _state_list_syms {
  my ($list) = @_;
  my @syms;
  for my $t (grep { $_->significant } $list->tokens) {
    next if $t == $list->start || ($list->finish && $t == $list->finish);
    if ($t->isa('PPI::Token::Symbol')) { push @syms, $t; next }
    next if ($t->isa('PPI::Token::Operator') && $t->content eq ',')
         || ($t->isa('PPI::Token::Word') && $t->content eq 'undef');
    die "Parser2 TODO: unsupported state declaration: " . $list->content . "\n";
  }
  die "Parser2 TODO: unsupported state declaration: " . $list->content . "\n" unless @syms;
  return @syms;
}

# ONE declaration site's names (see _rewrite_state_prepass): every name gets
# its cell, and exactly its binding's uses are renamed to it.  Returns the
# cells.
sub _state_rename_site {
  my ($self, $site, $doc) = @_;
  my ($w, $syms, $route) = @$site;
  my $root = _enclosing_block($w) // $doc;
  my @cells;
  for my $sym (@$syms) {
    if (my $why = $self->_state_rw_blocker($root, $sym)) {
      die "Parser2 TODO: state " . $sym->content . " rewrite ($why)\n";
    }
    my ($sig, $bare) = $sym->content =~ /^([\$\@\%])(\w+)$/;
    my $n    = $self->_state_disambig . $self->{_state_rename_counter}++;
    my $cell = "$sig${bare}__state__${n}";
    push @cells, $cell;
    _reg_rename($sym->content, $cell, ':state-cell');
    $self->_rename_binding($sym, $cell);
    $self->_state_qualify_foreign_uses($sym, $cell) if $route->{route} ne 'anon';
  }
  return @cells;
}

# Rewrite ONE declaration site whose names are renamed (_state_rename_site,
# @$cells): the declaration becomes the guarded initializer (or the bare
# cell), and an anon-sub owner collects the cells for its wrap.
sub _state_rewrite_site {
  my ($self, $site, $anon, $cells) = @_;
  my ($w, $syms, $route, $list, $cast) = @$site;
  my @cells = @$cells;
  # ONE once-flag per declaration, named after its first cell.
  (my $flag = $cells[0]) =~ s/^[\@\%]/\$/;
  $flag .= '__init';
  my $head = $list // $syms->[0];
  my $nx = $head->snext_sibling;
  my $has_init = $nx && $nx->isa('PPI::Token::Operator') && $nx->content eq '=';
  if ($has_init) {
    my $stmt = $w->parent;
    my $stmt_shaped = !$cast && $stmt && $stmt->isa('PPI::Statement::Variable')
      && do { my @sk = _strip_semi($stmt->schildren); @sk && $sk[0] == $w };
    my $end = $self->_state_init_end($head, $stmt_shaped);
    # A refaliasing declaration aliases inside the guard and is the reference
    # to its variable after it; the `\` moves inside.
    my $bs  = $cast ? '\\' : '';
    my $val = $bs . ($list ? '(' . join(', ', @cells) . ')' : $cells[0]);
    $cast->delete if $cast;
    $w->set_content("do { unless ($flag) { $bs");
    $end->insert_after(PPI::Token::Word->new(" ; $flag = 1 } $val }"));
  } else {
    $w->delete;
  }
  if ($route->{route} eq 'anon') {
    my $a = $anon->{ refaddr $route->{cv_block} } //=
      { subword => $route->{subword}, block => $route->{cv_block}, cells => [] };
    unshift @{ $a->{cells} }, @cells, ($has_init ? ($flag) : ());
  }
  return;
}

# #4541: an unwrapped state cell (`$x__state__N`, no `my`: the file CV or a
# named sub) is a global of the DECLARING package -- it is defined where the
# declaration sits -- while the CL reader homes a bare name in the package of
# the code that reads it.  So a use the binder places in ANOTHER package (a
# later `package NAME;` section, a `package NAME { }` block, an in-block
# `package` statement) is spelled qualified with the declaring package:
# `state $st = 1; package Foo; print $st` read `Foo::$st__state__0`, an empty
# variable.  Exactly the binding's uses (the binder built for this pass);
# Symbols and interpolated text -- a `${x}` brace never reaches here
# (_state_rw_blocker refuses it).
sub _state_qualify_foreign_uses {
  my ($self, $sym, $cell) = @_;
  my $bd = $self->{_binder}
    or die "PCL internal: the state prepass has no binder\n";
  my $b = $bd->decl_binding($sym)
    or die "PCL internal: the binder holds no declaration for state `$cell` at line "
         . ($sym->line_number // '?') . "\n";
  my $home = $b->{perl_package};
  die "PCL internal: state `$cell` has no declaring package\n" unless defined $home;
  (my $cbare = $cell) =~ s/^[\$\@\%]//;
  my $q   = "${home}::$cbare";
  my $fix = _interp_fixer($cell, $q);
  my %done;
  for my $r ($bd->uses_of($b)) {
    next if !defined $r->{pkg} || $r->{pkg} eq $home;
    my $t = $r->{tok};
    next if $done{ refaddr $t }++;
    # A container cell's uses keep their access sigil (`$a[0]`, `@h{…}`,
    # `$#a`): only the name is qualified (#314 F-F, the #4541 rule).
    if ($t->isa('PPI::Token::Symbol') || $t->isa('PPI::Token::ArrayIndex')) {
      (my $c = $t->content) =~ s/^(\$#|[\$\@\%])\Q$cbare\E\b/$1$q/ or next;
      $t->set_content($c);
    } else {
      _fix_interp_token($t, $fix);
    }
  }
  return;
}

# state in a NAMED sub (the common case): `state $x [= INIT];` at block level
# becomes a defvar'd package cell `$x__state__N` — one instance per named sub,
# which IS Perl's named-sub state semantics (named subs are single-instance).
# An initialized decl additionally gets a raw once-flag `$x__state__N__init`;
# the decl statement lowers to v1's exact guarded-init shape
# (`(unless FLAG (box-set CELL INIT) (setf FLAG t))` + the bare cell as the
# statement value).  Every post-decl use in the sub is token-renamed — the
# same machinery as the other rename families (_rename_binding: exactly the
# binding's uses), so the decl's own RHS still reads the OUTER variable
# (`state $x = $x`).
#
# Containers (`state @x [= LIST]`, `state %h [= LIST]`) take the same route:
# a _fresh_container defvar cell plus a guarded whole-assignment through the
# expression seam.
#
# The pass is AUTHORITATIVE for the segment: every declarator-shaped `state`
# token it sees is either renamed here, deliberately skipped (signatured
# named subs — v1 owns those definitions wholesale), or dies → v1.  Outside
# the subset:
#   - list state (`state ($x, $y)` — the initialized forms are invalid perl);
#   - the blocker set: a second my/state declaration of the name in the sub,
#     `${x}` brace-deref, string eval in the sub (the eval capture alist
#     finds lexicals BY SOURCE NAME — a renamed cell would be invisible to
#     eval'd code).
# Everything OUTSIDE the named-sub statement subset (anon subs, map/grep/sort
# blocks, file level, expression position) was already rewritten into plain
# Perl by _rewrite_state_prepass and never reaches this pass.
sub _rename_state_vars {
  my ($self, $seg) = @_;
  my @words;
  for my $top (@{ $seg->{stmts} }) {
    next unless ref $top && $top->isa('PPI::Node');
    push @words, @{ $top->find(sub {
      $_[1]->isa('PPI::Token::Word') && $_[1]->content eq 'state' }) || [] };
  }
  for my $w (@words) {
    # Non-declarator uses of the word (hash key `state =>`, method ->state,
    # `sub state`): same exclusions as the W2 eval walk.
    my $prev = $w->sprevious_sibling;
    next if $prev && $prev->isa('PPI::Token::Operator')
         && $prev->content =~ /^(?:->|=>)$/;
    next if $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'sub';
    my $nx = $w->snext_sibling;
    next unless $nx && ($nx->isa('PPI::Token::Symbol')
                     || $nx->isa('PPI::Structure::List'));
    # Signatured named sub (or a decl inside a signature default): v1 owns the
    # whole definition via _fallback_stmt — leave the tokens for its state
    # machinery (signatures.t t126/t127).
    my ($sanc, $insig) = ($w->parent, 0);
    while ($sanc && !$sanc->isa('PPI::Document')) {
      $insig = 1 if $sanc->isa('PPI::Structure::List') && $sanc->parent
                 && $sanc->parent->isa('PPI::Statement::Sub');
      last if $sanc->isa('PPI::Statement::Sub');
      $sanc = $sanc->parent;
    }
    next if $insig;
    # v1 owns SIGNATURED sub definitions, so their state decls are v1's
    # problem; a pure-prototype sub lowers natively (#126) — no exemption.
    next if $sanc && $sanc->isa('PPI::Statement::Sub')
         && !$sanc->isa('PPI::Statement::Scheduled') && $sanc->name
         && defined $self->_proto_or_sig_str($sanc)
         && !$self->_is_pure_prototype($sanc);
    my $stmt = $w->parent;
    die "Parser2 TODO: state outside a block-level declaration\n"
      unless $stmt && $stmt->isa('PPI::Statement::Variable')
          && $stmt->parent
          && ($stmt->parent->isa('PPI::Structure::Block')
              || $stmt->parent->isa('PPI::Document'));
    my ($anc, $sub) = ($stmt->parent, undef);
    while ($anc) {
      if ($anc->isa('PPI::Statement::Sub') && !$anc->isa('PPI::Statement::Scheduled')
          && $anc->name) { $sub = $anc; last }
      $anc = $anc->parent;
    }
    die "Parser2 TODO: state outside a named sub\n" unless $sub;
    my @k = _strip_semi($stmt->schildren);
    die "Parser2 TODO: unsupported state declaration shape: " . $stmt->content . "\n"
      unless @k >= 2 && $k[1]->isa('PPI::Token::Symbol')
          && $k[1]->content =~ /^[\$\@\%]\w+$/
          && (@k == 2
              || ($k[2]->isa('PPI::Token::Operator') && $k[2]->content eq '='));
    # A SCALAR decl at the TOP LEVEL of the sub's own block waives the
    # string-eval refusal (s418, #401): its cell joins eval-site capture
    # alists under the ORIGINAL name (_eval_state_captures) — registered when
    # the DECL STATEMENT lowers, so an eval lexically before the decl still
    # resolves the outer name as perl reads it, and scoped by _lower_sub's
    # save/restore, so the pair dies with the sub but stays visible to
    # nested subs and closures (perl's pad chain; op/sub.t's
    # `predeclared`/`inside_predeclared`).  The cell is a defvar'd box, so
    # eval reads AND writes reach it — the span-cell rule
    # (_eval_lexical_alist).  The capture NAMES are part of p-eval's cache
    # key and the cell rides the alist VALUE, so two subs eval'ing the same
    # text each see their own cell (#296-B1's key rule; probed).  A decl
    # nested in an inner block keeps the refusal: its region ends with that
    # block, which the sub-scoped map cannot express.
    my $eval_cap_ok = $k[1]->content =~ /^\$/ && $stmt->parent == $sub->block;
    # A scalar decl in an INNER block is invisible to a string eval OUTSIDE
    # that block — perl ends the name's scope with the block — so scanning the
    # whole sub for `eval EXPR` refuses shapes that cannot go wrong.  The
    # narrowing is only safe when the name occurs nowhere else in the sub,
    # because the rename walks forward from the symbol and does not itself
    # stop at the block's end (#1501, s473t4: op/coresubs.t's
    # `if (...) { state $classcount = 1; … }` cost the file all 1109 rows,
    # while its `eval $core_code` sits outside the `if` and can never name it).
    my $eval_root = ($k[1]->content =~ /^\$/ && !$eval_cap_ok
                     && $stmt->parent != $sub->block
                     && _symbol_confined_to($sub->block, $stmt->parent, $k[1]->content))
                  ? $stmt->parent : undef;
    my $why = $k[1]->content =~ /^\$/
      ? $self->_shadow_rename_blocker($sub->block, $k[1],
                                      ($eval_cap_ok ? 'eval_ok' : undef),
                                      'shadow_ok', $eval_root)
      : $self->_state_container_blocker($sub->block, $k[1]);
    die "Parser2 TODO: state " . $k[1]->content . " in named sub ($why)\n" if $why;
    my $orig = $k[1]->content;
    my $new = $k[1]->content . '__state__' . $self->_state_disambig
            . $self->{_state_rename_counter}++;
    $self->{_state_eval_capture_orig}{$new} = $orig if $eval_cap_ok;
    _reg_rename($orig, $new, ':state-cell');
    $self->_rename_binding($k[1], $new);
    $self->{_state_renamed}{$new} = @k > 2 ? 'init' : 'plain';
    # Both symbols are defvar'd via _captured_decls at lowering time; the
    # marker keeps _forward_global_decls from emitting a competing defvar
    # (its box-shaped default would load FIRST and leave the flag truthy).
    $self->{_file_lex_renamed}{$new} = 1;
    $self->{_file_lex_renamed}{ $new . '__init' } = 1;
  }
}

# True when SYM is one of the names DECLARED by a plain `my`/`state`
# statement — `my $err;`, `my ($vobj, $err);` — as opposed to a use of the
# name.  The initialiser after `=` is a real use (`my $x = $err;`), so the
# scan stops there.  `our` deliberately does not qualify: it creates the
# package global.
#
# Residual (unchanged in kind by this test): a global reachable only through a
# NON-interpolating string (`eval '$err = 1'`) is invisible to both this and
# the interpolation check beside it — the same hole the pass has always had.
sub _is_lexical_decl_name {
  my ($sym) = @_;
  # Climb to the nearest enclosing Statement::Variable — NOT merely the nearest
  # Statement: in `my ($vobj, $err);` the name sits in the Expression inside the
  # parens, so stopping at the first Statement finds that and misses the
  # declaration.  Climbing past a block into an unrelated outer declaration is
  # harmless: the name is then in that one's initialiser, which the scan below
  # rejects.
  my $st = $sym->parent;
  $st = $st->parent while $st && !$st->isa('PPI::Statement::Variable');
  return 0 unless $st;
  my @k = $st->schildren;
  return 0 unless @k && $k[0]->isa('PPI::Token::Word')
                     && $k[0]->content =~ /^(?:my|state)$/;
  # WHICH tokens the statement declares is _declarator_syms' question (rule
  # 11, the #593 fix's third copy): the old "every Symbol before the `=`" loop
  # called `$a` in `open(my $o, ">", $a)` a DECLARATION — PPI wraps that paren
  # list in a Statement::Variable with no `=` — so the rename walk left it
  # on the special `$a` while `my $a` became `$a__excl__0` (#2287's everyday
  # row: File-Compare-Copy wrote its file to "").
  return scalar grep { $_ == $sym } _declarator_syms($st);
}

# #296: a `my`/`state` declaring an EXCEPTION-partition name.
#
# Since the direction-D flip an ORDINARY global is a symbol macro over a cell,
# so `my $x` near one is a plain lexical `let` that shadows it.  An EXCEPTION
# name (Pl::GlobalPartition — $a/$b plus the runtime-owned set) is still a
# `defvar`, i.e. PROCLAIMED SPECIAL, so `(let (($a …)) …)` is a DYNAMIC
# rebinding: a closure made inside loses the value at scope exit, and a sub
# called from the scope sees it.  Measured on plain main:
#
#     sub mk { my $a = shift; return sub { $a } }
#     print mk("F")->(), mk("G")->();      # perl FG, PCL empty
#
# CL cannot lexically bind a proclaimed special, so no emission fixes this
# while the name stays `$a` — the declaration must get a different SYMBOL.
# And the partition must keep these names dynamic: the sort lowering binds the
# $a/$b pair (#287) and the runtime binds $_/@_/%ENV/… by name, so shrinking
# the partition instead would cost every sort CALL a p-local-cell (~41 ns,
# plan §2) and still leave `my %ENV` broken.
#
# THIS IS NOT THE POISONED-MY FAMILY (#291 deletes those three; this one
# stays).  There is no poison test and no analysis deciding WHETHER: the
# trigger is the NAME — one Pl::GlobalPartition call — and the only scope work
# is finding the declaration's own root, which perl states syntactically.
# Corpus census (perl-tests + lib + pack-impl, 133 files): 147 sites, every
# one `$a` or `$b`; 132 block-scoped, 12 file-level, 3 foreach loop variables.
#
# A blocked site is left untouched — exactly today's (broken) emission, never
# worse — because a partial rename would split one variable in two.
# True when an `our` under $root declares $canon (sigil-exact; _declarator_syms
# is THE reading of which tokens a declaration statement declares).
sub _scope_has_our {
  my ($root, $canon) = @_;
  for my $st (@{ $root->find(q(PPI::Statement::Variable)) || [] }) {
    my $kw = ($st->schildren)[0];
    next unless $kw && $kw->isa(q(PPI::Token::Word)) && $kw->content eq q(our);
    return 1 if grep { $_->symbol eq $canon } _declarator_syms($st);
  }
  return 0;
}

sub _rename_exception_mys {
  my ($self, $seg) = @_;
  for my $top (@{ $seg->{stmts} }) {
    next unless ref $top && $top->isa('PPI::Node');
    for my $d (_decl_syms_under($top, nested => 1, plain => 1)) {
      my ($w, $s) = @$d;
      my $qualified = $self->{_file_qual_global}{$s->content};
      next unless $qualified
               || Pl::GlobalPartition::is_exception_global($s->content);
      my $root = $self->_decl_scope($s) or next;
      # A FILE-level decl in a file whose string eval sits inside a NAMED SUB
      # is left to the capture/promotion machinery (task #296's second
      # reproducer: `my $a = "FILE"; sub g { eval '$a' }`).  A named sub is
      # HOISTED out of the file-level `let`, so the eval-site capture alist
      # cannot carry the lexical to it — only promotion to a package cell
      # reaches, and that pass finds the declaration by its PERL name in the
      # eval text.  Renaming first hides it and strands the decl in a let.
      # A file-level eval is not affected: the alist carries the name there
      # (do.t/qr.t emit `(cons "$a" $a__excl__0)`), so those keep the rename
      # — and a promoted cell is not a `let`, so this pass has nothing to fix
      # in the skipped case anyway.
      next if $root->isa('PPI::Document') && $self->{_str_eval_in_named_sub};
      # #3080: an `our` of the same name inside the scope re-binds the bare name
      # to the package variable for ITS block, which the rename walk does not
      # model (it would rename those uses to the lexical) -- such a decl is
      # left as before rather than renamed unsoundly.
      next if $qualified && _scope_has_our($root, $s->symbol);
      my $why = $s->content =~ /^\$/
        ? $self->_shadow_rename_blocker($root, $s, 'eval_ok', 'shadow_ok')
        : $self->_state_container_blocker($root, $s, 'eval_ok');
      next if $why;
      $self->_rename_binding($s,
        _reg_rename($s->content,
                    $s->content . q(__excl__) . $self->{_excl_rename_counter}++,
                    $qualified ? q(:qualified-global) : q(:exception-global)));
    }
  }
  return;
}

# #2870: register the eval SITE's visible prototypes (eval_protos, sent by the
# runtime's %p-eval-visible-protos) before any pass asks about a bareword.
# perl parses a string eval against the live stash, so these are in force from
# the text's FIRST statement: they carry no site (a site-less record answers at
# every position, ir-spec §5.2), and they are tagged from_module like a `use`
# merge's records, so a definition or a `use` inside the eval text replaces
# them -- the same registration path a module merge takes (rule 11).  An
# unqualified NAME is the eval package's sub (flat + per-package table); a
# QUALIFIED one is another package's, reached only by that spelling, so it goes
# in the per-package table alone (the merge's add_pkg_prototype rule).
# A built-in's NAME is not registered: displacing a built-in is the override
# registry's question (#2779, #2873), and a prototype alone would parse the
# call by the sub's prototype and then call the built-in.
sub _register_eval_protos {
  my $self = shift;
  my $env  = $self->environment;
  my $builtins = Pl::Environment::_builtin_prototypes();
  my $pkg  = $self->eval_pkg // 'main';
  for my $pair (@{ $self->eval_protos // [] }) {
    my ($name, $text) = $pair =~ /\A([^=]+)=(.*)\z/s
      or die "PCL: malformed eval prototype pair '$pair'\n";
    next if Pl::Parser::proto_text_has_named_params($text);
    my $rec = Pl::Parser::_imported_record(
      $self->fallback_parser->parse_prototype_or_signature("($text)"));
    if ($name =~ /\A(.+)::([^:]+)\z/) {
      my ($owner, $bare) = ($1, $2);
      $env->add_pkg_prototype($bare, $rec, $owner);
    } else {
      next if exists $builtins->{$name};
      $env->add_prototype($name, $rec, $pkg);
    }
  }
}

# #296-B1, the eval-mode HALF of the same fact.  A string eval compiled inside
# a scope that declared `my $a` must read THAT lexical, and perl says so:
#
#     { my $a = "IN"; print eval q{"[$a]"} }        # perl: [IN]
#     my $cmp = eval q{sub { $a <=> $b }};          # no `my $a` in scope:
#     sort $cmp @list;                              #   sort's dynamic $a
#
# The two cases differ ONLY in whether a `my $a` was in scope at the eval site
# — which is exactly what the capture alist records, so `eval_captures`
# membership IS the perl rule, not a heuristic (ruled s386,
# fable-answers-s385.md §2a; the progv/dynamic-extent shapes were OVERRULED
# there — they lose the capture the moment the eval returns, which case 2 of
# that table, an escaping closure, measures).
#
# The rewrite: rename the eval body's free `$a` to a fresh symbol that is NOT
# proclaimed special, and keep "$a" as the p-eval-thunk's LOOKUP name.  The
# thunk then binds a plain lexical to the captured container, which is the
# ordinary `$x__shadow__N` capture path — read, write, and #295's pad chain
# come with it.  With no alist key nothing is renamed and the special path is
# untouched, so a comparator eval'd outside a `my $a` scope still reads sort's
# dynamic binding.
#
# Skipped when the eval body DECLARES the name itself: a `my $a` inside the
# string is its own variable, and if _rename_exception_mys could not rename it
# (a blocker fired) the remaining `$a` tokens are that declaration's, not the
# caller's.  (A declared name the text ALSO reads from the caller takes the
# #4796 branch below instead, which renames exactly the caller's uses.)
#
# #4796, the same rename for ANY capture the eval text RE-DECLARES and also
# reads (`my $x = $x + 1` -- a `my` is visible from the next statement, so the
# initializer reads the caller's $x --, `$x = 5; { my $x = 3 }`): one spelling
# then names two variables, and the free-name walk (which saw the declaration
# and left $x out of the thunk) and the name-keyed raw verdicts (`(setf $x 5)`
# of the thunk parameter) both read it as the eval's own.  EXACTLY the binder's
# uses of the caller's binding (Binder::shadowed_capture -- the capture alist
# is the outermost pad) take the fresh name, through the declaration rename's
# own plan (_binding_uses_plan, s539b); the eval's declarations keep theirs.
sub _rename_free_eval_captures {
  my ($self, $doc) = @_;
  # (a key repeats when the site alist chains an enclosing eval's: one name)
  my %seen;
  my @all = grep { /^[\$\@\%]\w+$/ && !$seen{$_}++ } @{ $self->eval_captures // [] };
  return unless @all;
  my $bd = $self->{_binder}
    or die "PCL internal: the eval capture rename has no binder for this document\n";
  my @caps;
  for my $old (@all) {
    my $ob = $bd->shadowed_capture($old);
    if (!$ob) {
      push @caps, $old if Pl::GlobalPartition::is_exception_global($old);
      next;
    }
    my $new = $old . '__evalcap__' . $self->{_evalcap_counter}++;
    my @u = $bd->uses_of($ob);
    my ($r, $toks) = $self->_binding_uses_plan($bd, $ob, $old, $new, $u[0]{tok});
    $self->_rename_binding_use($_, $r, 0) for @$toks;
    $self->{_evalcap_names}{$new} = $old;
  }
  return unless @caps;
  my $never_shadowed = sub { 0 };
  for my $old (@caps) {
    # Own declaration in the eval body → not the caller's variable.  (A `my`
    # the decl pass above renamed is already off the bare name, so what is
    # left here is a decl it could not rename.)
    next if grep { $_->symbol eq $old && _is_lexical_decl_name($_) }
            @{ $doc->find('PPI::Token::Symbol') || [] };
    # No occurrence test: the use may be INTERPOLATED (`eval q{"[$a]"}` — the
    # commonest shape), which no Symbol-token scan sees.  A rename that hits
    # nothing costs one unused counter value and emits nothing.
    my $new = $old . '__evalcap__' . $self->{_evalcap_counter}++;
    (my $newbare = $new) =~ s/^[\$\@\%]//;
    my $interp_fix = _interp_fixer($old, $newbare);
    _rename_use_token($_, $old, $new, $interp_fix, $never_shadowed)
      for $doc->tokens;
    $self->{_evalcap_names}{$new} = $old;
  }
  return;
}

# The nearest enclosing SUB BODY of $el, if any: a NAMED sub definition, or
# the BLOCK of an anonymous `sub { … }` (with its prototype/attributes
# skipped, the same way _state_decl_route recognises one).  A Scheduled block
# — BEGIN/END — is neither: it has no call boundary, it runs once in place.
#
# WHY the body and not the NAME (#272, s372): the condition the embedded-`my`
# rename needs is "this declaration is inside SOME sub's body", because then
# no other sub can possibly see the lexical it declares — which is exactly
# why the file-level premise of the veto (another sub genuinely SHARES a
# file-level cell: Capture-Tiny's Utils.pm, #199) does not apply.  Whether
# that body has a name is irrelevant to the scope question, and keying on the
# name left the ANON spelling scope-blind: the decl fell back to the package
# global, so `my $anon = sub { ++my $x->{foo} }` read the global that another
# sub had written and died on it.
sub _enclosing_sub_body {
  my ($el) = @_;
  for (my $p = $el->parent; $p; $p = $p->parent) {
    return $p if $p->isa('PPI::Statement::Sub')
              && !$p->isa('PPI::Statement::Scheduled') && $p->name;
    next unless $p->isa('PPI::Structure::Block');
    my $w = $p->sprevious_sibling;
    $w = $w->sprevious_sibling
      while $w && ($w->isa('PPI::Token::Prototype')
                || $w->isa('PPI::Token::Attribute')
                || ($w->isa('PPI::Token::Operator') && $w->content eq ':'));
    return $p if $w && $w->isa('PPI::Token::Word') && $w->content eq 'sub';
  }
  return undef;
}

# Mark (in %$disq) every bare name that appears interpolated ($name / ${name})
# inside an interpolating token (double-quote, qq, backtick/qx, interpolating
# heredoc, or a regex match/substitution) anywhere under $node.  Single quotes,
# q(), qw(), and tr/// do not interpolate and are skipped.
sub _interp_names {
  my ($node, $disq, $sigils) = @_;
  $sigils //= '\$';   # default: scalar-sigil forms ($name, ${name}, $name[…])
  for my $t (@{ $node->find('PPI::Token') || [] }) {
    my $c = _interp_token_text($t);
    next unless defined $c;
    # the name's characters are the ONE scanner's (#5470)
    my $w = Pl::InterpScan::ident_char_rx();
    while ($c =~ /(?<!\\)[$sigils]\{?\s*([A-Za-z_](?:$w)*)/g) { $disq->{$1} = 1 }
  }
  return;
}

# The interpolating TEXT of one token, or undef when the token does not
# interpolate.  ONE answer to "which tokens interpolate, and what is their
# text": _interp_names (bare-name facts) and _scan_pkg_global_spellings
# (#470, the qualified-name scan) both ask it, and a shape added here is
# seen by both.  Single quotes, q(), qw() and tr/// are not on the list.
sub _interp_token_text {
  my ($t) = @_;
  if ($t->isa('PPI::Token::HereDoc')) {
    return undef if Pl::PExpr::TokenUtils::heredoc_is_raw($t);  # #301: THE shared predicate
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

# True when $node is lexically inside a NAMED sub's body (so a `my` there is
# sub-local, not a file lexical).
# The enclosing NAMED sub of $node, or 0.  Returns the NODE, not a flag: the
# per-sub `:string-eval` fact (task #1035) needs to say which sub, and every
# caller's boolean reading is unchanged (a PPI node is always true).
sub _inside_named_sub {
  my ($node) = @_;
  my $p = $node->parent;
  while ($p) {
    return $p if $p->isa('PPI::Statement::Sub') && $p->name;
    $p = $p->parent;
  }
  return 0;
}

# THE declarator SYMBOLS a `my`/`state`/`our`/`local` statement binds: the
# leading Symbol, or the Symbols of its parenthesised list.  Everything to
# their right is an ORDINARY EXPRESSION — perl declares only VAR in
# `my $f, "<", $p` (it warns "Parenthesize"), so that `$p` is a package
# variable or an outer lexical, never a declaration.
#
# ONE resolver, TWO consumers (CLAUDE.md 11): `_declared_names` (which spells
# them) and `_symbol_is_declarator` (which asks whether THIS token is one).
# They used to disagree, and that disagreement was #593: PPI wraps the paren
# list of `open(my $f, "<", $p)` in a Statement::Variable, and the latter's
# hand-rolled "every Symbol before the top-level `=`" loop then called EVERY
# argument a declaration — so the span machinery saw no USE of `$p`, refused
# the rename ("scalar does not cross the boundary"), and the `my` declared
# before an in-block `package NAME;` switch was left in a `let` that could not
# reach the next section's free read.
sub _declarator_syms {
  my ($v) = @_;
  my @k = _strip_semi($v->schildren);
  return () unless @k >= 2 && $k[0]->isa('PPI::Token::Word');
  return $k[1] if $k[1]->isa('PPI::Token::Symbol');
  return grep { $_->isa('PPI::Token::Symbol') } map { $_->tokens } $k[1]
    if $k[1]->isa('PPI::Structure::List');
  return ();
}

# The LHS names a `my`/`state`/`our`/`local` statement DECLARES (before `=`) —
# a bare Symbol or the Symbols of a parenthesised list.  Excludes RHS uses.
sub _declared_names {
  my ($self, $v) = @_;
  return map { $_->content } _declarator_syms($v);
}

# v2 twin of v1's _insert_variable_forward_declarations, with the key v2
# difference: any name Parser2 let-binds is a TRUE lexical and must NOT be
# defvar'd (proclaiming it special would poison every let of that name —
# closures would capture the symbol, raw slots would break).  So: defvar
# exactly the referenced sigil-vars that are neither let-bound anywhere in
# the file nor runtime-owned.
# E3: state cells minted while transpiling an EVAL STRING need a
# disambiguating tag — the eval's counter restarts at 0, so a bare
# `$s__state__0` could collide with the ENCLOSING file's cell of the same
# name (whose __init flag is already set → the eval's initializer never
# runs; state.t #148/149).  The tag is a hash of the eval source, so it is
# deterministic (stable across the p-eval transpile cache) and unique per
# distinct eval string.  Empty outside eval mode — file emissions unchanged.
sub _state_disambig {
  my $self = shift;
  return '' if !$self->eval_mode;
  return $self->{_state_eval_tag} //= do {
    require Digest::MD5;
    my $src = $self->has_code ? $self->code : '';
    utf8::encode($src) if utf8::is_utf8($src);
    'e' . substr(Digest::MD5::md5_hex($src), 0, 8) . '_';
  };
}

# #55 interleave: merge a section's sub defs and BEGIN/END forms by SOURCE
# POSITION — perl compiles subs and runs BEGIN blocks in source order, so a
# BEGIN sees exactly the subs defined above it and none below (sub-existence
# introspection: chdir.t).  Index tie-break keeps the merge stable for
# entries with equal positions.
sub _interleaved_defs {
  my ($self, $sec) = @_;
  my @tagged;
  push @tagged, [$sec->{def_lines}[$_]   // 0, scalar(@tagged), $sec->{defs}[$_]]
    for 0 .. $#{ $sec->{defs} };
  push @tagged, [$sec->{sched_lines}[$_] // 0, scalar(@tagged), $sec->{sched}[$_]]
    for 0 .. $#{ $sec->{sched} };
  return map { $_->[2] }
         sort { $a->[0] <=> $b->[0] || $a->[1] <=> $b->[1] } @tagged;
}

# E3 eval-mode assembly (docs/v2-opus48-execution-plan.md §E3): one anonymous
# segment; HEAD = package pre-declares + declarations + $a/$b + the genuine
# global forward-decls + captured decls; BODY = defs/sched interleave + run.
# Free variables (AST scope scan of the source ∪ the text-scan candidates
# _forward_global_decls would have defvar'd) become the p-eval-thunk lambda's
# parameters — v1's exact wrapper shape (docs/eval-lexical-capture.md), so the
# runtime binds them to the caller's live containers via p-eval-lex-lookup.
sub _assemble_eval_mode {
  my ($self, $sec, $doc) = @_;
  my $fb = $self->fallback_parser;

  # Free vars, AST-scan half: scope-aware walk of the source (descends into
  # named subs — the modifier idiom's captures).  Reuses v1's engine.
  my %free = %{ $fb->_eval_free_vars_from_ppi($doc) };

  # #2091 (s543h): ONLY A CAPTURE IS A PARAMETER.  The caller's lexicals the
  # text can name are exactly the site alist's keys (eval_captures; a
  # capture the text re-declares took a name of its own, _evalcap_names), so
  # every other free name is a PACKAGE variable -- and a parameter bound to
  # its container once, at eval entry, was a SNAPSHOT: `local $x` (a fresh
  # box in the cell, p-local-cell) and a glob assignment never reached a sub
  # the eval defined, which kept reading the old box (`eval q{our $x = 1;
  # sub show { $x } sub t { local $x = 2; show() }}` printed 1).  Such a name
  # is declared like a file's global and read through its cell; the text is
  # read in the eval's package and a name homed elsewhere was requalified
  # (_requalify_eval_text).
  # #5126 (s543k): ... and a capture the text DECLARES is not one (an `our $o`
  # of the text is a new pad entry that shadows the caller's lexical from the
  # declaration on; the caller's uses took `$o__evalcap__N`): what is left
  # spelled `$o` is the text's own -- an `our` its package's cell.
  my $bdc = $self->{_binder};
  my %cap = map { ($_ => 1) }
            (grep { !($bdc && $bdc->text_declares($_)) } @{ $self->eval_captures // [] }),
            keys %{ $self->{_evalcap_names} // {} };
  my @glob = grep { /^[\$\@\%]/ && !$cap{$_} } keys %free;
  delete @free{@glob};

  # Text-scan half: what _forward_global_decls would defvar.  In eval mode
  # the CAPTURES among them go to %free instead (a defvar would proclaim them
  # special and defeat the lambda's lexical binding); every other name, and
  # the AST half's globals, is declared here.
  my @fwd = $self->_forward_global_decls(
    join("\n", @{ $sec->{captured} }, @{ $sec->{defs} },
               @{ $sec->{sched} },    @{ $sec->{run} }),
    $sec->{pkg}, $sec->{seg_lex}, \%free, \%cap, \@glob);

  # Names the promotion machinery renamed to defvar'd cells are NOT free —
  # they resolve through the capture alist / alias rule (ir-spec §9.1).
  delete $free{$_} for keys %{ $self->{_file_lex_renamed} // {} };

  # M1 (s353): `\&name` where the sub is DEFINED in this eval (Sub::Quote's
  # `$$_UNQUOTED = \&NAME` inside the region) is not a caller capture — the
  # body already resolves it statically.  Leaving it free made the thunk
  # look "&name" up in the CALLER and bind an empty cell over the real sub.
  for my $sub (@{ $doc->find('PPI::Statement::Sub') || [] }) {
    next unless $sub->name && !$sub->isa('PPI::Statement::Scheduled');
    delete $free{ '&' . $sub->name };
  }

  # $a/$b: kept defvar'd (sort comparators need them special) but ALSO listed
  # as params when referenced, so a caller's lexical `my $a`/`my $b` is
  # captured; the param is then a dynamic rebinding (v1's rule).
  # A name #296-B1 renamed is NOT here — its tokens are `$a__evalcap__N` now,
  # so this find sees nothing and the capture takes the lexical param path
  # below instead (which is the whole point: a dynamic rebind cannot outlive
  # the eval, and perl's does).
  for my $ab ('$a', '$b') {
    $free{$ab} = 1
      if @{ $doc->find(sub {
             ref($_[1]) eq 'PPI::Token::Symbol' && $_[1]->content eq $ab;
           }) || [] };
  }

  my @head;
  # Pre-declare referenced/nested packages so qualified symbols are readable.
  my %pre;
  $pre{$_} = 1 for keys %{ $self->{_referenced_pkgs} };
  $pre{ $_->namespace // 'main' } = 1
    for @{ $doc->find('PPI::Statement::Package') || [] };
  $pre{$_} = 1 for @{ $self->environment->get_undeclared_packages() };
  delete @pre{qw(main pcl)};
  push @head, grep { defined } _lowered_use_form($doc);
  push @head, map { "(pcl:p-defpackage " . $fb->_cl_pkg_designator($_) . ")" }
              sort keys %pre;
  push @head, @{ $sec->{decls} };
  push @head, '(defvar $a (make-p-box nil))', '(defvar $b (make-p-box nil))';
  # A collapsed `package X VERSION` region's $VERSION — same forms, same phase
  # position as file mode's (#1587): @head runs before @body, and @body is
  # where the interleaved defs and the sched bucket's BEGIN blocks live, so a
  # BEGIN in the region reads 1.5 the way perl's does.
  push @head, $self->_pkg_version_forms($sec, $sec->{pkg});
  push @head, @fwd;
  push @head, @{ $sec->{captured} };

  # #226: a leading `package X;` must be in effect for EVERYTHING the region
  # emits — including the hoisted sub defs and the sched bucket's `use`
  # statements, whose import records the caller's package.
  my @body = (@{ $sec->{pkg_enter} // [] },
              $self->_interleaved_defs($sec), @{ $sec->{run} });

  # #295: some eval site in this body appended %p-eval-env% (see
  # _eval_lexical_alist) — bind it here, at body entry, to the alist the
  # enclosing p-eval is dynamically holding RIGHT NOW.  A lexical, not a
  # dynamic rebind: a named sub defined by this eval closes over it, so its
  # own eval sites still see the enclosing scope when called after this eval
  # has returned (eval.t's fred1/fred2).  One form, so it wraps the whole
  # body whether or not the thunk lambda is emitted around it.
  if ($fb->{_eval_env_used}) {
    @body = ('(let ((%p-eval-env% pcl:*p-eval-lex-alist*))', @body, ')');
  }

  my @out = ('(in-package :pcl)', '', grep { length } @head);
  push @out, '' if @head;
  # A free name reaches %free from TWO sources with two spellings: the AST
  # half hands back the PERL name (`$ß`), the text half the CL name the
  # emission actually uses (`|$ß|`, #418).  They are ONE variable, and a
  # lambda list that binds both is a hard error ("occurs more than once" —
  # measured on t/uni/variables.t's `eval "no strict; \$\xdf = 10"`).  Key on
  # the CL spelling, which is what the parameter must be; the LOOKUP name
  # stays the perl spelling, carried by the same _evalcap_names map the
  # #296-B1 exception-capture rename uses.
  my $caps0 = $self->{_evalcap_names} //= {};
  for my $v (keys %free) {
    my $cl = cl_sym($v);
    if ($cl eq $v) {
      # #5645 (s543y): a name ONLY the text half found is already the CL
      # spelling -- `"$é"` interpolated leaves no AST symbol, only the emitted
      # `|$é|` -- and its lookup name is the perl name it spells, the key the
      # site's alist uses ("$é"; looked up as "|$é|" it was never found).
      my $perl = Pl::CLForm::cl_unquote($v);
      $caps0->{$v} //= $perl if $perl ne $v && $perl =~ /[^\x00-\x7F]/;
      next;
    }
    delete $free{$v};
    $free{$cl} = 1;
    $caps0->{$cl} //= $caps0->{$v} // $v;   # a renamed capture keeps its lookup name (#4796)
  }
  my @names = sort keys %free;
  # #240 step 2 (RULED s349 §2c): a `package X; …` eval region runs with X as
  # the current package, so p-eval-thunk binds *package* to X around BOTH the
  # free-name resolution and the body — which is what makes an unqualified
  # global land in X (the lookup's miss path, %p-symref-box, p-use's import
  # target, p-bless's default class all ask *package* for exactly that).
  # The thunk is therefore emitted whenever a region package is present, even
  # with NO free names: the body is where the binding does most of its work,
  # and an empty parameter list is the only difference.  Measured s350
  # (docs/eval-region-measurements-s350.md §6): forcing the wrap over
  # Role-Tiny + Class-Method-Modifiers + Try-Tiny, 48 files, is row-identical
  # — the _cap_inlining_if_huge no-wrap rule is about FILE-mode top-level
  # forms (an eval-when that a later BEGIN must see at compile-file time), and
  # eval mode has no compile-file phase to lose.
  my $region_cl = $sec->{pkg_enter_cl};
  if (@names || defined $region_cl) {
    # The lambda PARAMETER is the name the body reads; the LOOKUP name is what
    # p-eval-lex-lookup asks the caller's alist for.  They differ for exactly
    # one family: a #296-B1 renamed exception capture, whose body symbol had
    # to become non-special (`$a__evalcap__0`) while the alist still keys the
    # caller's lexical under its perl spelling (`$a`).
    my $caps = $self->{_evalcap_names} // {};
    my $names_str = join(' ', map { '"' . ($caps->{$_} // $_) . '"' } @names);
    my $params    = join(' ', @names);
    push @out, "(pcl:p-eval-thunk (list $names_str)",
               " (lambda ($params)",
               @body,
               defined $region_cl ? " ) $region_cl)" : " ))";
  } else {
    push @out, @body;
  }
  return join("\n", @out);
}

# Blank the INNARDS of CL string literals and line comments in emitted text
# (delimiters and newlines kept) so the forward-decl scans below cannot match
# variable names inside DATA: an eval'd Perl source embedded as a string
# literal would otherwise defvar its own lexicals in the enclosing file —
# proclaiming them special and silently breaking closures the eval builds
# (found by E3: eval.t #39) — and a sprintf "%x" format minted a phantom %x
# (task #66).  Pipe symbols (|$;|, |${^MPE}|) pass through whole (they are
# code, and a raw `;`/`"` inside one must not start a comment/string);
# #\X char literals are skipped so #\" cannot toggle string state.
#
# A BACKSLASH INSIDE A PIPE SYMBOL DOES NOT CLOSE IT (task #1655).  perl's `$|`
# compiles to `|$\||` — the inner pipe is ESCAPED — and without this the
# escaped pipe ended the region, the real closing pipe OPENED a new one, and
# from there the scan ran one region out of phase: every string literal after
# the file's first `$|` was read as CODE.  Measured before the fix: `$| = 1;`
# followed by `eval 'my $phantomvar = 5; …'` declared `$phantomvar` and
# `@phantomary` as package globals out of the eval TEXT — the very hazard the
# paragraph above says this function exists to prevent — and op/write.t's
# `format` picture line `"@0##"` minted a phantom `@0`.
sub _blank_string_innards {
  my ($text) = @_;
  my @c = split //, $text;
  my ($in_str, $in_pipe) = (0, 0);
  for (my $i = 0; $i < @c; $i++) {
    my $ch = $c[$i];
    if ($in_str) {
      if ($ch eq '\\') {
        $c[$i] = ' ';
        if ($i + 1 < @c) { $c[$i+1] = ' ' if $c[$i+1] ne "\n"; $i++ }
        next;
      }
      if ($ch eq '"') { $in_str = 0; next }
      $c[$i] = ' ' if $ch ne "\n";
      next;
    }
    if ($in_pipe) {
      if ($ch eq '\\') { $i++ if $i + 1 < @c; next }   # \| stays inside (#1655)
      $in_pipe = 0 if $ch eq '|';
      next;
    }
    if ($ch eq '"') { $in_str = 1; next }
    if ($ch eq '|') { $in_pipe = 1; next }
    if ($ch eq '#' && $i + 1 < @c && $c[$i+1] eq '\\') { $i += 2; next }
    if ($ch eq ';') {
      while ($i < @c && $c[$i] ne "\n") { $c[$i] = ' '; $i++ }
      next;
    }
  }
  return join '', @c;
}

# THE VARIABLE-TOKEN CLASS the free-global scan below recognises, in ONE place
# because its two readings — the UNQUALIFIED scan and the CROSS-PACKAGE scan —
# have to agree about what a name is, and until #1650 they did not agree with
# perl: an ALL-DIGIT container name (`@119797`, t/op/sub_lval.t's own [perl
# #119797] fixture) matched neither, so it was never forward-declared and the
# read died "The variable @119797 is unbound", taking its whole top-level form.
# A sigil plus a letter/underscore head is the ordinary case.  `\w*+` is
# possessive (#415): the scan must not backtrack into a shorter match that
# dodges the `(?!-)` runtime-internal lookahead its callers apply.
#
# THE DIGIT-HEADED BRANCH IS PERL'S OWN RULE, PROBED, not "a digit then word
# characters" — that first spelling minted a phantom `%02x` out of
# `(p-sprintf "%02x" …)` in perl-tests/sort.t (caught by corpus-diff, exactly
# the task-#66 phantom one sigil over).  perl accepts a digit-headed variable
# name only when the name is ALL DIGITS, and rejects a multi-digit name that
# starts with `0`:
#     @0a  = (1)   syntax error (bareword found where operator expected)
#     @02x = (1)   "Numeric variables with more than one digit may not start with '0'"
#     @007 = (1)   same
#     @1, %12, @119797   legal, ordinary package containers
# so the branch is `0 | [1-9][0-9]*` with a trailing `(?!\w)` — which is what
# excludes a format spec, since every one of those carries a conversion letter.
# `@`/`%` ONLY: perl makes just the `$` spelling magic (`$119797` is capture
# group 119797, read-only and runtime-owned).
our $VAR_TOKEN_RX = qr/(?:[\$\@\%][A-Za-z_]\w*+|[\@\%](?:0|[1-9][0-9]*)(?!\w))/;

# The caret-named CL symbols the runtime owns (see the scan in
# _forward_global_decls).  Built ONCE and LAZILY, through a runtime `require`:
# %SPECIAL_VARS is a file-scoped constant, but this file does not `use
# Pl::ExprToCL` (it arrives through Pl::Parser), and a file-scope call would
# make that implicit order load-bearing — the s438e trap, where a
# fully-qualified cross-file call cost the gate 97 rows while every population
# stayed clean.
our $RUNTIME_CARET_SYMS;
sub _runtime_caret_syms {
  return $RUNTIME_CARET_SYMS //= do {
    require Pl::ExprToCL;
    Pl::ExprToCL::runtime_owned_caret_syms();
  };
}

# $free_out (E3 eval-mode only): when given, the plain undeclared sigil-vars
# (%seen) are recorded there as p-eval-thunk capture candidates INSTEAD of
# being defvar'd — a defvar would proclaim the name special and defeat the
# thunk lambda's lexical binding (docs/eval-lexical-capture.md).  Cross-package
# and caret vars still get their defvars (they are genuine globals, never
# capturable lexicals).
# $caps / $extra (s543h, #2091; eval mode): only a name in %$caps (the site's
# capture names) is routed to $free_out -- the rest are declared like a file's
# globals, and so are the perl names in @$extra (the AST half's free globals,
# which the let-bound exclusion below can hide from the text scan).
sub _forward_global_decls {
  my ($self, $text, $pkg, $seg_lex, $free_out, $caps, $extra) = @_;
  $pkg //= 'main';
  $text = _blank_string_innards($text // '');
  # $a/$b are runtime-owned: the section head defvars the BARE pair
  # unconditionally, so a second defvar here would only be noise.  (This is a
  # different question from %PKG_SWITCH_IMMUNE_VARS' "can a package switch
  # re-home this name" — keep the two in step by cause, not by copy.  Since
  # #287 the sort lowering binds a REGION's qualified pair where one applies;
  # those symbols are defvar'd by the region's own entry forms, and being
  # qualified they never reach this unqualified list at all.)  @a/@b are NOT
  # runtime-owned — nothing defines them, so excluding them left `\@a` before
  # any assignment unbound at load (postfixderef.t; v1's list never had them).
  my %runtime_vars = map { $_ => 1 } qw($_ @_ %_ %_args @ARGV @INC %ENV %INC %SIG
                                        $a $b);
  # Names let-bound in THIS section ($seg_lex, recorded by _reg_lex during the
  # section's lowering — NOT the now-scoped _let_bound_vars, which has shrunk
  # back to top-level scope by the time this assembly-phase pass runs).
  #
  # In FILE mode this set no longer excludes anything (#291, direction D).  The
  # exclusion existed because a `defvar` PROCLAIMS its symbol special, so
  # declaring a name the section also let-binds turned that `let` into a
  # dynamic rebinding — the whole poisoned-`my` rename family (`__shadow__`,
  # `__cond__`, `__emb__`) existed to dodge it by giving the LEXICAL a fresh
  # name so the GLOBAL could keep its declaration.  Since the flip an ordinary
  # global is a `p-defcell` symbol-macro, which a `let` of the same name simply
  # SHADOWS — declaration and lexical coexist, and the renames are gone.  The
  # cost is a dead cell for a name that is only ever lexical here; the
  # alternative (guessing which of the two roles a name plays from an
  # assembled-text scan) is what the renames were, and it was scope-blind three
  # times over (#205, #265, #272).
  #
  # In EVAL mode the set still excludes, because there this list is not
  # declarations at all: $free_out routes it to the p-eval-thunk's capture
  # PARAMETERS, bound from the CALLER's lexicals.  A name the eval region
  # declares itself is not a caller capture, and the flip says nothing about
  # that question.
  my $lb = $free_out ? ($seg_lex // {}) : {};
  my %skip_pkg = map { $_ => 1 } qw(ENV INC SIG pcl);
  my (%seen, %cross, %caret, %perl_of);
  for my $line (split /\n/, $text) {
    next if $line =~ /^\s*;;/;
    # A declaration line is not a USE — skip both spellings (a p-defcell line
    # that reached the scan would re-declare its own name, and for a renamed
    # cell that second declaration lands in the wrong bucket).
    next if $line =~ /^\s*\((?:defvar|p-defcell)\s/;
    # Punctuation-named arrays — `@#` (synthesized for `$#[…]`) and its
    # siblings `@?`, `@!`, … (legal perl; PCL's PPI lexes them as one
    # Magic token since s527b) — are RUNTIME-OWNED since s440 (#498): perl forces
    # every punctuation name into main::, so they are defvar'd and exported
    # from :pcl like `@-`/`@+`, ONE symbol in every user package.  This pass
    # used to declare them here per PACKAGE (task #415 made the `@#`-only
    # declaration general), which made `@?` written in package A a different
    # array from `@?` read in package B.  The [A-Za-z_] scan below cannot
    # match them, so nothing here declares them any more.
    # Caret specials (${^MPE}, ${^WARNING_BITS}, …) compile to the pipe-delimited
    # CL symbol |${^MPE}| — the [A-Za-z_] scan below can't match the `{^`.  They
    # are user-writable globals; defvar any that appear.  Keyed on the full
    # pipe-wrapped symbol; sigil (for container choice) is the char after `|`.
    # ... but a caret name the RUNTIME owns is NOT one of those: the runtime
    # declares it, and since #1804 some of them (|@{^CAPTURE}|) are SYMBOL
    # MACROS, which a defvar cannot proclaim special — it aborts the file at
    # load.  Pl::ExprToCL::runtime_owned_caret_syms is the one reading of
    # which they are; the scan sees only text, where they are indistinguishable
    # from |${^MPE}|.
    my $owned = _runtime_caret_syms();
    while ($line =~ /(\|[\$\@\%]\{\^[A-Za-z_]\w*\}\|)/g) {
      $caret{$1} = 1 if !$owned->{$1};
    }
    # (?<![\w:|]) skips pkg-qualified Foo::$x / |P|::$x; (?!-) skips runtime
    # internals like %pcl-cl-sub-name — with a POSSESSIVE \w*+ so the scan
    # cannot backtrack into a shorter match that dodges the lookahead
    # (`%pcl-str-buffer` used to shed two chars and defvar a phantom `%pc`).
    # A name carrying a NON-ASCII character is emitted pipe-quoted (#418), so
    # the bare scan's own `|` lookbehind hides it — and its ASCII head class
    # never saw `$ᕘ` at all.  The quoted alternative is matched here, keyed on
    # the QUOTED token (that IS the CL spelling the declaration must use) with
    # the perl name recovered for the bookkeeping lookups.  Punctuation and
    # caret specials (|$"|, |${^MPE}|) are excluded by the word-shaped inner
    # pattern and stay with %punct/%caret; a package-qualified `|P|::|$x|` is
    # excluded by the ::-lookbehind and belongs to the %cross scan below.
    while ($line =~ /(?<![\w:|])($VAR_TOKEN_RX)(?!-)|(?<!::)\|([\$\@\%][^\W\d]\w*)\|/g) {
      my ($v, $bare) = defined($1) ? ($1, $1) : ("|$2|", $2);
      next if $runtime_vars{$bare} || $lb->{$bare};
      # W5-renamed cells are defvar'd via _captured_decls — don't double-declare.
      next if $self->{_file_lex_renamed}{$bare};
      # `$x__lex__N` is v1's per-scope closure-capture RENAME (emitted by the
      # fallback's _with_declarations for a `my` captured by a nested sub, e.g.
      # in a map/grep block).  It is always a TRUE lexical, let-bound inside the
      # generated code — defvar'ing it would proclaim it special and collapse
      # every per-iteration let into one shared dynamic cell (map closures all
      # saw the LAST value).  Never forward-declare it.
      next if $v =~ /__lex__\d+$/;
      $seen{$v} = 1;
      $perl_of{$v} = $bare;
    }
    # Cross-package refs (main::$IS_ASCII from a required harness, Foo::@bar)
    # get a defvar in THEIR package — v1's %cross_pkg_vars behaviour.
    # The VARIABLE half may be pipe-quoted too when its name carries a
    # non-ASCII character (#418) — `|ＦＯＯ|::|$ｚ|`.  Both halves are matched
    # in their CL spelling, which is what the declaration must repeat.
    while ($line =~ /(?:\b([a-zA-Z_]\w*)|\|([^|]+)\|)::(?:($VAR_TOKEN_RX)(?!-)|\|([\$\@\%][^\W\d]\w*)\|)/g) {
      my ($pkg, $var) = (defined($1) ? $1 : "|$2|", defined($3) ? $3 : "|$4|");
      next if $skip_pkg{ defined($1) ? $1 : $2 };
      # Referenced packages must exist when the qualified symbol is READ —
      # parse() pre-declares them at the top of the file.
      $self->{_referenced_pkgs}{ defined($1) ? $1 : $2 } = 1;
      next if $pkg eq 'main' && $runtime_vars{$var};
      # The perl package and canon, for the binder's question below.
      $cross{"$pkg\::$var"} = [ defined($1) ? $1 : $2, defined($3) ? $3 : $4 ];
    }
  }
  if ($free_out && $caps) {
    for my $v (keys %seen) {
      next unless $caps->{ $perl_of{$v} // $v } || $caps->{$v};
      $free_out->{$v} = 1;
      delete $seen{$v};
    }
    for my $v (@{ $extra || [] }) {
      next if $self->{_file_lex_renamed}{$v} || $runtime_vars{$v};
      $seen{ cl_sym($v) } = 1;
    }
  } elsif ($free_out) {
    $free_out->{$_} = 1 for keys %seen;
    %seen = ();
  }
  return () if !(%seen || %cross || %caret);
  # Every one of the three buckets goes through Pl::GlobalPartition, which
  # decides defvar-vs-p-defcell (task #289 direction D).  %caret is
  # all-exception by construction — routed anyway, so the partition stays the
  # single authority and a future caret name that IS word-shaped cannot drift.
  # ONE declaration per (package, name) per FILE (#281 item 2, s414).  These
  # blocks are emitted per SECTION, so a name referenced from several sections
  # of the SAME package was declared once per section — 16 such repeats in
  # sort.t, 4 in hash.t, 2 in closure.t.  Dropping a repeat is safe because the
  # survivor is an EARLIER top-level form and both declarers are define-once
  # (defvar; p-defcell via its boundp guard), so the later one was already a
  # no-op at load.
  #
  # The key is (package, name), NEVER the text.  A section emits its own
  # `in-package`, and `in-package` is READ-time per top-level form, so a bare
  # `$x` under package Foo and one under Bar are DIFFERENT symbols and both
  # declarations are needed — which is why sort.t's ten `(defvar $a …)` lines
  # are not duplicates at all (they are ten packages), and why a text-level
  # de-duplication here would be a silent wrong.  A name that carries its own
  # `::` is package-independent and keyed by itself.
  my @decls;
  my $emit = sub {
    my ($name, $init, @facts) = @_;
    my $key = $name =~ /::/ ? $name : "$pkg\0$name";
    return if $self->{_declared_globals}{$key}++;
    push @decls, _decl_cell($name, $init, undef, @facts);
  };
  # THE DEAD CELL IS NO GLOB (task #3695).  A name this section let-binds -- or
  # the document declares lexical in a sub the v1 seam lowers (#6724) -- that
  # no reference of the document resolves to a package variable of $pkg (the
  # binder's answer, scope-aware -- never this text scan's) is declared all the
  # same (the #291 dead cell above), but `:lexical t` tells the runtime that
  # perl's stash has no glob of that name: `keys %Pkg::` must not list the
  # `my ($ok, $reason)` of a sub.  File mode only: in eval mode the let-bound
  # names never reach this list.  No binder (a logged build failure): no fact.
  my $bdr = $free_out ? undef : $self->{_binder};
  my $lexical_only = sub {
    my ($v) = @_;
    my $bare = $perl_of{$v} // $v;
    return $bdr && (($seg_lex // {})->{$bare} || $bdr->declares_lexical(undef, $bare))
                && !$bdr->names_package_var($pkg, $bare);
  };
  $emit->($_, _fresh_container($_), ($lexical_only->($_) ? (':lexical', 't') : ()))
    for sort keys %seen;
  $emit->($_, _fresh_container(substr($_, 1))) for sort keys %caret;
  # A qualified name the COMPILER wrote -- a string eval's capture alist
  # reaching another section's promoted lexical (`(cons "$x" P::$x)`) -- is
  # that lexical's cell: no package-variable reference in the document, a
  # `my` / `state` of the name in P (#3695).
  for my $qv (sort keys %cross) {
    (my $var = $qv) =~ s/^.*:://;
    my ($qpkg, $canon) = @{ $cross{$qv} };
    my $lex = $bdr && !$bdr->names_package_var($qpkg, $canon)
                   && $bdr->declares_lexical($qpkg, $canon);
    $emit->($qv, _fresh_container($var), ($lex ? (':lexical', 't') : ()));
  }
  return () unless @decls;
  return (';; Forward declarations for undeclared package globals', @decls);
}

# ---------------------------------------------------------------- subs

# The shared Environment's in_subroutine counter drives fallback-expression
# decisions (bare shift/pop default to @_ inside a sub, @ARGV at top level;
# my-var qualification; the top-level notinline guard) — v1 bumps it around
# sub bodies, so v2 must too.
sub _lower_sub {
  my ($self, $sub) = @_;
  my $env = $self->environment;
  $env->in_subroutine($env->in_subroutine + 1);
  my %saved_lex = %{ $self->{_live_lex} // {} };
  # Scope _let_bound_vars across the sub body too (W3): params + body lexicals
  # must not leak into a later call site's string-eval capture alist.
  # _eval_extra_captures likewise (M-F): a promoted cell declared inside the
  # sub body dies with it.
  my %saved_lb  = %{ $self->{_let_bound_vars} // {} };
  # A named sub is HOISTED outside the file's lexical `let`s, so an OUTER
  # let-bound name is unbound inside its body — it must not reach a body
  # eval's capture alist (eval.t recurse: the alist's `(cons "$curr_test"
  # $curr_test)` crashed unbound at call time; the eval never even named
  # it).  Start the body from an empty set: params + body lexicals
  # re-register during lowering; promoted/span cells are defvars — globally
  # bound — reachable via the span pairs and the alias rule (ir-spec §9.1).
  # A sub that genuinely REFERENCES an outer lexical is the capture family:
  # promoted or gated before lowering ever gets here.
  # EXCEPT the M5 block cells (s353): those carry no global alias (see the
  # _eval_block_cells branch), so a body eval can only reach them through
  # the per-site pair — and they are defvars, so the pair can never be the
  # unbound-at-call-time crash the wipe defends against.  A sub textually
  # inside the block closed over the cell; keep it.
  $self->{_let_bound_vars} =
    { map { ($_ => 1) }
      grep { $self->{_eval_block_cells} && $self->{_eval_block_cells}{$_} }
      keys %saved_lb };
  # State-cell eval pairs (s418, #401): saved and RESTORED — but NOT wiped.
  # An enclosing sub's `state $x` stays visible to a nested sub's eval
  # (perl's pad chain: op/sub.t's inside_predeclared), and the cells are
  # defvars, so the M5 argument applies — the pair can never be the
  # unbound-at-call-time crash the _let_bound_vars wipe defends against.
  # The restore ends pairs minted by this body's own state decls.
  my %saved_sc  = %{ $self->{_eval_state_captures} // {} };
  my $form = eval { $self->_lower_sub_inner($sub) };
  my $err = $@;
  $self->{_live_lex} = \%saved_lex;
  $self->{_let_bound_vars} = \%saved_lb;
  $self->{_eval_state_captures} = \%saved_sc;
  $env->in_subroutine($env->in_subroutine - 1);
  die $err if $err;
  return $form;
}

# After a nested `package X;` switch (D1/E1.5) the Environment's current
# package differs from the segment package whose section this output is read
# in — an unqualified sub name would intern in the SECTION's package, so
# qualify it against the Environment package first.  Top-level lowering has
# current == segment (via _set_cur_package), where this is the identity.
sub _sub_name_for_emission {
  my ($self, $name) = @_;
  my $cur = $self->environment->current_package // 'main';
  $name = "${cur}::${name}"
    if $name !~ /::|'/ && $cur ne ($self->cur_pkg // 'main');
  return $self->fallback_parser->_qualified_sub_to_cl($name);
}

# The Perl package an element sits in, honouring NESTED `package` statements
# (D1/E1.5): the innermost win is either a block-form `package X { … }`
# ancestor, or the nearest PRECEDING statement-form `package X;` sibling at
# any ancestor level (a statement-form switch scopes to the remainder of its
# enclosing block).  Used by the pre-pass, which runs before lowering and so
# cannot read the Environment's live package stack.
sub _effective_pkg {
  my ($self, $elem, $default) = @_;
  for (my $n = $elem; $n && !$n->isa('PPI::Document'); $n = $n->parent) {
    if ($n->isa('PPI::Structure::Block') && $n->parent
        && $n->parent->isa('PPI::Statement::Package')) {
      return $n->parent->namespace // $default;
    }
    for (my $p = $n->sprevious_sibling; $p; $p = $p->sprevious_sibling) {
      next unless $p->isa('PPI::Statement::Package');
      next if grep { $_->isa('PPI::Structure::Block') } $p->schildren;
      return $p->namespace // $default;
    }
  }
  return $default;
}

sub _lower_sub_inner {
  my ($self, $sub) = @_;
  my $clname = $self->_sub_name_for_emission($sub->name);
  my @stmts = $sub->block->schildren;

  my $params = $self->_extract_params($stmts[0]);
  my @body_stmts = @stmts;
  my $tail_param;
  my $nshift = 0;     # params bound from coalesced `shift`s (#2632)
  shift @body_stmts if $params;
  if (!$params) {
    # W14: coalesce a contiguous LEADING run of `my $x = shift;` statements
    # into the same `my (LIST) = @_` fast path (the Nth bare shift binds
    # @_[N-1] = the Nth list slot).  _leading_shift_params owns the guards —
    # the rewrite is legal only when the remainder provably never observes
    # @_, because the shifts MUTATED it and the list assign does not.
    my ($sp, $n) = $self->_leading_shift_params(\@stmts);
    if ($sp) {
      $params = $sp;
      $nshift = scalar @$sp;
      splice(@body_stmts, 0, $n);
      # The run consumed the WHOLE body (`sub f { my $x = shift; }`): the
      # tail decl's statement value — the last param — is the sub's return
      # value; an empty (block nil) would lose it (s307 $decl_tail family).
      $tail_param = $params->[-1] if !@body_stmts;
    }
  }
  # #377: a PROMOTED name (`…__file__N`) is not this sub's private lexical any
  # more — a nested named sub was hoisted out and reads it as a free special —
  # so its declaration has to publish a CELL.  Both param bindings below are
  # LEXICAL (p-raw-params binds the name raw; the boxed convention binds a
  # `let`), so a promoted param may take neither: put the declaration back into
  # the body, where _lower_block's _file_lex_renamed branch emits the
  # global_decl_form + the plain assignment.  Measured: `sub outer { my $x =
  # shift; my sub inner { $x * 2 } inner() }` crashed on an unbound
  # $x__file__0, while the same sub with one more use of @_ — which already
  # defeats the shift coalescing — ran and matched perl.  The sub then answers
  # like every other member of the "will not stay shared" family
  # (docs/not-supported.md): perl's plain-`sub` twin keeps the FIRST instance,
  # PCL's shared cell reads the last write; for the `my sub` spelling, which
  # is what this shape is written as, the two agree.
  # #2700: a `my (LIST) = @_` that IS the whole body is the body's VALUE --
  # the list assignment's (the params in list context, the @_ COUNT in
  # scalar context).  The fast paths consume it as a binding and leave no tail,
  # so such a body takes the general path, where it is an ordinary last
  # statement.  A signature sub is not this case: its synthesized unpack is a
  # binding, and `sub f ($x) { }` returns the empty list (#752).
  if ($params && !@body_stmts && !$tail_param
      && !$self->{_sig_normalized}{ refaddr $sub }) {
    $params     = undef;
    @body_stmts = @stmts;
  }
  if ($params && grep { $self->{_file_lex_renamed}{$_} } @$params) {
    $params     = undef;
    $nshift     = 0;
    @body_stmts = @stmts;
    $tail_param = undef;
  }
  $self->_reg_lex(@{ $params // [] });
  # The fast paths below CONSUME the body's leading `my (…) = @_` / shift run,
  # so an empty remainder is not an empty body -- except for a SIGNATURE sub,
  # whose synthesized unpack is a binding, not a statement: `sub f ($x) { }`
  # returns the empty list (#752).
  my $keep_nil = !($self->{_sig_normalized}{ refaddr $sub } && !$tail_param);

  if ($params) {
    # The raw path drops @_ entirely, so the body must not observe it by ANY
    # route — _body_observes_args, the one predicate (task #2572: the old
    # inline test missed `&name;` and a bare `pop`, so `sub f { my ($x) = @_;
    # &g; }` passed g an EMPTY @_).  wantarray rides along, as before.
    my $rest_txt = join("\n", map { $_->content } @body_stmts);
    my $body_uses_args = _body_observes_args(\@body_stmts)
                      || $rest_txt =~ /\bwantarray\b/;
    my $vi = Pl::VarAnnotator->analyze(\@body_stmts, $params, $self->_cur_sub_info, $self);
    if (!$body_uses_args && !grep { !$vi->{$_}{unboxable} } @$params) {
      # Signature fast path (#3): my ($a,$b) = @_ untouched afterwards, params
      # never written un-arithmetically / ref-taken → p-raw-params binds them
      # raw (no boxes, no p-list-=), with the callee-side Perl argument
      # flattening the uniform calling convention requires.  A plain &optional
      # lambda list here misbound every f(@args)/f(@_) call — the args vector
      # landed whole in the first param (task #80: Moo's Sub::Util shim,
      # reached through _Utils's _subname(@_) delegation).  All-scalar calls
      # take p-raw-params' no-allocation fast path.
      return $self->_sub_form($clname, $sub,
              ['p-raw-params', ['list', map { _param_entry($_, $vi) } @$params],
                ($nshift ? (['list', ':shifts', $nshift]) : ()),
                $self->_sig_arity_forms($sub, ':arity'),
                ['block', 'nil', $self->_lower_body_regime(\@body_stmts, $vi, $keep_nil),
                  ($tail_param ? (cl_sym($tail_param)) : ())]]);
    }
    # Old convention with boxed params + synthesized list-assign binding.
    $vi->{$_} = { unboxable => 0 } for @$params;
    return $self->_sub_form($clname, $sub,
            ['p-args-body', $self->_args_copy_mark(\@body_stmts),
              ($nshift ? (['list', ':shifts', $nshift]) : ()),
              $self->_sig_arity_forms($sub), ['block', 'nil',
              _decl_let([map { _decl_entry($_, ':box', '(make-p-box nil)', $vi) } @$params],
                Pl::CLForm::ctx_bind('nil',
                  ['p-list-=', ['vector', map { cl_sym($_) } @$params], '@_']),
                $self->_lower_body_regime(\@body_stmts, $vi, $keep_nil),
                ($tail_param ? (cl_sym($tail_param)) : ()))]]);
  }

  my $vi = Pl::VarAnnotator->analyze(\@stmts, undef, $self->_cur_sub_info, $self);
  return $self->_sub_form($clname, $sub,
          ['p-args-body',
            (_is_args_copy_decl($stmts[0])
              ? $self->_args_copy_mark([@stmts[1 .. $#stmts]]) : ()),
            $self->_sig_arity_forms($sub),
            ['block', 'nil', $self->_lower_body_regime(\@stmts, $vi)]]);
}

# The canonical spellings of the argument array.
my $ARGS_CANON = qr/^\@(?:(?:main)?::)?_\z/;

# THE `args-copy' LICENCE (task #2515 (i); Pl/Passes.pm).  `:copy' — the
# p-args-body marker that builds @_ from the argument VALUES — or () when the
# body REST (everything after the leading copy of @_) may observe @_: by name,
# by element, by the ops that default to it (shift/pop), by passing it on
# (goto &sub, `&name'), or invisibly (a string eval).  Read from the TOKENS
# (#7820), a name by the binder's reading of the token -- so `$_[0]', `$#_',
# `${_}[0]', `@{_}' and an interpolation are one name -- and a sub inside the
# body (its @_ is its own) not at all.  An unsure answer is 1: that only keeps
# the aliasing @_.  ONE predicate: the signature normalisation asks it too,
# because the classic spelling it produces is only the signature's meaning when
# the body does not observe @_ (see _normalize_signature_subs).
sub _body_observes_args {
  my ($stmts) = @_;
  for my $e (grep { ref } @$stmts) {
    if ($e->isa('PPI::Token')) {
      return 1 if _token_observes_args($e);
      next;
    }
    if ($e->isa('PPI::Structure::Block')) {
      next if Pl::Binder::_is_cv_block($e);
      my $name = brace_name_of($e);
      return 1 if $name && $name->[1] eq '@_';
    }
    return 1 if _body_observes_args([$e->schildren]);
  }
  return 0;
}

sub _token_observes_args {
  my ($t) = @_;
  return 1 if _passes_args_on($t);
  if ($t->isa('PPI::Token::Symbol')) {
    return 1 if $t->content =~ /^\*(?:(?:main)?::)?_\z/;          # the glob
    my $canon = eval { Pl::Binder::_sym_canon($t) };
    return $@ || defined $canon && $canon =~ $ARGS_CANON ? 1 : 0;
  }
  return "\@$1" =~ $ARGS_CANON ? 1 : 0
    if $t->isa('PPI::Token::ArrayIndex') && $t->content =~ /^\$#(.+)\z/s;
  if ($t->isa('PPI::Token::Word')) {
    my $prev = $t->sprevious_sibling;
    return 0 if $prev && $prev->isa('PPI::Token::Operator') && $prev->content eq '->';
    return 1 if $t->content eq 'goto';             # (its lowering wants the binding)
    return 1 if $t->content =~ /^(?:CORE::)?(?:shift|pop)\z/ && !_names_operand($t);
    return Pl::PExpr::TokenUtils::is_string_eval_word($t);
  }
  return 1 if Pl::PExpr::TokenUtils::subst_e_count($t) >= 2;      # a string eval
  for my $piece (Pl::Binder::_interp_texts($t)) {
    my ($text, $mode) = @$piece;
    my $names = $mode eq 'code' ? [[undef, $text]]
              : Pl::Binder::interp_names($t, $text, $mode eq 'regex') or return 1;
    for my $one (@$names) {
      my ($canon, @code) = @$one;
      return 1 if defined $canon && $canon =~ $ARGS_CANON;
      for my $code (@code) {
        my $frag = eval { Pl::Parser::fragment_doc($code) } or return 1;
        return 1 if _body_observes_args([$frag]);
      }
    }
  }
  return 0;
}

# Is WORD (shift / pop) followed by the array it works on?
sub _names_operand {
  my ($w) = @_;
  my $n = $w->snext_sibling or return 0;
  return $n->isa('PPI::Token::Symbol') || $n->isa('PPI::Token::Cast')
      || $n->isa('PPI::Structure::List') && $n->schildren ? 1 : 0;
}

# Does this token hand the running sub's LIVE @_ to another sub: `&name' or
# `&$code' / `&{...}' without a list, `goto &sub'?  `\&name' (a code reference),
# `defined &name' and `&name(...)' do not; `goto LABEL' carries nothing.
sub _passes_args_on {
  my ($t) = @_;
  if ($t->isa('PPI::Token::Word')) {
    return 0 if $t->content ne 'goto';
    my $n = $t->snext_sibling;
    return $n && !$n->isa('PPI::Token::Word') ? 1 : 0;
  }
  my $last;                                          # the callee's last element
  if ($t->isa('PPI::Token::Symbol') && $t->raw_type eq '&') { $last = $t }
  elsif ($t->isa('PPI::Token::Cast') && $t->content eq '&') { $last = $t->snext_sibling }
  return 0 if !$last;
  my $next = $last->snext_sibling;
  return 0 if $next && $next->isa('PPI::Structure::List');
  # `&$c->(...)' calls &$c with the live @_, whatever stands in front of it.
  return 1 if $next && ($next->isa('PPI::Structure::Subscript') || $next->content eq '->');
  my $prev = $t->sprevious_sibling;
  my $up   = $t->parent && $t->parent->parent;
  $prev = $up->sprevious_sibling                    # `defined(&name)', nothing else in it
    if !$prev && !$next && $up && $up->isa('PPI::Structure::List');
  return 1 if !$prev;
  return 0 if $prev->isa('PPI::Token::Word') && $prev->content =~ /^(?:defined|exists)\z/;
  return $prev->isa('PPI::Token::Cast') && $prev->content eq '\\' ? 0 : 1;
}

sub _args_copy_mark {
  my ($self, $rest) = @_;
  return () unless Pl::Passes::enabled('args-copy');
  return () if _body_observes_args($rest);
  return (':copy');
}

# `my (LIST) = @_;` — a statement whose only use of @_ is to COPY it.
sub _is_args_copy_decl {
  my ($stmt) = @_;
  return 0 unless $stmt && $stmt->isa('PPI::Statement::Variable');
  my @k = _strip_semi($stmt->schildren);
  return @k == 4
    && $k[0]->content eq 'my'
    && $k[1]->isa('PPI::Structure::List')
    && $k[2]->isa('PPI::Token::Operator') && $k[2]->content eq '='
    && $k[3]->isa('PPI::Token::Magic') && $k[3]->content eq '@_' ? 1 : 0;
}

# The ARITY CHECK of a signature _normalize_signature_subs rewrote (#2514) —
# v1's own `(p-check-arity "PKG::NAME" (length @_) MIN MAX FLEX HASH-START)`,
# the same message and the same point (before any binding) — or () for every
# other sub.  Inside p-raw-params the check is its `(:arity …)` clause, which
# the macro runs on the FLATTENED arguments before it binds them.
sub _sig_arity_forms {
  my ($self, $sub, $raw) = @_;
  my $a = $self->{_sig_arity}{ refaddr $sub } or return ();
  my $pkg = $self->environment->current_package // 'main';
  my $bn  = $sub->name;
  my $q   = $bn =~ /::/ ? $bn : "${pkg}::$bn";
  return (['list', ':arity', "\"$q\"", @$a]) if $raw;
  return (['p-check-arity', "\"$q\"", ['length', '@_'], @$a]);
}

# THE ONE SUB-DEFINITION PRINTER (task #1035, step 3).
# `p-sub` was spelled at the three sites of `_lower_sub_inner` above -- the
# rule-11 shape that makes a per-sub FACT impossible to add without adding it
# three times, and that is exactly why the compiler's proven facts about a sub
# (its return family, wantarray-insensitivity, whether it writes through @_)
# reached emission and were thrown away.  One printer; the facts plist arrives
# here in the next step.
sub _sub_form {
  my ($self, $clname, $sub, $body) = @_;
  return ['p-sub', $clname, ['list', '&rest', '%_args'], $body]
    if Pl::CLForm::ir_plain();
  return ['p-sub', $clname, ['list', '&rest', '%_args'],
          ['list', $self->_sub_facts($sub, $body)], $body];
}

# THE PER-SUB FACTS (task #1035 step 3; docs/ir-spec.md 2b.2a + 5.1).  A plist
# at a FIXED position after the lambda list -- ALWAYS printed, possibly `()`, so
# a consumer reads the slot by position and the macro's lambda list is
# unambiguous.  Every key is a fact the compiler PROVED and then, until now,
# threw away at emission; a fact it does not know is OMITTED, never defaulted,
# so an absent key means "not stated" and a present one is a promise.  The set
# is CLOSED at both ends (rule 12): the runtime macro errors on a key it does
# not know.
#
#   :returns :num|:str        every `return` and the implicit tail value proved
#                             the SAME raw family (#77 raw-return-family, via
#                             sub_info).  Absent when they disagree, when one is
#                             unproven, or when the Kind-A gate is off.
#   :wantarray-insensitive t  the caller's context provably cannot be observed:
#                             no `wantarray` in the body and every returned
#                             value is scalar-shaped.  TRUE-ONLY: the walk sets
#                             it 0 on any doubt, so 0 means "not proven", which
#                             is what an absent key already says.
#   :writes-args t|nil        does this sub write through @_ into its caller's
#                             variables (#189)?  BOTH directions: `_sub_writes_args`
#                             answers 1 on any doubt, so 0 is a real proof that
#                             the arguments may be passed by value.
#   :string-eval t            the body contains a string `eval` -- the same
#                             structural scan (an `eval` Word not followed by a
#                             Block) that decides eval visibility.  TRUE-ONLY,
#                             and conservative: `->eval` / `eval =>` / a hash key
#                             spelled `eval` over-fire, harmlessly.
#   :captures (CELLS...)      the promoted package cells this sub closes over,
#                             recorded by the promotion that proved the capture.
#   :prototype "$$"           an OLD-STYLE prototype's text, from the one
#                             prototype table.  A signature is not a prototype
#                             and prints nothing.
#   :needs (CLASSES…)         the OBLIGATION classes this sub's body
#                             exercises, in `Pl::Manifest`'s own class names
#                             (`:nonlocal_exit.die`, `:io`, `:regex.native`,
#                             ir-spec §10b) — task #1214, Part B item B3.
#                             ALWAYS printed, possibly `()`, because ABSENCE is
#                             the valuable half: "nothing in this sub can
#                             throw" is what lets a target omit a frame.  The
#                             one fact here that is a complete answer rather
#                             than a proof-if-present.
#   :package "P"              the package the body was COMPILED in, stated
#                             only when it is not the package of the sub's
#                             NAME (`sub K::m {...}` written in main runs in
#                             main, #4941) -- Pl::Parser::sub_code_package,
#                             the one reading both printers ask.  One of the
#                             facts the runtime READS: p-sub binds it as the
#                             package in effect while the body runs.
my %SUB_FACT = map { $_ => 1 }
  qw(:returns :wantarray-insensitive :writes-args :string-eval :captures
     :prototype :needs :attributes :package);

sub _sub_facts {
  my ($self, $sub, $body) = @_;
  my @f;
  if (my $si = $self->_cur_sub_info->{ $sub->name }) {
    push @f, ':returns', ":$si->{returns}"  if defined $si->{returns};
    push @f, ':wantarray-insensitive', 't'  if $si->{insensitive};
    push @f, ':writes-args', ($si->{writes_args} ? 't' : 'nil');
  }
  push @f, ':string-eval', 't' if $self->{_sub_str_eval}{ refaddr($sub) };
  if (my $caps = $self->{_capture_manifest}{ refaddr($sub) }) {
    my %seen;
    push @f, ':captures',
      ['list', map { cl_sym($_) } grep { !$seen{$_}++ } @$caps];
  }
  # The prototype TEXT this definition carries at run time (task #2533) — the
  # ONE reading both p-sub printers ask; the p-sub macro registers it.
  my $ptext = $self->fallback_parser->sub_proto_text($sub);
  push @f, ':prototype', Pl::ExprToCL::cl_string_datum($ptext)
    if defined $ptext;
  # The attributes it carries (task #3162) -- the same ONE reading.
  my @attrs = $self->fallback_parser->sub_attr_names($sub);
  push @f, ':attributes', ['list', map { Pl::ExprToCL::cl_string_datum($_) } @attrs]
    if @attrs;
  # The package the body runs in, where it is not the name's (#4941).
  my $code_pkg = $self->fallback_parser->sub_code_package($sub->name);
  push @f, ':package', Pl::ExprToCL::cl_string_datum($code_pkg)
    if defined $code_pkg;
  # The obligation classes, from Pl::Manifest's ONE walk applied to the body
  # the caller has just built (no second table, no second scan — rule 11).
  push @f, ':needs', ['list', Pl::Manifest::needs_of_form($body)]
    if defined $body;
  # The set is closed at THIS end too: a key added here without an ir-spec
  # entry and a runtime arm dies at the printer, not at the reader.
  for (my $i = 0; $i < @f; $i += 2) {
    die "PCL: internal -- unknown p-sub fact key '$f[$i]'; the set is: "
      . join(' ', sort keys %SUB_FACT) . "\n"
      unless $SUB_FACT{ $f[$i] };
  }
  return @f;
}

# Sub-body :void regime (task #60 — v1's wa_void_active model): bind
# *wantarray* to :void ONCE around the body instead of wrapping every
# void-position statement.  wa_void_active=1 tells every void emitter the
# ambient is already :void so it may skip its own bind (the seam's
# _ctx_wrap / funcall bind, _lower_stmt's g-match wrap); the
# tail statement restores the caller's context via *pcl-caller-wantarray*
# (bound at entry by the p-sub macro) — the leaf-level wrap in _lower_stmt.
# Without the hoist, SBCL's compiler exhausts the sweep's 1GB heap on large
# sub bodies (substr.t run_tests: 425 per-statement dynamic binds vs v1's
# 30).  A body that is a single non-compound statement has no non-tail
# statements at any depth, so the regime would be two pure-overhead dynamic
# binds per call (accessors!) — it keeps the direct per-expression scheme.
sub _lower_body_regime {
  my ($self, $stmts, $vi, $keep_nil) = @_;
  my @live = grep { ref $_ && !$_->isa('PPI::Statement::Null') } @$stmts;
  # An EMPTY body's value is the empty list (#2680).  $keep_nil: the caller
  # has consumed the body's REAL statements (the `my (…) = @_` fast paths) and
  # supplies the value itself — an empty remainder there is not an empty body.
  return ($self->_p_file_form, ['p-return-empty'])
    if !@live && !$keep_nil;
  # THE SUB BODY'S LAST STATEMENT, by identity (task #994).  A `return` there
  # is in TAIL position -- nothing stands between it and the sub frame's
  # `catch :p-return`, so its value IS the frame's value.  Recorded here
  # because POSITION is the one fact a statement cannot see about itself; the
  # Break branch below owns eligibility (no modifier, no comma list) and the
  # Kind-A gate.  `local`, so a nested sub body lowered inside this one
  # records its OWN tail and restores this one on the way out.
  local $self->{_body_tail_stmt} = @live ? refaddr($live[-1]) : undef;
  # The FILE half of the location register (task #1240): a sub BODY is one of
  # the two places the source file can change under execution (the other is a
  # file load, which the runtime handles), because the sub may be called from
  # any file.  p-sub-frame restores the caller's on the way out, so this is
  # perl's save-and-set of PL_curcop's file.
  my @file = $self->_p_file_form;
  if (@live == 0
      || (@live == 1 && !$live[0]->isa('PPI::Statement::Compound'))) {
    return (@file, $self->_lower_block($stmts, $vi, 'inherit'));
  }
  local $self->environment->{wa_void_active} = 1;
  return (@file, Pl::CLForm::ctx_bind(':void',
          $self->_lower_block($stmts, $vi, 'inherit')));
}

# Register a `my`-declared name: for the fallback machinery's my-vs-package
# decisions (`_let_bound_vars`, never shrinks — mirrors v1's accumulator) and
# for the LIVE lexical-scope set (`_live_lex`, restored at scope exit by
# _lower_scope/_lower_sub) that the nested-sub capture check reads.
sub _reg_lex {
  my ($self, @names) = @_;
  for my $n (@names) {
    # Package-qualified names are never lexicals (`my $Foo::x` is a perl
    # compile error) — registering one (e.g. `for $main::x` loop var) makes
    # the string-eval capture alist emit the raw unreadable perl-order
    # symbol.  Globals are reachable inside eval by name anyway.
    next if $n =~ /::/;
    $self->{_let_bound_vars}{$n} = 1;
    $self->{_live_lex}{$n} = 1;
    # Per-section accumulator — drives the forward-decl exclusion (a name
    # let-bound in THIS section is never defvar'd by this section; other
    # sections decide for themselves — see the parse() _seg_lex comment).
    $self->{_seg_lex}{$n} = 1;
  }
  return;
}

# Lower a Structure::Block's statements: a lexical scope — names declared
# inside stop being "live" when it closes.
sub _lower_scope {
  my ($self, $stmts, $vi, $tail_ctx) = @_;
  # Same structural recursion as _lower_block (which already silences this):
  # the per-declaration re-scan recurses once per decl statement, so a long
  # block legitimately crosses perl's depth-100 report threshold (array.t).
  no warnings 'recursion';
  my %saved     = %{ $self->{_live_lex} // {} };
  # Scope _let_bound_vars too (W3): a name declared inside this block must not
  # leak into the string-eval capture alist at a call site AFTER the block
  # closes.  _seg_lex (cumulative within the section) still guards the
  # forward-decl pass.
  my %saved_lb  = %{ $self->{_let_bound_vars} // {} };
  # Push an Environment scope frame around the block so LEXICAL PRAGMAS set by a
  # fallback-emitted statement inside the block (`no strict "subs"`) are saved
  # and restored — v1 relies on push_scope/pop_scope for this.  (`use integer`
  # / `no integer` were the first such pragma; they are REGIONS now, read at
  # each site, because a named sub body is lowered before the statement is
  # reached -- task #3781.)
  $self->environment->push_scope;
  my @forms = $self->_lower_block($stmts, $vi, $tail_ctx);
  $self->environment->pop_scope;
  # An EMPTY block whose value is read — a taken if/unless branch, a bare
  # block in tail position — is the empty list (#2680).  Asked here, at the
  # scope's ENTRY, because _lower_block recurses with an empty remainder after
  # every block's last statement.
  @forms = ($self->_empty_value_form($tail_ctx))
    if defined $tail_ctx && "$tail_ctx" eq 'inherit'
    && !grep { ref $_ && !$_->isa('PPI::Statement::Null') } @$stmts;
  $self->{_live_lex} = \%saved;
  $self->{_let_bound_vars} = \%saved_lb;
  return @forms;
}

# A named sub nested inside a block hoists to the section's definitions
# bucket, OUTSIDE any lexical `let`s — safe only when its body provably
# references no lexical LIVE at this point (a real capture, e.g. the
# `{ my $x = 0; sub X::DESTROY { $x++ } }` static-variable idiom, must fall
# back to v1, whose defvar'd my-vars make the capture work).  Conservative
# text scan; over-firing only costs the v2 lowering, never correctness.
sub _hoist_nested_sub {
  my ($self, $sub) = @_;
  # Group the live lexicals by bare name; a sub-body use gates only when its
  # canonical symbol is actually live (and is not the sub's own shadow —
  # _block_captures_name).
  my %by_bare;
  for my $var (keys %{ $self->{_live_lex} // {} }) {
    (my $bare = $var) =~ s/^[\$\@\%]//;
    $by_bare{$bare}{$var} = 1;
  }
  for my $bare (sort keys %by_bare) {
    # W5's exemption, which this sibling scan was missing (task #347): a name
    # already PROMOTED to a package-level cell is legitimately captured — the
    # hoisted sub and the in-place code share the one defvar'd box, which is
    # the whole point of the promotion.  The identical `next` guards the
    # file-lexical scan in _check_sub_captures; without it here, the
    # promotion happened and the gate fired anyway.  Per canon, as there
    # (_unpromoted_canons, #6041).
    my $open = $self->_unpromoted_canons($by_bare{$bare}) or next;
    die "Parser2 TODO: lexical '$bare' possibly captured by nested sub " . $sub->name . "\n"
      if $self->_sub_captures_name($sub, $bare, $open);
  }
  push @{ $self->{_hoisted_decls} },
    Pl::Parser::declare_sub_form($self->_sub_name_for_emission($sub->name), 1);
  push @{ $self->{_hoisted_defs} }, $self->_lower_sub($sub);
  push @{ $self->{_hoisted_def_lines} }, _def_pos($sub);
  return;
}

# Sortable source position of a statement (line major, column minor) — used
# by the #55 interleave to merge sub defs and scheduled blocks in source
# order.  Columns break same-line ties (`BEGIN { f() } sub f {…}`).
sub _src_pos {
  my ($stmt) = @_;
  my $line = $stmt->line_number   // 0;
  my $col  = $stmt->column_number // 0;
  return $line * 100000 + ($col < 100000 ? $col : 99999);
}

# The interleave key of a sub DEFINITION: the position of its body's closing
# brace -- perl installs the sub when its body is compiled, so a `use` or a
# BEGIN INSIDE the body runs before the sub exists (a BEGIN there sees
# `defined &f` false) and, here, before the sub's form is READ: a nested
# `use M qw(plan)` reserves the package's own `plan` first, and the body's
# call reads that symbol instead of one inherited from :pcl (#6003).  A
# bodyless declaration is keyed at its own position.
sub _def_pos {
  my ($sub) = @_;
  my $blk = $sub->block;
  my $end = $blk && $blk->finish;
  return _src_pos($end || $sub);
}

# `my ($a, $b) = @_;` → ['$a','$b'] | undef
#
# EXACT arity (task #138): the caller DELETES the whole statement, so a `>= 4`
# match silently deleted anything after `@_` — `my ($a) = @_, g();` lost the
# g() call entirely (perl runs it; assignment binds tighter than the comma).
# Anything longer falls through to ordinary statement lowering.
sub _extract_params {
  my ($self, $stmt) = @_;
  return undef unless $stmt && $stmt->isa('PPI::Statement::Variable');
  my @k = _strip_semi($stmt->schildren);
  return undef unless @k == 4
    && $k[0]->content eq 'my'
    && $k[1]->isa('PPI::Structure::List')
    && $k[2]->isa('PPI::Token::Operator') && $k[2]->content eq '='
    && $k[3]->isa('PPI::Token::Magic') && $k[3]->content eq '@_';
  # The fast path is POSITIONAL — the Nth name binds @_[N-1] — so a token in
  # the list that is NOT a name is not free to be ignored: dropping it shifts
  # every later name one slot LEFT.  #570: `my (undef, $x) = @_` bound $_[0],
  # and `my ($a, $h{k}) = @_` collected `$h` as a second parameter.  Decline
  # the whole shape unless the list is exactly names and commas; the statement
  # then lowers as an ordinary `my (LIST) = @_` in the body, which binds
  # placeholders and element lvalues correctly (measured: the same list with
  # any other RHS, or after any other statement, is already right).
  # Insignificant tokens (whitespace, comments) and nested parens — which perl
  # flattens — do not carry a slot and are allowed through.
  my @params;
  for my $t ($k[1]->tokens) {
    next if $t->isa('PPI::Token::Whitespace') || $t->isa('PPI::Token::Comment');
    next if $t->isa('PPI::Token::Structure') && $t->content =~ /^[()]$/;
    next if $t->isa('PPI::Token::Operator')  && $t->content =~ /^(?:,|=>)$/;
    return undef unless $t->isa('PPI::Token::Symbol') && $t->content =~ /^\$\w+$/;
    push @params, $t->content;
  }
  return undef unless @params;
  return \@params;
}

# W14: detect a contiguous LEADING run of exactly `my $scalar = shift;` at the
# top of a sub body → (\@param_names, $run_length), or () when the rewrite is
# not provably safe.  Guards (all conservative — any doubt keeps today's
# p-args-body path):
#   - each statement is `my $x = shift;` with a BARE shift — no `shift @arr`,
#     no `shift()`, no `// $default`, no modifier, nothing else in the stmt;
#   - the names are distinct (a duplicate would be an illegal CL lambda list);
#   - the REMAINDER never observes @_: bare `shift` mutated @_ (dropped the
#     first element) where `my (LIST) = @_` does not, so any later @_ / $_[i]
#     / shift / goto (forwards @_) disqualifies (wantarray rides along in the
#     shared scan — harmless over-fire);
#   - the remainder has no string eval: eval'd code can read @_ (and captures
#     lexicals by name) invisibly to the text scan.  eval-BLOCKS are fine.
sub _leading_shift_params {
  my ($self, $stmts) = @_;
  my (@params, %seen);
  my $n = 0;
  for my $s (@$stmts) {
    last unless ref $s && $s->isa('PPI::Statement::Variable');
    my @k = _strip_semi($s->schildren);
    last unless @k == 4
      && $k[0]->isa('PPI::Token::Word')     && $k[0]->content eq 'my'
      && $k[1]->isa('PPI::Token::Symbol')   && $k[1]->content =~ /^\$\w+$/
      && $k[2]->isa('PPI::Token::Operator') && $k[2]->content eq '='
      && $k[3]->isa('PPI::Token::Word')     && $k[3]->content eq 'shift';
    return () if $seen{ $k[1]->content }++;
    push @params, $k[1]->content;
    $n++;
  }
  return () unless $n;
  my @rest = @$stmts[$n .. $#$stmts];
  my $rest_txt = join("\n", map { ref $_ ? $_->content : '' } @rest);
  return () if $rest_txt =~ /\bwantarray\b/;
  return () if _body_observes_args(\@rest);
  return (\@params, $n);
}

# ---------------------------------------------------------------- blocks

# "The rest of the block goes here, at this depth": the last form of an arm
# that nests nothing (see _lower_block's loop, which takes it off again).
# Compared by address, never emitted.
our $BLK_REST = ['PCL-INTERNAL-REST-OF-BLOCK'];

# Lower a statement list to forms.  A `my` declaration NESTS the remainder of
# the block inside its `let` — scoping is a property of the tree, never of
# emitted text (the R3 fix).
#
# $tail_ctx: context of the block's LAST statement value.  A sub body passes
# 'inherit' (its tail is the sub's return value, so a tail call must see the
# CALLER's *wantarray*); everything else leaves it undef → statement position
# is void.  Threaded through `my`-let nesting and tail if/unless branches.
# ── THE STATEMENT LOCATION REGISTER (task #1240, Kind-A gate `line-track`) ──
# perl's PL_curcop: every statement records its line, and a die raised by the
# RUNTIME (`Illegal division by zero`, `Can't "last" outside a loop block`)
# reads it.  This is the ONE emission site, because _lower_block handles
# exactly one statement per recursion — $s[0] — and delegates the rest to
# itself, so one `(p-line N)` per level IS one per statement, on every path
# (a `my` that nests the remainder in a p-let, a compound, a bare block).
#
# The FILE is not written here: it changes only across a sub call or a file
# load, and writing a STRING to a global costs SBCL's gencgc card mark (4
# extra instructions), so it is written once per sub body and per file run
# bucket and restored by p-sub-frame.  See cl/pcl-runtime.lisp's register
# header for both measurements.
#
# The form is emitted only when the statement produced code: a `use` that
# lowers to nothing must not leave a bare (p-line N) behind.
sub _lower_block {
  # The arms that nest the rest of the block (a `my`, a `local`, a label) come
  # back here, one level each, and perl judges its depth-100 "Deep recursion"
  # warning at the CALL SITE's lexical scope -- so every sub on that cycle
  # carries the pragma for the call it makes.  Without it the warning fired on
  # any block of >100 `my`s during the runtime's own `pl2cl --module`
  # transpile, on a COLD module cache only -- which is every CI run (#1531).
  # Guard: Pl/t/module-transpile-quiet-01.t.
  no warnings 'recursion';
  my ($self, $stmts, $vi, $tail_ctx) = @_;
  my @s = Pl::Stmt::lowered_statements($stmts);
  return () unless @s;

  # The labels of this list after its first statement (a standalone `L:` or
  # one PPI glues onto a loop / bare block).  #2013: until a label's own
  # tagbody opens (_lower_label_stmt, _blk_compound) a `goto` to it is a
  # FORWARD goto -- registered here for ExprToCL's goto branch, which lowers
  # one with no catch around it as the announced fall-through, never as a
  # `(go)` with no tag in scope (ir-spec 6.4 "decided once").  Registered
  # BEFORE the #1747 hooks (_lower_block_1): a forward goto in the prefix of a
  # goto into a nested block names a label of THIS list that the hook's prefix
  # list does not hold (s550f).
  my @labels = @s >= 2 ? $self->_goto_labels(\@s) : ();
  local @{ $self->{_goto_fwd} //= {} }{ map { $_->[1] } @labels } = (1) x @labels;
  my $blk = { s => \@s, labels => \@labels, last_goto => _last_goto_before(\@s, \@labels) };

  # ONE ITERATION PER STATEMENT (#6720): an arm that puts nothing around the
  # rest of the block ends its forms with $BLK_REST and the loop goes on; an
  # arm that nests the rest lowers it itself (_rest_list) and ends the loop.
  my (@seg, $k);
  for ($k = 0; $k < @s; $k++) {
    my @f = $self->_lower_block_1($blk, $k, $vi, $tail_ctx);
    my $more = @f && ref $f[-1] && refaddr($f[-1]) == refaddr($BLK_REST);
    pop @f if $more;
    push @seg, \@f;
    last if !$more;
  }

  # The location registers, last statement first: a statement gets its
  # (p-line N) when IT OR ANYTHING AFTER IT in the block produced code.
  if (Pl::Passes::enabled('line-track')) {
    my $code = 0;
    for my $i (reverse 0 .. $#seg) {
      $code ||= @{ $seg[$i] } ? 1 : 0;
      next if !$code;
      my ($file, $line) = $self->environment->src_location($s[$i]);
      next if !$line;
      unshift @{ $seg[$i] }, $self->_line_directive_file_form($s[$i], $file), ['p-line', $line];
    }
  }
  return map { @$_ } @seg;
}

# The REST of a block as an arm receives it: [LIST, INDEX], the statements of
# LIST from INDEX on.  _rest_left: how many; _rest_list: a list of its own,
# for the arm that lowers them inside its form.
sub _rest_left { my ($rest) = @_; return @{ $rest->[0] } - $rest->[1] }
sub _rest_list {
  my ($rest) = @_;
  my ($s, $i) = @$rest;
  return [ @$s[$i .. $#$s] ];
}

# The index of the last statement before the last of LABELS that holds a
# `goto`, or -1: past it no goto of this block jumps FORWARD, so
# _lower_goto_wraps has nothing to wrap.
sub _last_goto_before {
  my ($s, $labels) = @_;
  return -1 if !@$labels;
  for my $i (reverse 0 .. $labels->[-1][0] - 1) {
    return $i if $s->[$i]->content =~ /\bgoto\b/;
  }
  return -1;
}

# A `# line N "FILE"` directive (s539d, #233 item 4) changes the FILE too, and
# the file register is otherwise written only at a sub body's head and a run
# bucket's: so a statement whose logical file is not the unit's writes it
# itself, and so does the first statement back in the unit's file after one
# that was not (a directive that names the unit's file again).  () for every
# statement of a file without a FILE directive.
sub _line_directive_file_form {
  my ($self, $first, $file) = @_;
  my $env  = $self->environment;
  my $unit = $env->source_file || '-';
  if ($file eq $unit) {
    my $prev = $first->can('previous_token') ? $first->previous_token : undef;
    return () unless $prev;
    my ($pfile) = $env->src_location($prev);
    return () if $pfile eq $unit;
  }
  (my $q = $file) =~ s/(["\\])/\\$1/g;
  return (['p-file', "\"$q\""]);
}

# `(p-file "…")` for THIS compilation's source, or () when the gate is off.
# The path is the one Pl::Environment already carries for die's :loc, so the
# two agree by construction.
sub _p_file_form {
  my ($self) = @_;
  return () unless Pl::Passes::enabled('line-track');
  # EVAL MODE has no file: perl calls it `(eval N)`, and the runtime's p-eval
  # sets that (a negative file id) around the whole evaluation.  Emitting a
  # (p-file "-") here would overwrite it with the placeholder.
  return () if $self->eval_mode;
  my $file = ($self->environment && $self->environment->source_file) || '-';
  $file =~ s/(["\\])/\\$1/g;      # same escaping as die's :loc (ExprToCL)
  return (['p-file', "\"$file\""]);
}

# #1747 goto into a nested block, the COMMON level: @$s is (the remainder of)
# the lowest statement list holding both a goto and its nested label (the
# _classify_nested_gotos record).  Lowering, with F a fresh entry flag and T
# the label's catch tag:
#   (let ((F nil))
#     (setf F (catch T PREFIX… nil))           ; forward gotos: a throw ends
#                                              ; the prefix with F = 1
#     (p-goto-region (F T) S_k REST…))         ; gotos inside S_k or after it:
#                                              ; a throw re-runs S_k with F = 1
# and the label's path inside S_k is lowered under _goto_disp, so with F set
# each if-chain on the path takes the branch that holds the label (earlier
# tests skipped), each earlier sibling on the path is skipped, and F is
# cleared at the label.  Fires where the prefix holds no declaration (a
# leading `my` nests the remainder and the recursion comes back here), for
# inner-only gotos where S_k is first.  Normative: ir-spec "goto into a
# nested block".
sub _goto_nested_fire {
  no warnings 'recursion';
  my ($self, $s, $vi, $tail_ctx) = @_;
  my $tab = $self->{_nested_goto} or return;
  my $par = $s->[0]->parent or return;
  my $ents = $tab->{ refaddr $par } or return;
  for my $e (sort { $a->{T}->line_number <=> $b->{T}->line_number } values %$ents) {
    next if $self->{_goto_live}{ refaddr $e->{T} };
    my ($k) = grep { $s->[$_] == $e->{k} } 0 .. $#$s;
    next unless defined $k;
    my @prefix = @$s[0 .. $k - 1];
    if ($e->{forward}) {
      next if grep { $_->isa('PPI::Statement::Variable') || $self->_is_local_stmt($_) }
              @prefix;
    }
    else {
      next if $k;
    }
    my $F   = '--pcl-goto-flag-' . $self->{_goto_flag_counter}++ . '--';
    my $tag = ':' . cl_sym('pcl-goto-' . $e->{label});
    local $self->{_goto_live}{ refaddr $e->{T} } = 1;
    local $self->{_catch_labels}{ $e->{label} } = [$tag];
    my $d = $self->{_goto_disp} //= {};
    local @{ $d->{branch} }{ map { refaddr $_ } @{ $e->{branches} } } = ($F) x @{ $e->{branches} };
    local @{ $d->{skip} }{ map { refaddr $_ } @{ $e->{skips} } } = ($F) x @{ $e->{skips} };
    local $d->{target}{ refaddr $e->{T} } = $F;
    my @out;
    push @out, ['setf', $F, ['catch', $tag, $self->_lower_block(\@prefix, $vi, undef), 'nil']]
      if @prefix;
    my @rest = $self->_lower_block([@$s[$k .. $#$s]], $vi, $tail_ctx);
    @rest = (['p-goto-region', ['list', $F, $tag], @rest]) if $e->{inner};
    return (['let', ['list', ['list', $F, 'nil']], @out, @rest]);
  }
  return;
}

# #1747, a statement list ON the label's path (see _goto_nested_fire): the
# siblings before the path statement run only when F is clear, and the label
# statement clears F.
sub _goto_dispatch_hook {
  no warnings 'recursion';
  my ($self, $s, $vi, $tail_ctx) = @_;
  my $d = $self->{_goto_disp} or return;
  if ($d->{skip}) {
    for my $i (1 .. $#$s) {
      my $F = $d->{skip}{ refaddr $s->[$i] } or next;
      return (['p-if', $F, 'nil',
               ['progn', $self->_lower_block([@$s[0 .. $i - 1]], $vi, undef)]],
              $self->_lower_block([@$s[$i .. $#$s]], $vi, $tail_ctx));
    }
  }
  if ($d->{target} && (my $F = $d->{target}{ refaddr $s->[0] })) {
    local $d->{target}{ refaddr $s->[0] } = undef;
    return (['setf', $F, 'nil'], $self->_lower_block($s, $vi, $tail_ctx));
  }
  return;
}

# May either #1747 hook fire at STMT?  (Both read tables that are empty in a
# program without a goto into a nested block.)
sub _goto_hooks_live {
  my ($self, $stmt) = @_;
  my $d = $self->{_goto_disp};
  return 1 if $d && (($d->{skip} && %{ $d->{skip} }) || ($d->{target} && %{ $d->{target} }));
  my $tab = $self->{_nested_goto} or return 0;
  my $par = $stmt->parent or return 0;
  return $tab->{ refaddr $par } ? 1 : 0;
}

# Statement K of the block BLK (_lower_block: its statements `s`, its labels,
# its last goto).  Returns the statement's forms, ending in $BLK_REST when the
# block goes on after them at the same depth.
sub _lower_block_1 {
  no warnings 'recursion';   # an arm that nests the rest recurses through _lower_block
  my ($self, $blk, $k, $vi, $tail_ctx) = @_;
  my $s     = $blk->{s};
  my $first = $s->[$k];

  # -- #1747 goto into a nested block: the common level, then the path.
  if ($self->_goto_hooks_live($first)) {
    my @s = @$s[$k .. $#$s];
    if (my @f = $self->_goto_nested_fire(\@s, $vi, $tail_ctx))   { return @f }
    if (my @f = $self->_goto_dispatch_hook(\@s, $vi, $tail_ctx)) { return @f }
  }

  if ($k <= $blk->{last_goto}) {
    my @labels = map { [$_->[0] - $k, @$_[1, 2]] } grep { $_->[0] > $k } @{ $blk->{labels} };
    my @f = $self->_lower_goto_wraps([@$s[$k .. $#$s]], $vi, $tail_ctx, \@labels);
    return @f if @f;
  }

  my $rest       = [$s, $k + 1];
  my $first_tail = $k < $#$s ? undef : $tail_ctx;

  # #364: publish the perl features this statement's string evals inherit, for
  # the (p-eval …) emission in ExprToCL.  HERE rather than in _lower_stmt
  # because the declaration paths below (`my $r = eval "…"` — the commonest
  # eval statement there is) never reach it.  Set unconditionally, so an eval
  # can only ever see its OWN site's answer -- and `local` (#5860), so a
  # statement nested in this one (a map / grep / sort block, an anon sub body)
  # lowered BEFORE an eval of this statement hands it back its answer:
  # `map { ... } eval $t` lost every site feature to the block's statement.
  local $self->fallback_parser->lex_home->{_eval_site_features} =
    $self->{_eval_features_by_stmt}{ refaddr $first };
  # #2630: and its string-eval WORDS (eval_site_cells), `local` so a nested
  # sub body lowered mid-statement hands the rest of the statement back its own.
  local $self->{_eval_site_words} = $self->{_eval_words_by_stmt}{ refaddr $first };
  $self->_publish_strict_refs($first);        # #2103, same clock

  # #1140: publish THIS region's VarAnnotator verdicts for _lower_expr to hand
  # ExprToCL (the Kind-A `local-push` rule reads the ARRAY entries).  Same two
  # places as the line above and for the same reason — the declaration paths
  # below lower expressions without reaching _lower_stmt — and `local` so a
  # nested sub body lowered mid-statement restores the enclosing region's
  # verdicts when it returns.
  local $self->{_cur_vi} = $vi;

  # The statement's KIND -- Pl::Stmt::classify, the one reader of statement
  # shape (s533a, C1) -- and its block-level arm.  The REFUSAL facts
  # (_stmt_refusal) are checked HERE as well as in _lower_stmt: a statement
  # PPI builds only under a feature PCL does not lower (`defer`, the class
  # syntax, §52 §53) or one holding a `local` term no lowering reaches
  # (#3370) must be refused before the declaration / package / sub arms,
  # which never reach _lower_stmt (`field $v` is a Variable).
  my $rec = Pl::Stmt::classify($first, refusal => $self->_stmt_refusal($first));
  my $arm = $Pl::Parser2::BLOCK_ARM{ $rec->{kind} }
    or die "Parser2: no block arm for statement kind '$rec->{kind}'\n";
  return $self->$arm($rec, $first, $rest, $vi, $tail_ctx, $first_tail);
}

# The block-level forward-goto wraps (a standalone label among these
# statements and the gotos that reach it); () when none fires.
# -- #63 forward `goto LABEL` to a standalone label among these statements:
# a lexical `(go)` cannot reach a tag whose tagbody opens LATER, and Perl
# allows the goto to sit inside a map/grep block (a pseudo-block the jump
# may leave) — i.e. inside a LAMBDA here, where only a dynamic transfer
# works.  Lowering: wrap the statements before the label in
# (catch :pcl-goto-LBL …) falling through to the label point, and lower
# every `goto LBL` in that prefix as (throw :pcl-goto-LBL nil) — the
# `_catch_labels` registry on this object (ExprToCL's goto branch reads it
# through the seam parser's lex_home) is `local`ized around the prefix
# lowering so backward
# gotos (in the tagbody remainder) keep the lexical (go).  Only the FIRST
# standalone label of the list is considered (a later label's prefix
# would cross this one's tagbody; the recursion inside the tagbody
# re-scans).  The wrap is skipped when the prefix holds a declaration or a
# `local` the hoist cannot take (its let/save-restore scope must enclose the
# label, which the catch would cut); a goto left outside every catch is then
# lowered by ExprToCL as the ANNOUNCED fall-through (the _goto_fwd registry,
# #2013), never as a `(go)` with no tag.  A label PPI glues onto a loop or a
# bare block is a target like a standalone one (the loop statement opens its
# own segment; _blk_compound re-runs it on a backward goto).
sub _lower_goto_wraps {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $s, $vi, $tail_ctx, $labels) = @_;
  my @s = @$s;
  # The labels in order ([index, name, glued], _goto_labels).  The first
  # drives the classic single-label wraps below; the full list drives the
  # #252 general wrap.
  my @labels = @$labels;
  my ($k, $lbl) = @labels ? @{ $labels[0] } : ();
  if (defined $k && $lbl =~ /^\w+$/) {
    my @prefix = @s[0 .. $k - 1];
    my $has_goto = grep { Pl::Stmt::mentions_goto($_, $lbl) } @prefix;
    # A goto in this prefix to a LATER label needs the #252 general wrap
    # below: the single-label wraps open no catch for that label, so its
    # goto would lower to a lexical (go) with no tag in scope.
    my $cross = 0;
    if (@labels > 1) {
      PFX: for my $p (@prefix) {
        for my $j (1 .. $#labels) {
          if (Pl::Stmt::mentions_goto($p, $labels[$j][1])) { $cross = 1; last PFX; }
        }
      }
    }
    my $scope_stmt = grep {
      Pl::Stmt::opens_scope($_)
    } @prefix;
    if (!$cross && $has_goto && !$scope_stmt) {
      my $tag = ':' . cl_sym('pcl-goto-' . $lbl);
      my @pre_forms = do {
        local $self->{_catch_labels}{$lbl} = $tag;
        $self->_lower_block(\@prefix, $vi, undef);
      };
      return (['catch', $tag, @pre_forms],
              $self->_lower_block([@s[$k .. $#s]], $vi, $tail_ctx));
    }
    # Decl-hoist variant (#126, t/test.pl watchdog): the prefix DOES contain
    # declarations, whose let scope must survive past the label (the plain
    # catch-wrap would cut it).  When every one of them is a simple
    # single-scalar `my $x [= INIT];` (no local, no modifiers, no self-init,
    # no re-declaration), pre-bind them all as nil boxes in ONE let around
    # both the catch and the label point — v1's flat-decl model, structured —
    # and lower each decl in place as its bare assignment (the
    # _goto_hoisted flag, consulted by the Statement::Variable branch).  A
    # goto that jumps over a hoisted decl leaves its box nil = undef,
    # perl's jumped-over-my behaviour (since #2013 every `my` shape:
    # _goto_hoist_decls).
    elsif (!$cross && $has_goto) {
      my $hoist = $self->_goto_hoist_decls(\@prefix);
      my @hoist = $hoist ? @$hoist : ();
      if (@hoist) {
        my $tag = ':' . cl_sym('pcl-goto-' . $lbl);
        my @pre_forms = do {
          local $self->{_catch_labels}{$lbl} = $tag;
          local $self->{_goto_hoisted} = { map { $_ => 1 } @hoist };
          $self->_lower_block(\@prefix, $vi, undef);
        };
        my $vi2 = { %$vi, map { $_ => { unboxable => 0 } } @hoist };
        return (_decl_let([map { _decl_fresh($_, $vi) } @hoist],
                 ['catch', $tag, @pre_forms],
                 $self->_lower_block([@s[$k .. $#s]], $vi2, $tail_ctx)));
      }
    }
    # -- #252 GENERAL forward-goto shape (Text::Balanced's _match_tagged):
    # several standalone labels and gotos that CROSS an intervening label.
    # Preconditions: label names distinct, every goto to every label is
    # strictly FORWARD (textually before its label statement), and NO
    # top-level declaration/local before the LAST label.  Declarations do
    # not defeat the branch — a leading `my`/`local` is consumed by its
    # ordinary statement branch, which NESTS the block remainder (labels
    # included) inside its let/save-restore and recurses back here, so the
    # declaration's scope encloses every segment and this branch fires at
    # the level where only code remains.  (A decl BETWEEN labels would need
    # cross-catch hoisting — rare, still gated below; a goto that jumps
    # over a declaration keeps the classic #126 single-label hoist.)
    # Lowering: nest catches so the catch for EACH label encloses
    # everything before that label:
    #   (catch :L3 (catch :L2 (catch :L1 P0…) P1…) P2…) P3…
    # A (throw :Li) from any depth in any earlier segment unwinds to Li's
    # catch, whose next sibling form is Li's segment — exactly perl's jump
    # — and normal completion falls through the segments in source order.
    # The block value is the LAST segment's tail.  Backward or mixed gotos
    # never fire this branch; they keep the classic tagbody machinery.
    if (@labels && !grep { $_->[1] !~ /^\w+$/ } @labels) {
      my %ln;
      my $dup = grep { $ln{ $_->[1] }++ } @labels;
      my ($backward, $any_goto) = (0, 0);
      LBL: for my $L (@labels) {
        my ($idx, $name) = @$L;
        for my $j (0 .. $#s) {
          # a goto INSIDE a glued label's own loop re-runs it: backward
          next if $j == $idx && !$L->[2];
          next unless Pl::Stmt::mentions_goto($s[$j], $name);
          if ($j >= $idx) { $backward = 1; last LBL; }
          $any_goto = 1;
        }
      }
      my $decl_stmt = grep {
        Pl::Stmt::opens_scope($_)
      } @s[0 .. $labels[-1][0] - 1];
      # #2287: declarations before the last label are HOISTED when they
      # are all in the #126 subset (core File::Copy's `copy`: `my $from_h;
      # if (…) { open … or goto fail_open1 } … my $to_h; …` — without the
      # hoist this level declined, `my $from_h` nested the remainder, and
      # the catches opened one level down, AFTER the first goto, which then
      # lowered to a bare (go) with no tag).  The let opens around the
      # whole catch nest; each decl lowers in place as its assignment.
      my $ghoist = $decl_stmt
        ? $self->_goto_hoist_decls([ @s[0 .. $labels[-1][0] - 1] ]) : [];
      if (!$dup && !$backward && $any_goto && $ghoist && (@$ghoist || !$decl_stmt)) {
        my @gh = @$ghoist;
        my $gvi = @gh ? { %$vi, map { $_ => { unboxable => 0 } } @gh } : $vi;
        my @tags = map { ':' . cl_sym('pcl-goto-' . $_->[1]) } @labels;
        my (@segs, $start);
        $start = 0;
        for my $L (@labels) {
          push @segs, [ @s[$start .. $L->[0] - 1] ];
          $start = $L->[0] + ($L->[2] ? 0 : 1);   # a glued label keeps its loop
        }
        push @segs, [ @s[$start .. $#s] ];
        my ($wrap, @tail_forms);
        {
          local @{ $self->{_catch_labels} }{ map { $_->[1] } @labels } = @tags;
          local $self->{_goto_hoisted} = @gh ? { map { $_ => 1 } @gh } : $self->{_goto_hoisted};
          $wrap = ['catch', $tags[0], $self->_lower_block($segs[0], $gvi, undef)];
          $wrap = ['catch', $tags[$_], $wrap,
                   $self->_lower_block($segs[$_], $gvi, undef)]
            for 1 .. $#labels;
          @tail_forms = $self->_lower_block($segs[-1], $gvi, $tail_ctx);
        }
        return ($wrap, @tail_forms) if !@gh;
        return (_decl_let([map { _decl_fresh($_, $vi) } @gh],
                         $wrap, @tail_forms));
      }
    }
  }
  return ();
}

# The goto TARGETS among a statement list's statements after the first, in
# order, as [index, name, glued]: every standalone label, and a label PPI
# glues onto a loop / bare block when its block's text holds a `goto` to it
# (a loop label that only `next` / `last` name is no goto target; the text
# test is made once per label statement).
sub _goto_labels {
  my ($self, $s) = @_;
  my @labels;
  for my $i (1 .. $#$s) {
    next unless $s->[$i]->isa('PPI::Statement::Compound');
    my $r = Pl::Stmt::classify($s->[$i]);
    next unless defined $r->{label};
    if ($r->{kind} eq 'label') { push @labels, [$i, $r->{label}, 0]; next }
    my $hit = $self->{_glued_goto}{ refaddr $s->[$i] } //= do {
      my $p = $s->[$i]->parent;
      ($p && Pl::Stmt::mentions_goto($p, $r->{label})) ? 1 : 0;
    };
    push @labels, [$i, $r->{label}, 1] if $hit;
  }
  return @labels;
}

# The block-level arm per Pl::Stmt kind (each receives the record, the
# statement, the block remainder and the contexts).
our %BLOCK_ARM = (
  refused   => '_blk_refused',
  local     => '_blk_local',
  decl      => '_lower_decl_stmt',
  scheduled => '_blk_sched',
  use       => '_blk_sched',
  end       => '_blk_end',
  sub       => '_lower_named_sub_stmt',
  package   => '_lower_package_stmt',
  label     => '_lower_label_stmt',
  compound  => '_blk_compound',
  expr      => '_blk_expr',
  return    => '_blk_expr',    # a `my` in its modifier condition (#4304)
  loopctl   => '_blk_expr',
);

# A refused statement (Pl::Stmt kind refused): its perl-shaped run-time die.
sub _blk_refused {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  return (raw($self->fallback_parser->refused_statement_form($first, $rec->{why})),
          $BLK_REST);
}

# `local …;` (Pl::Stmt kind local, sub-kind lk from Pl::Stmt::local_shape).
# -- local …;  → the structured `local` lowering (_lower_local): the opened
# save/restore scope(s) wrap the lowered block remainder.  Standalone
# `delete local $h{k};` is a plain PPI::Statement with the same
# scope-to-block-end behaviour — same route.
sub _blk_local {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  return $self->_lower_local($first, _rest_list($rest), $vi, $tail_ctx, $rec);
}

# BEGIN / END / … (kind scheduled) and use / no / require (kind use).
# -- BEGIN/END/CHECK/… blocks: v1's p-BEGIN goes to the definitions bucket,
# then the #55 assembly interleaves it with the sub defs at its source
# position, so a BEGIN sees exactly the subs defined above it — perl-correct
# by construction (sub-existence introspection: chdir.t).
# -- use/require/no: whole-statement fallback through the ORIGINAL parser,
# but their definitions join the SAME source-ordered compile-time stream as
# BEGIN blocks and sub defs (the #55 interleave, sched => 1).  Perl runs
# use and BEGIN in source order; the plain route sent a use's definitions
# to _captured_decls (the section HEAD), hoisting EVERY use above EVERY
# earlier BEGIN — which inverted the %INC-seeding idiom
# `BEGIN { package My::X; $INC{'My/X.pm'} = 1 }  use My::X;`
# (Role-Tiny role-basic-basic.t) and violates the compile-stream invariant
# of docs/declaration-ordering-fix-plan.md.
sub _blk_sched {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  return ($self->_fallback_stmt($first, sched => 1),
          $BLK_REST);
}

# __END__ / __DATA__ (kind end).
# -- __END__/__DATA__: whole-statement fallback (declarations hoisted).
sub _blk_end {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  return ($self->_fallback_stmt($first), $BLK_REST);
}

# The DECLARATION statement (Pl::Stmt kind decl: my / our / state).
# -- #3431: an expression-embedded `my` in a DECLARATION's initializer
# (`my $l = X->n(my $t)` in a loop body) declares for the rest of the
# enclosing block exactly as it does in a plain statement — the SAME let
# (_embedded_my_let), opened around the whole declaration + remainder; the
# declaration's own arm below then binds `$l` inside it.  Re-entry is
# bounded: _reg_lex marks the names let-bound, so the filter drops them.
# -- my $x [= INIT];  → (let (($x …)) rest...)
sub _lower_decl_stmt {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # A PROMOTED chained / embedded declarator of this declaration (`my $S =
  # my $F = 0`: the span pass's mangled `$F__file__N`, #4425) binds no `let`.
  my @pre = $self->_emb_promoted_cells($first);
  return (@pre, $self->_lower_decl_stmt_kinds($rec, $first, $rest, $vi, $tail_ctx, $first_tail));
}

# A DECLARED REFERENCE (task #332; docs/ir-spec.md "declared references"):
# `DECL \X ...` with DECL `my` or `our` -- perl DEFINES `my \X` as `\my X`
# (perlref "Declaring a Reference to a Variable").  Returns the statement's
# declarator word, or undef.
sub _declared_ref_decl {
  my ($stmt) = @_;
  my @k = Pl::Stmt::strip_semi($stmt->schildren);
  return undef unless @k >= 2 && $k[0]->isa('PPI::Token::Word')
    && $k[0]->content =~ /\A(?:my|our)\z/
    && Pl::PExpr::TokenUtils::declared_ref_cast($k[1]);
  return $k[0];
}

# THE DESUGAR: `DECL \X = RHS` is lowered as the expression `\DECL X = RHS`
# -- the spelling that already works (the `\`-cast place, refaliasing's alias
# dispatch; the LIST arm for `\my (LIST)`) -- with a `my`'s names let-bound
# as an expression-embedded `my` binds them (the binder declared them through
# TokenUtils::declarator_operand).  One token run handed to the ONE
# expression lowering, in the order perl reads it; the document is not
# changed.  An `our` declares package variables: no let.
sub _lower_declared_ref {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $first, $rest, $vi, $tail_ctx, $decl_tail) = @_;
  my @k = Pl::Stmt::strip_semi($first->schildren);
  my @expr = ($k[1], $k[0], @k[2 .. $#k]);
  my $body = sub {
    ($self->_lower_expr(\@expr, $first, $decl_tail ? 'inherit' : ':void'),
     $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)) };
  return $body->() if $k[0]->content ne 'my';
  my @names = map { $_->[1]->content }
              grep { $_->[0] == $k[0] } _decl_syms_under($first, words => q{my}, plain => 1);
  my @f = $self->_embedded_my_let($first, $vi, \@names, $body);
  return @f if @f;
  die "PCL: unsupported declared reference (a named sub shares the name): "
    . $first->content . "\n";
}

sub _lower_decl_stmt_kinds {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # Re-entry is bounded by the STATEMENT: inside its own let the declaration
  # lowers on (_emb_let_open), never by "the name is let-bound" -- an
  # embedded `my` SHADOWING an outer lexical of the same name declares a new
  # variable (#4625: `my $in; …; { my $l = L->new(my $in) }` wrote the
  # OUTER `$in`, IO-Compress's LexFile croaked "NO!!!!").
  if (!$self->{_emb_let_open}{ refaddr $first }) {
    local $self->{_emb_let_open}{ refaddr $first } = 1;
    my @emb = $self->_decl_init_embedded_my_names($first);
    if (@emb) {
      my @f = $self->_embedded_my_let($first, $vi, \@emb, sub {
                $self->_lower_block([$first, @{ _rest_list($rest) }], $vi, $tail_ctx) });
      return @f if @f;
    }
  }
  # A declaration in TAIL position (last statement of a value-position
  # block: sub body, embedded map/grep/sort/eval block, do{}, eval-mode)
  # must yield its statement value — perl's `sub f { my $x = 5 }` returns
  # 5.  Branches whose last form is the assignment (p-my-=/p-array-=/…
  # return the place) are already correct; the ones that bury the init in
  # the let BINDING (unboxable, self-init) or have no init append the
  # declared variable itself.  File top-level passes tail_ctx=undef, so
  # statement-position bytes are untouched.
  my $decl_tail = !_rest_left($rest) && defined $tail_ctx;
  # -- my \$x = REF;  my \($a, $b) = LIST;  our \@o = REF;  (task #332)
  return $self->_lower_declared_ref($first, $rest, $vi, $tail_ctx, $decl_tail)
    if _declared_ref_decl($first);
  # -- state $x [= INIT];  (renamed to $x__state__N by _rename_state_vars)
  #    → hoisted cell defvar (+ raw once-flag defvar) and v1's exact
  #    guarded-init shape in place; the bare cell is the statement value
  #    (`sub { state $n }` returns undef via the nil box).
  my $d = Pl::Stmt::decl_shape($first);
  if ($d->{decl} eq 'state') {
    return $self->_lower_decl_state($d, $first, $rest, $vi, $tail_ctx, $decl_tail);
  }
  my $our = $d->{decl} eq 'our'
    ? $self->_lower_our_decl($first, $decl_tail ? $tail_ctx : undef) : undef;
  if ($our) {
    # A no-init `our` in TAIL position still has a value in perl — the
    # declared variable, read in the tail's context (probed: `our $A` → 5,
    # `our ($C,$D)` → 2, `our @E` → 2, `our %H` → 1).  _lower_our_decl
    # contributes no form for that shape (the defvar is a declaration), so
    # append the read.  Statement position appends nothing, so emission
    # outside an eval tail is byte-identical.  (Task #227: v1 answered this
    # shape with the emitted variable NAME — a silent-wrong.)
    # (re-read AFTER the lowering above, as before: the tokens are its)
    my $od = Pl::Stmt::decl_shape($first);
    push @$our, $self->_lower_expr([@{ $od->{rest} }], $first, 'inherit')
      if $decl_tail && $od->{nsk} == 2;
    return (@$our, $BLK_REST);
  }
  return $self->_lower_decl_scalar($d, $first, $rest, $vi, $tail_ctx, $decl_tail)
    if $d->{decl} eq 'my-scalar';
  # -- my VAR <non-'=' trailing>;  (`my $aa, $bb, $cc;` / `my $a . $foo;` /
  #    `my @raw, @upgraded, @utf8;`)
  #    Perl declares ONLY the first variable and evaluates the rest as an
  #    ordinary (void) expression whose first operand is the fresh lvalue; the
  #    other names are package vars (it warns "Parenthesize").  Lower as a
  #    `my VAR` let + the whole `VAR <trailing>` expression discarded.  Keep a
  #    SCALAR BOXED in the remainder (a later `$x = …` must not hit the setf
  #    raw-slot path — VarAnnotator may have marked it unboxable); a container
  #    binds the same fresh container `my @a;` alone binds.
  #    The container spelling was a `Parser2 TODO: unsupported declaration`
  #    refusal until s393/#314 — one predicate too narrow, and it was
  #    opbasic/cmp.t's whole file (12078 rows) in the companion suite.
  if ($d->{decl} eq 'my-lead') {
    my $sname = $d->{name};
    $self->_reg_lex($sname);
    my $vi2 = { %$vi, $sname => { unboxable => 0 } };
    return (_decl_let([_decl_fresh($sname, $vi)],
             $self->_lower_expr([@{ $d->{rest} }], $first, ':void'),
             $self->_lower_block(_rest_list($rest), $vi2, $tail_ctx),
             ($decl_tail ? (cl_sym($sname)) : ())));
  }

  # -- my @a / my %h / my (LIST) [= INIT];  → fresh containers in a let,
  # the assignment lowered by the ORIGINAL expression machinery (v1 parses
  # the whole `my … = …` statement as an expression and produces the
  # p-array-= / p-hash-= / p-list-= form — same path as Parser.pm's
  # _process_variable_statement).  All these vars stay boxed/containers.
  # `my ();` declares nothing.  It is legal Perl and a no-op — perl #113554,
  # and my.t asserts `eval "my ()"` leaves $@ EMPTY, so refusing it is not an
  # option once the v1 fallback is gone (task #227).  No binding, no form; in
  # tail position the value is the EMPTY LIST — emitted as the `(progn)` a
  # bare `()` already lowers to, which yields 0 elements in list context and
  # undef in scalar.  `(p-undef)` would wrongly be a 1-element list (the same
  # trap the bare `return;` lowering documents above) and `(vector)` an empty
  # ARRAY ref; both were measured against perl before settling here.  Must
  # precede _multi_decl, which reports an empty name list as "unsupported".
  if ($d->{decl} eq 'my-empty') {
    return (($decl_tail ? ('(progn)') : ()), $BLK_REST);
  }
  # `my (undef) = RHS` / `my (undef, undef) = RHS` — a declaration list that
  # declares NO NAME.  Legal and idiomatic perl ("consume and ignore"), and
  # NOT the `my ()` no-op above: nothing is declared, but the RHS is still a
  # list assignment and is EVALUATED — once, in LIST context (probed vs perl
  # 5.40.3: the RHS sub reports wantarray true and is called exactly once).
  # So the lowering is the statement MINUS nothing: the whole `my (undef) =
  # RHS` run goes through the expression machinery exactly as the multi-decl
  # branch below does for `my (undef, $x) = RHS` (#570's shape) — the only
  # difference there is the `let` of the names, and there are none.  Without
  # this arm `_multi_decl` reports "no names" and the die below took the
  # WHOLE FILE (#610).
  if ($d->{decl} eq 'my-noname') {
    return ($self->_lower_expr([@{ $d->{sk} }], $first), $BLK_REST);
  }
  return $self->_lower_decl_list($d, $first, $rest, $vi, $tail_ctx, $decl_tail);
}

# `state NAME [= INIT];` (Pl::Stmt decl_shape: state).
sub _lower_decl_state {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $d, $first, $rest, $vi, $tail_ctx, $decl_tail) = @_;
  my $name = $d->{name};
  # The CL spelling of the state cell, once: a non-ASCII name is
  # pipe-quoted (#418) and the DECLARATION, the guarded init and every
  # read of the cell have to agree on it.
  my $cl   = cl_sym($name);
  my $kind = $self->{_state_renamed}{$name}
    or die "Parser2 TODO: unrenamed state declaration: " . $first->content . "\n";
  # Register the eval-capture pair HERE, not at rename time: visibility
  # starts at the decl statement (perl: `state $x` masks from its
  # declaration on, so an eval lexically before it resolves the outer
  # name), and _lower_sub's restore ends it with the sub (s418, #401).
  if (my $orig = $self->{_state_eval_capture_orig}{$name}) {
    $self->{_eval_state_captures}{$orig} = $name;
  }
  push @{ $self->{_captured_decls} },
    _decl_cell($cl, _fresh_container($name), $name);
  my @forms;
  if ($kind eq 'init') {
    my $flag = cl_sym($name . '__init');
    # The init flag is the compiler's, no perl variable: no glob (#3695).
    push @{ $self->{_captured_decls} }, _decl_cell($flag, 'nil', undef, ':lexical', 't');
    # Scalar: guarded box-set.  Container (@x/%x): the whole assignment
    # `@x__state__N = LIST` through the expression seam — v1 emits the
    # p-array-= / p-hash-= form (same path the my-container branch uses).
    #
    # #138: only the ASSIGNMENT is once-guarded, so a below-assignment
    # tail (`state $s = 1, f();`) must sit OUTSIDE the guard and run on
    # every call.  Unlike the `my` decl, this one cannot hand the whole
    # run to PExpr — the guard has to be interposed between head and tail
    # — so it splits, and _lowprec_split_safe decides whether the comma is
    # ours or a parenless list operator's.
    # When the comma is AMBIGUOUS (a parenless list operator may own it —
    # `state $c = \substr $tintin, $x, 1`, state.t) the split is declined
    # and the whole run stays the initializer, exactly as before: that is
    # right whenever the operator really does own the comma, which is the
    # only shape seen in practice.  The residual (`state $s = f 1, $t = 2`)
    # needs PExpr's arity knowledge to resolve and is recorded in #138.
    my ($tail_op, @tail_toks) = ($d->{tail_op}, @{ $d->{tail} || [] });
    my $assign = $name =~ /^\$/
      ? ['box-set', $cl, $self->_lower_expr([@{ $d->{init} }], $first, undef, 1)]
      : $self->_lower_expr([@{ $d->{rest} }], $first);
    push @forms, ['unless', $flag, $assign, ['setf', $flag, 't']];
    if (defined $tail_op) {
      # `,`/`=>`: the tail is a separate statement — the cell is the head's
      # value, the tail runs unconditionally and supplies the statement
      # value.  `or`/`and`/`xor`: the tail is CONDITIONAL on the cell's
      # current value (perl re-tests it on every call, init or not).
      my $tail = $self->_lower_expr(\@tail_toks, $first,
                                    ($decl_tail ? () : ':void'));
      if ($tail_op =~ /^(?:or|and|xor)$/) {
        return (['p-' . $tail_op, ['progn', @forms, $cl], $tail],
                $BLK_REST);
      }
      # In TAIL position the comma expression is the sub's return value,
      # and a comma yields BOTH operands in list context — the same shape
      # PExpr emits for a bare `A, B` tail statement.
      if ($decl_tail) {
        return (['if', '*wantarray*',
                 ['vector', ['progn', @forms, $cl], $tail],
                 ['progn', @forms, $cl, $tail]],
                $BLK_REST);
      }
      return (@forms, $tail, $BLK_REST);
    }
  }
  push @forms, $cl;
  return (@forms, $BLK_REST);
}

# `my $x [= INIT | if/unless COND];` (Pl::Stmt decl_shape: my-scalar).
sub _lower_decl_scalar {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $d, $first, $rest, $vi, $tail_ctx, $decl_tail) = @_;
  my ($name, $init, $declmod_cond) = @$d{qw(name init declmod)};
  # Decl-level modifier (`my $x if @_;`): evaluate the condition for its
  # side effects, in void, BEFORE the let (the outer $x is what it sees).
  my @declmod_eval = $declmod_cond
    ? ($self->_lower_expr($declmod_cond, $first, ':void')) : ();
  # A LOOP modifier on the init (#3375): the loop first, in the OUTER scope,
  # then the declaration as if it had no init (see _decl_loop_modifier).
  if ($name && defined $init
      && _modifier_needs_fallback($d->{init_mod})) {
    push @declmod_eval, $self->_decl_loop_modifier($first, $vi);
    $init = undef;
  }
  # -- `my $x = A, B;` / `my $x = A or B;` (task #138).  Assignment binds
  # TIGHTER than `,`/`=>`/`or`/`and`/`xor`, so the tail is NOT part of the
  # init — perl runs `(my $x = A), B`, leaving $x = A.  Splitting the tokens
  # here would mean re-deciding the parenless list-operator ambiguity
  # (`my $c = h 1, 2` DOES pass both args to h), and that knowledge lives in
  # PExpr — so hand the WHOLE `$x = …` run to the expression machinery, the
  # same move the `$x = RHS` statement fast path makes via
  # _tail_below_assign_prec, and the same shape the `my $x <non-'='
  # trailing>` branch below already uses.  The declaration then contributes
  # only the (boxed) binding.  $x stays BOXED in the remainder: a comma/or
  # write is not a native-root arithmetic event, so no raw slot is lost.
  my ($lowprec_run, $selfref_run);
  if (defined $init && $d->{tail} && !$d->{init_mod}) {
    # Self-referencing init (`my $x = $x, …`): the run is lowered INSIDE the
    # fresh let below, where $x already denotes the new nil box, so the RHS
    # would read the binding instead of the shadowed outer one.  Flag it —
    # the `if ($name)` branch below re-routes the shapes it can (#298) and
    # refuses the rest.  (Unlike the $self_init text scan further down, where
    # an over-fire is harmless, a false positive here costs the whole file,
    # so NON-INTERPOLATING literals are excluded: sprintf2.t's
    # `my $s = sprintf '%*2$s', "abc", $i` has `$s` inside a single-quoted
    # format, and perl does not read it.)
    $selfref_run = $self->_init_reads_scalar($init, $name);
    # The two paths that return BEFORE that branch bind no `let` of their
    # own (a promoted cell / a goto-hoisted box), so the re-route has nothing
    # to move the init into: they keep the refusal.
    die "Parser2 TODO: self-referential my-init with a below-assignment tail: "
      . $first->content . "\n"
      if $selfref_run
      && ($self->{_file_lex_renamed}{$name}
          || ($self->{_goto_hoisted} && $self->{_goto_hoisted}{$name}));
    $lowprec_run = [@{ $d->{rest} }];
  }
  if ($name && $self->{_file_lex_renamed}{$name}) {
    # W5: a captured file lexical, rewritten to a fresh package-level name —
    # lower as `our` does: a defvar'd box hoisted to the section top (so the
    # hoisted named sub that captures it sees the same special symbol) plus a
    # plain package-var assignment in place.  No let, not let-bound.
    $self->_push_promoted_cells([$name], (defined $init || $lowprec_run));
    # Register AFTER the assignment: the decl's own RHS (incl. an eval in
    # it) still resolves the original name to the OUTER variable.
    my @reg = $self->_eval_reach_promoted($name);
    return (@declmod_eval,
            $self->_fresh_cell_wrap([$name],
              ($lowprec_run
                ? ($self->_lower_expr($lowprec_run, $first, ':void'))
                : defined $init
                  ? (['p-scalar-=', cl_sym($name), $self->_lower_expr($init, $first, undef, 1)]) : ()),
              @reg,
              ($decl_tail ? (cl_sym($name)) : ()),
              $self->_rest_in_cells([$name], $rest, $vi, $tail_ctx)));
  }
  if ($name && $self->{_goto_hoisted} && $self->{_goto_hoisted}{$name}) {
    # #126 decl-hoist: the binding was pre-opened by the forward-goto
    # catch-wrap's outer let (a nil box) — emit only the assignment here.
    # The name stays BOXED for the whole remainder (the binding cannot
    # carry a raw verdict); the wrap's selection already refused
    # modifiers, self-init, and re-declaration.
    $self->_reg_lex($name);
    my $vi2 = { %$vi, $name => { unboxable => 0 } };
    return (@declmod_eval,
            ($lowprec_run
              ? ($self->_lower_expr($lowprec_run, $first, ':void'))
              : defined $init
                ? (['p-my-=', cl_sym($name), $self->_lower_expr($init, $first, undef, 1)]) : ()),
            $self->_lower_block(_rest_list($rest), $vi2, $tail_ctx));
  }
  if ($name) {
    # A postfix modifier on the init (`my $c = shift if @_ > 1`): Perl declares
    # $c ALWAYS and makes the ASSIGNMENT conditional (undef when the cond is
    # false; re-bound fresh each call, which a fresh boxed let already gives).
    # Split the modifier off the init; while/until/for/foreach → whole-stmt v1.
    my ($imod, $icond);
    if (defined $init) {
      (my $iexpr, $imod, $icond) = @$d{qw(init_expr init_mod init_cond)};
      $init = @$iexpr ? $iexpr : undef if defined $imod;
    }
    if ($imod && _modifier_needs_fallback($imod)) {
      return ($self->_fallback_stmt($first), $BLK_REST);
    }
    # Self-referencing init (`my $i = $i;` / `my $s = "$s-x";`): the RHS must
    # read the OUTER (shadowed) variable.  The boxed emission runs p-my-=
    # INSIDE the new let, where $i already refers to the fresh nil box — so
    # move the init into the let BINDING (a CL let init-form is evaluated in
    # the OUTER environment) via (p-box-init INIT).  Lower the init BEFORE
    # _reg_lex so the fallback sees the outer scope's registration state.
    # Text-scan over-fire is harmless: p-box-init is semantically identical
    # to (make-p-box nil)+(p-my-=).  (The unboxable raw-slot path below is
    # already correct — its init sits in the let binding.)  Combined with a
    # modifier, `my $x = $x if C` is perl-undefined behaviour — not handled.
    my $self_init;
    if (defined $init && !$imod
        && Pl::Stmt::text_mentions($init, $name)) {
      $self_init = ['p-box-init', $self->_lower_expr($init, $first, undef, 1)];
    }
    # #298: a self-referential init whose only depth-0 low-prec token is a
    # LIST-OPERATOR argument separator (`my $c = bless $c, "C3"`) has no
    # statement tail at all — and PExpr, which owns that ambiguity, is the
    # only thing that can say so.  Ask it: lower the run HERE, still in the
    # outer scope (before _reg_lex), so every `$c` in it denotes the
    # SHADOWED variable perl reads.  If the answer is exactly one assignment
    # to $name, there was no tail, and its RHS goes into the p-box-init let
    # binding — the same shape the no-tail path above builds.  Anything else
    # is a genuine `my $x = A, B` whose tail must run inside the new
    # binding, which this shape cannot express: refuse, as before.
    # (Lowered exactly once either way — PExpr's cleanup mutates the shared
    # tokens destructively, so a speculative re-lowering is not available.)
    if ($lowprec_run && $selfref_run) {
      my $rhs = _sole_assign_rhs($self->_lower_expr($lowprec_run, $first), $name);
      die "Parser2 TODO: self-referential my-init with a below-assignment tail: "
        . $first->content . "\n" if !defined $rhs;
      $self_init = ['p-box-init', $rhs];
      $lowprec_run = undef;
    }
    $self->_reg_lex($name);
    # #138: the whole `$x = A, B` run as one expression inside the fresh
    # boxed binding — see the $lowprec_run note above.  In tail position the
    # expression IS the sub's return value and must see the CALLER's context
    # ('inherit'): `sub f { my $t = 1, $u = 2 }` returns 2 in scalar context
    # but the LIST (1, 2) in list context, because the comma operator does.
    if ($lowprec_run) {
      my $vi2 = { %$vi, $name => { unboxable => 0 } };
      return (@declmod_eval,
              _decl_let([_decl_entry($name, ':box', '(make-p-box nil)', $vi)],
               $self->_lower_expr($lowprec_run, $first,
                                  ($decl_tail ? 'inherit' : ':void')),
               $self->_lower_block(_rest_list($rest), $vi2, $tail_ctx)));
    }
    # A conditional init MUST keep $c boxed (the assignment writes through the
    # box; a false cond leaves it undef) — never the unboxable raw-slot path.
    if (!$imod && $vi->{$name} && $vi->{$name}{unboxable}) {
      my $initform = defined $init ? $self->_lower_expr($init, $first, undef, 1) : '(p-undef)';
      $initform = _wrap_freeze($vi->{$name}, $name, $initform);
      return (@declmod_eval,
              _decl_let([_decl_entry($name, _slot_class($vi->{$name}), $initform, $vi)],
               $self->_lower_block(_rest_list($rest), $vi, $tail_ctx),
               ($decl_tail ? (cl_sym($name)) : ())));
    }
    if ($self_init) {
      return (_decl_let([_decl_entry($name, ':box', $self_init, $vi)],
               $self->_lower_block(_rest_list($rest), $vi, $tail_ctx),
               ($decl_tail ? (cl_sym($name)) : ())));
    }
    my @assign;
    if (defined $init) {
      my $set = ['p-my-=', cl_sym($name), $self->_lower_expr($init, $first, undef, 1)];
      # `my $x = INIT if COND` — the FOURTH site that applies a statement
      # modifier, and it used to spell the `p-if` itself.  Routed through
      # _apply_modifier so the untaken-value rule reaches it too (#920:
      # `sub f { my $x = 5 if 0 }` is 0 in perl, and this `p-if` IS the
      # block's last form when the declaration is its tail).
      @assign = $imod
        ? (_apply_modifier($set, $imod, $icond, $self, $first,
                           ($decl_tail ? $tail_ctx : undef)))
        : ($set);
    }
    return (@declmod_eval,
            _decl_let([_decl_entry($name, ':box', '(make-p-box nil)', $vi)],
             @assign,
             $self->_lower_block(_rest_list($rest), $vi, $tail_ctx),
             (($decl_tail && !@assign) ? (cl_sym($name)) : ())));
  }
}

# `my @a / my %h / my (LIST) [= INIT];` (Pl::Stmt decl_shape: my-list).
sub _lower_decl_list {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $d, $first, $rest, $vi, $tail_ctx, $decl_tail) = @_;
  # `my @a = (1,2) if COND` (#620): a trailing statement MODIFIER is not part
  # of the declaration and not part of the expression, and this branch hands
  # the WHOLE run `@k` both to `_multi_decl` (which then saw `if` where it
  # wanted `=` and reported "not a declaration" → the WHOLE-FILE die below)
  # and to the expression machinery (which answered "Bug. Fell through.
  # Missing case" → the statement DROPPED, a run-time die since the flip).
  # The single-SCALAR branch above has always split it, and `our` gets it
  # from `Pl::Parser::_process_our_declaration`; only the CONTAINER branch
  # never did.  Split ONCE, here, before either consumer — a per-site split
  # would be six copies of the same rule (this branch calls
  # `_lower_expr([@k], …)` at five of them).
  #
  # The `let` is NOT conditional: perl DECLARES the container whatever the
  # modifier says, and only the ASSIGNMENT is guarded — probed vs perl
  # 5.40.3, `my @t = (1,2) if 0` leaves @t declared and EMPTY and does not
  # evaluate the RHS at all, which is exactly what a fresh container plus a
  # `p-if` around the assignment gives.
  my @k = @{ $d->{sk} };
  my ($kmod, $kcond, @loopmod);
  {
    my $kexpr;
    ($kexpr, $kmod, $kcond) = _split_modifier(\@k);
    # while/until/for/foreach on a declaration (#3375): the loop first, as
    # the scalar branch does, then the declaration without its init.
    if (_modifier_needs_fallback($kmod)) {
      push @loopmod, $self->_decl_loop_modifier($first, $vi);
      my $eq = Pl::Stmt::decl_list_view($kexpr)->{eq};
      $kexpr = [ @$kexpr[0 .. $eq - 1] ] if defined $eq;
      ($kmod, $kcond) = (undef, undef);
    }
    @k = @$kexpr if defined $kmod || @loopmod;
  }
  my ($vars, $has_init) = $self->_multi_decl($first, \@k);
  die "Parser2 TODO: unsupported declaration: " . $first->content unless $vars;
  # A no-init decl has nothing to guard, but the CONDITION still RUNS —
  # perl evaluates it for its side effects, and in VOID, before the let (the
  # OUTER variable is what it sees: `my`-visibility starts after the
  # statement).  Same rule and same shape as the scalar branch's
  # @declmod_eval.
  my @kmod_eval = (@loopmod, ($kmod && !$has_init)
    ? ($self->_lower_expr($kcond, $first, ':void')) : ());
  # A single container promoted to a package cell by a rename pass
  # (spanning OR captured-by-named-sub) lowers as `our` does: a defvar'd
  # container hoisted to the section top (so a hoisted named sub that captures
  # it, or a later package segment, shares the one cell) — NOT a let.  An
  # init form (`my %h__file__N = (…)`) stays as a write-through assignment
  # via the whole-statement expression machinery (same form the multi-decl
  # branch below emits).
  # The assignment form the five `[@k]` sites all want, with the modifier
  # applied.  `_apply_modifier` is the same helper the scalar branch uses.
  #
  # CONTEXT (#721).  A list assignment used as a VALUE answers its own
  # context: perl gives the number of RHS elements in scalar/void and the
  # LHS lvalues in LIST context (`sub f { my ($a,$b) = (10,20,30) }` is 3
  # scalar, (10,20) list).  The default here was SCALAR_CTX, which made
  # ExprToCL wrap the assignment in `(p-scalar-ctx …)` and freeze the
  # scalar answer in every caller — so the count leaked out as a
  # one-element list.  In TAIL position lower it in 'inherit' (no wrap, the
  # runtime *wantarray* decides, exactly as the plain non-declaration
  # spelling `($a,$b) = …` has always done) and, under the sub-body :void
  # regime, restore the CALLER's context for this one statement the same
  # way `_lower_stmt` does for an ordinary tail expression — a declaration
  # statement never passes through there, so the regime's :void would
  # otherwise be the ambient the assignment reads.  Statement position
  # keeps the scalar default and is byte-identical.
  my $assign_form = sub {
    my $f = _apply_modifier(
              $self->_lower_expr([@k], $first, ($decl_tail ? 'inherit' : undef)),
              $kmod, $kcond, $self, $first,
              ($decl_tail ? $tail_ctx : undef));
    return $decl_tail ? ($self->_restore_caller_wa($tail_ctx, $f))[0] : $f;
  };
  # #126 / #2013 decl-hoist: the forward-goto wrap pre-bound every name of
  # this declaration in its outer let (_goto_hoist_decls refused modifiers,
  # self-reading and declaring initializers) -- emit only the assignment.
  if ($self->{_goto_hoisted}
      && !grep { !$self->{_goto_hoisted}{$_} } @$vars) {
    $self->_reg_lex(@$vars);
    my $vi2 = { %$vi, map { $_ => { unboxable => 0 } } @$vars };
    return (($has_init ? ($assign_form->()) : ()),
            $self->_lower_block(_rest_list($rest), $vi2, $tail_ctx));
  }
  if (@$vars == 1 && $self->{_file_lex_renamed}{$vars->[0]}) {
    $self->_push_promoted_cells($vars, $has_init);
    my @assign = $has_init ? ($assign_form->()) : ();
    # `my ($x);` / `my ($x) = LIST;` comes here too: a SCALAR cell, which a
    # string eval reaches as `my $x`'s does (#7425: this arm, written for a
    # container, never registered it and the whole file was refused).  After
    # the assignment: its own right side still reads the outer variable.
    my @reg = $self->_eval_reach_promoted(@$vars);
    return (@kmod_eval,
            $self->_fresh_cell_wrap($vars,
              @assign, @reg, $self->_rest_in_cells($vars, $rest, $vi, $tail_ctx)));
  }
  if ($has_init) {
    # Self-referential init (`my @a = (@a, 1)` — RHS must see the OUTER
    # `@a`, not the freshly-declared one).  Perl's rule: the new lexical is
    # not in scope until AFTER the statement, so the RHS names the enclosing
    # scope's variable.  The fresh-container-then-`p-array-=` shape below
    # binds `@a` to an EMPTY container first, so the RHS would read that
    # empty one — wrong.  v1's fix is the "init in let binding" dance:
    # bind `@a` directly to `(p-copy-array <RHS>)`, with the RHS lowered in
    # the let's BINDING position where CL's parallel-let still resolves `@a`
    # to the outer scope.  We mirror that for the simple single-container
    # form `my @x = …@x…` / `my %h = …%h…`; the list form (`my (undef,@a)`)
    # and a nested declarator in the RHS (`my @a = my @a = …`) still need
    # v1's fuller machinery → fall back the whole file.
    my $eq_i = Pl::Stmt::decl_list_view(\@k)->{eq};
    my @rhs     = @k[$eq_i + 1 .. $#k];
    # A statement MODIFIER on a SELF-REFERENTIAL init is the one combination
    # the two self-ref shapes below cannot express (#620 residue, task #722):
    # the RHS has to read the OUTER variable — which is why it is fused into
    # the `let` BINDING — and a false condition has to leave the container
    # EMPTY, i.e. one `let` would need two different binding values.  Doing
    # it correctly needs the condition bound to a temp and tested twice, and
    # the shape occurs in NO population (measured s451y).  So put the
    # modifier BACK and let this statement drop exactly as it did before —
    # LOUD (the #339 announcement, a run-time die since the flip) rather
    # than a silent wrong false-condition value.
    if (defined $kmod
        && do { my $t = Pl::Stmt::joined_text(\@rhs);
                grep { $t =~ _reads_name_rx($_) } @$vars }) {
      @k   = @{ Pl::Stmt::decl_shape($first)->{sk} };
      @rhs = @k[$eq_i + 1 .. $#k];
      undef $kmod;
    }
    # Chained declarators (`my @bee = my @bee = qw(…)`, `my (@bim) = my(@bee)
    # = LIST`, array.t): a nested `my` in the RHS declares its names in the
    # SAME enclosing scope (perl warns "masks earlier declaration" for a
    # duplicate but keeps one variable).  v1 collapses the chain into ONE
    # let binding every name fresh — the declarators reduce to chained
    # assignments in the expression machinery.  Consume the chain head(s),
    # collect their names, and require the FINAL RHS to be self-ref-free.
    {
      my ($chain, $r) = Pl::Stmt::decl_chain(\@rhs);
      my @chain_names = @$chain;
      my @r = @$r;
      if (@chain_names) {
        my $final_txt = Pl::Stmt::joined_text(\@r);
        my %seen;
        my @all = grep { !$seen{$_}++ } (@$vars, @chain_names);
        # #3452: a `my` at the FINAL initializer's own level (`my @c = my @d
        # = (3, my $q = 4)`) is an expression-embedded `my`: #3431's let
        # (_decl_init_embedded_my_names / _embedded_my_let, above this arm)
        # already binds it around the whole declaration, and the one
        # assignment evaluates left to right, as perl does.  The refusal
        # stays for what that let did not take -- a name the statement
        # mentions again (a real self-reference: perl reads the OUTER one),
        # a vetoed or promoted name -- and for `our` / `local` / `state`.
        my @inner = _elems_my_names_at_level(@r);
        die "Parser2 TODO: self-referential init: " . $first->content
          if _elems_decl_at_level('our|local|state', @r)
          || (grep { !$self->{_let_bound_vars}{$_} || $seen{$_} } @inner)
          || (grep { $final_txt =~ _reads_name_rx($_) } @all);
        # A PROMOTED name (a span cell, #4662: `my @c = my @d` with `@d` used
        # in a later section) binds no `let`: a chained declarator's cell was
        # published before this arm by _emb_promoted_cells (one still pending
        # dies, rule 12), the statement's own declarator publishes here.
        my %own  = map { ($_ => 1) } @$vars;
        my @lets = grep { !$self->{_file_lex_renamed}{$_} } @all;
        for my $c (grep { $self->{_file_lex_renamed}{$_} } @all) {
          die "PCL internal: the promoted declarator $c was never published\n"
            if !$own{$c} && $self->{_emb_promoted}{$c};
          push @{ $self->{_captured_decls} }, _promoted_decl_cell($c)
            if $own{$c};
        }
        $self->_reg_lex(@lets);
        return ($assign_form->(), $BLK_REST)
          unless @lets;
        return (_decl_let([map { _decl_fresh($_, $vi) } @lets],
                 $assign_form->(),
                 $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)));
      }
    }
    my $rhs_txt = Pl::Stmt::joined_text(\@rhs);
    my @self_ref = grep { $rhs_txt =~ _reads_name_rx($_) } @$vars;
    if (@self_ref) {
      # A nested declarator in the RHS (`my @a = my @a = …`) or a var already
      # promoted to a renamed package cell still needs v1's fuller machinery.
      die "Parser2 TODO: self-referential init: " . $first->content
        if _elems_declare_at_level(@rhs)
        || grep { $self->{_file_lex_renamed}{$_} } @$vars;
      if (@$vars == 1 && Pl::Stmt::decl_list_view(\@k)->{container}) {
        my $var  = $vars->[0];
        my $copy = substr($var, 0, 1) eq '@' ? 'p-copy-array' : 'p-copy-hash';
        $self->_reg_lex($var);
        return (_decl_let([_decl_entry($var, _sigil_class($var),
                                       [$copy, $self->_lower_expr(\@rhs, $first, 1)], $vi)],
                 $self->_lower_block(_rest_list($rest), $vi, $tail_ctx),
                 ($decl_tail ? (cl_sym($var)) : ())));
      }
      # LIST form (`my (undef,@bee) = @bee`, `my ($x,@a) = ($a[0],@a)`): the
      # same dance per variable — every SELF-REFERENCED name binds to a copy
      # of its outer self (container copy / fresh box with the outer value;
      # a let init-form evaluates in the OUTER environment), the rest bind
      # fresh, and the ordinary whole-statement assignment below reads the
      # copies, which hold the outer values.  A name mentioned only inside
      # interpolated RHS text also reads the copy — still correct.  (A var
      # read only via `$#name` is missed by the text scan — the same rare
      # limitation as the single-container path above.)
      $self->_reg_lex(@$vars);
      my %sref = map { $_ => 1 } @self_ref;
      my @binds;
      for my $v (@$vars) {
        my $init = !$sref{$v}             ? _fresh_container($v)
                 : substr($v, 0, 1) eq '@' ? ['p-copy-array', cl_sym($v)]
                 : substr($v, 0, 1) eq '%' ? ['p-copy-hash',  cl_sym($v)]
                 :                           ['p-box-init',   cl_sym($v)];
        push @binds, _decl_entry($v, _sigil_class($v), $init, $vi);
      }
      return (_decl_let(\@binds,
               $assign_form->(),
               $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)));
    }
  }
  # Promoted (captured) names in a MULTI-decl lower as defvar'd package
  # cells hoisted to the section top, like the single-scalar/-container
  # branches above; unpromoted siblings keep their let.  The assignment is
  # the whole `my (...) = (...)` statement through the expression machinery
  # (same form the plain path emits inside its let) — it writes THROUGH the
  # boxes, so defvar'd cells and let-bound cells both receive their values.
  my @renamed = grep { $self->{_file_lex_renamed}{$_} } @$vars;
  if (@renamed) {
    $self->_push_promoted_cells(\@renamed, $has_init);
    # Register AFTER the assignment (the decl's RHS reads the outer vars).
    my @reg = $self->_eval_reach_promoted(@renamed);
    my @unren  = grep { !$self->{_file_lex_renamed}{$_} } @$vars;
    $self->_reg_lex(@unren);
    my @assign = $has_init ? ($assign_form->()) : ();
    return (@kmod_eval,
            $self->_fresh_cell_wrap(\@renamed,
              @assign, @reg, $self->_rest_in_cells(\@renamed, $rest, $vi, $tail_ctx)))
      unless @unren;
    return (@kmod_eval,
            _decl_let([map { _decl_fresh($_, $vi) } @unren],
             $self->_fresh_cell_wrap(\@renamed,
               @assign, @reg,
               $self->_lower_block(_rest_list($rest), $vi, $tail_ctx))));
  }
  $self->_reg_lex(@$vars);
  my @binds = map { _decl_fresh($_, $vi) } @$vars;
  # Tail value: with an init the assignment form (last) returns the place;
  # a bare single container is its own value.  A bare MULTI decl
  # (`my ($c,$d);` as tail) is the LIST of the declared names — perl gives 2
  # elements in list context and undef (the comma operator's last operand) in
  # scalar — so lower the name list through the ordinary expression
  # machinery, which already has both context rules, rather than inventing a
  # form here (task #227).
  my @tailval = ();
  if ($decl_tail && !$has_init) {
    my $lv = Pl::Stmt::decl_list_view(\@k);
    @tailval = @$vars == 1 ? ($vars->[0])
             : $lv->{paren}
               ? ($self->_lower_expr([$lv->{names}], $first, 'inherit')) : ();
  }
  return (@kmod_eval,
          _decl_let(\@binds,
           ($has_init ? ($assign_form->()) : ()),
           $self->_lower_block(_rest_list($rest), $vi, $tail_ctx),
           @tailval));
}

# A NAMED sub statement inside a block (Pl::Stmt kind sub).
# -- a named sub nested inside a block: package-global in Perl (the block
# only bounds lexical capture, which _hoist_nested_sub gates on) — hoist
# the definition into the section's decl/def buckets.  A bodyless forward
# declaration (`sub foo;`) hoists only a p-declare-sub (no definition).
sub _lower_named_sub_stmt {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # Prototyped/signatured: v1 owns the whole definition, same as the
  # top-level route (s300c) — the native _lower_sub used to swallow these
  # and DROP the signature (params fell through to file globals; defaults
  # never ran: signatures.t t131/t144/t146–t161, sig-r3 probe).  The
  # p-declare-sub + p-sub land in v1's buckets (→ _captured_decls);
  # rare runtime raws stay in place here.
  #
  # v1 keys its sub bucketing on _let_bound_vars: non-empty forces IN-PLACE
  # runtime emission (so a closure can capture a let lexical) and — the
  # trap — suppresses the hoist of named subs NESTED in this sub's body, so
  # `sub t146 ($a = t146x()) { sub t146x {…} … }` leaves t146x undefined
  # until t146 first RUNS while the default already calls it (undef).  The
  # let-bound set here is usually just leakage from earlier file lexicals
  # this sub never touches: when the sub's text references NONE of the
  # let-bound names, lower it with an EMPTY set (definitions bucket +
  # nested-sub hoist, the whole-file-v1 shape); a genuine reference keeps
  # the in-place capture behavior.
  if ($rec->{block} && defined $rec->{proto_or_sig}
      && !$self->_is_pure_prototype($first)) {
    # ONE predicate, two askers (rule 11): _process_use_overload asks the
    # same question for a `use overload` registration (#1507), and the test
    # lives in Pl::Parser::text_refs_let_bound -- a second copy here is what
    # s473w shipped and the s480 review removed.
    my $refs_letbound = Pl::Parser::text_refs_let_bound(
      $first->content, $self->{_let_bound_vars} // {});
    # Its definition joins the #55 interleave at _def_pos, as the top-level
    # route's does (#6003).
    my @out;
    if ($refs_letbound) {
      @out = $self->_fallback_stmt($first, def_pos => _def_pos($first));
    } else {
      local $self->{_let_bound_vars} = {};
      @out = $self->_fallback_stmt($first, def_pos => _def_pos($first));
    }
    return (@out, $BLK_REST);
  }
  if ($rec->{block}) {
    $self->_hoist_nested_sub($first);
  } else {
    push @{ $self->{_hoisted_decls} },
      Pl::Parser::declare_sub_form($self->_sub_name_for_emission($rec->{name}), 0);
  }
  return $BLK_REST;
}

# A `package NAME [VERSION] [BLOCK]` statement below the top level
# (Pl::Stmt kind package).
# -- nested `package NAME;` / `package NAME { … }` (D1/E1.5,
# docs/v2-endgame-plan.md): a package switch below the top level never
# opens a section.  v1's shape: track the package in the shared Environment
# so everything Environment-driven (hoisted sub names, 1-arg bless,
# __PACKAGE__, `use overload`) attributes to NAME, and reflect the switch
# at runtime (caller()) via p-set-current-package.  The statement form
# scopes to the REMAINDER OF THE ENCLOSING BLOCK — lowering @rest under the
# push gives Perl's scoping for free; the block form scopes to its own
# block.  The package + CLOS class are (re)created inline each execution —
# cheap enough for this rare construct.  defclass is QUALIFIED: the reader
# consumes the whole enclosing top-level form before any of it runs, so a
# bare class name would intern in the READING (section) package; NAME
# itself is readable because parse() pre-declares every Statement::Package
# namespace in the document.  Unqualified GLOBALS after the switch keep the
# section package — v1's exact (documented) divergence.
sub _lower_package_stmt {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # Pl::Stmt::package_record: the name, the version (a real version literal
  # only -- PPI's ->version answers the BLOCK text for an unversioned block
  # form) and the block.
  my ($pkg, $version) = @$rec{qw(name version)};
  # The refusal stands for a genuinely nested versioned switch (`sub f {
  # package X 1.2; … }`) — nothing here would set $VERSION, and dropping it
  # silently is the #138 failure mode.  It does NOT stand for the statement
  # the eval-mode collapse handed back into this stream: that segment's
  # section emits `X::$VERSION` at the head of its compile phase, which is
  # where perl sets it (task #1587; `version_pkg` in _lower_segments).
  die "Parser2 TODO: versioned nested package statement\n"
    if defined $version
    && !$self->{_eval_version_stmts}{ refaddr $first };
  my $blk  = $rec->{block};
  my $env  = $self->environment;
  my $fp   = $self->fallback_parser;
  $env->add_package($pkg);
  my $prev    = $env->current_package;
  my $cl_pkg  = $fp->_cl_pkg_designator($pkg);
  my $cl_prev = $fp->_cl_pkg_designator($prev);
  (my $sym = $cl_pkg) =~ s/^://;
  # Per-package $a/$b specials (sort comparators) — v1 emits these from its
  # package preamble; hoisted to the section's declarations like `our`.
  push @{ $self->{_captured_decls} },
    "(defvar ${sym}::\$a (make-p-box nil))",
    "(defvar ${sym}::\$b (make-p-box nil))";
  # p-defclass, never a bare defclass: this switch runs EVERY time its sub
  # does (a Sub::Quote accessor is `package X; sub {...}` -- 12 class
  # redefinitions per moo-objs iteration, 77 % of its run, s514c #3120);
  # the readiness test makes a re-opened class free.
  my @enter = (['p-defpackage', $cl_pkg],
               ['p-ensure-class', "${sym}::" . $fp->_pkg_to_clos_class($pkg)],
               ['p-set-current-package', $cl_pkg, "\"$pkg\""]);
  my $restore = ['p-set-current-package', $cl_prev, "\"$prev\""];
  if ($blk) {
    $env->push_package($pkg);
    # The block's own tail value is WANTED when the block form is the last
    # thing in a value position — `eval 'package X { 42 }'` is 42 in perl,
    # and `eval 'package X { __PACKAGE__ }'` is X (task #1587).  So the
    # block body is lowered with the tail context it will actually be read
    # in, and the RESTORE, whose own value is the package NAME, is put
    # behind a prog1 instead of being the last form — the same problem the
    # statement form solves below by skipping the restore, which this arm
    # cannot do (the block's scope really does end here).
    my $inner_tail = (!_rest_left($rest) && defined $tail_ctx) ? $tail_ctx : undef;
    my @inner = $self->_lower_scope([grep { $_->significant } $blk->children],
                                    $vi, $inner_tail);
    $env->pop_package;
    return (@enter,
            (defined $inner_tail
               ? ['prog1', ['progn', @inner], $restore]
               : (@inner, $restore)),
            $BLK_REST);
  }
  # #226: the eval region's LEADING `package X;` must take effect before the
  # body's hoisted forms, not at its own position in the run stream.  `use`
  # statements lower via _fallback_stmt(sched => 1) into the sched bucket,
  # which _assemble_eval_mode emits BEFORE the run forms — so leaving the
  # p-set-current-package here ran `use Role::Tiny` in main and its import
  # recorded the wrong package (Role-Tiny create-hook.t: got 'main', wanted
  # 'MyRole').  Hoist the enter forms to the head of the BODY (still inside
  # the thunk lambda, so p-eval-thunk's dynamic bind still unwinds them).
  if ($self->{_eval_pkg_enter} && $self->{_eval_pkg_stmt}
      && $first == $self->{_eval_pkg_stmt}) {
    push @{ $self->{_eval_pkg_enter} }, @enter;
    # #240 step 2: p-eval-thunk binds *package* to X around the free-name
    # resolution AND the body, so an unqualified package global inside the
    # region resolves in X the way perl says it does.  The designator is
    # $cl_pkg — the same spelling the enter forms use — recorded rather than
    # re-derived at assembly time.
    $self->{_eval_pkg_enter_cl} = $cl_pkg;
    $env->push_package($pkg);
    my @rest_only = $self->_lower_block(_rest_list($rest), $vi, $tail_ctx);
    $env->pop_package;
    return @rest_only;
  }
  $env->push_package($pkg);
  my @rest_forms = $self->_lower_block(_rest_list($rest), $vi, $tail_ctx);
  $env->pop_package;
  # The runtime restore would REPLACE the block's tail value — when the
  # remainder's value is used (sub-body tail), skip it and rely on p-sub's
  # dynamic *pcl-current-package* binding instead (v1's shape).
  push @rest_forms, $restore unless defined $tail_ctx;
  return (@enter, @rest_forms);
}

# A standalone label `AGAIN:` (Pl::Stmt kind label).
sub _lower_label_stmt {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  my $lbl = $rec->{label};
  die "Parser2 TODO: standalone label\n" if $lbl !~ /^\w+$/;
  # Inside the label's tagbody a `goto` to it is BACKWARD: the lexical (go)
  # (#2013: _lower_block_1 registered it forward until here).  A forward
  # goto the #63 / #126 / #252 wraps did not take was lowered by ExprToCL as
  # the announced fall-through -- no gate here any more (it refused the
  # whole FILE for a shape that is an effect-only miss, rule 12).
  local $self->{_goto_fwd}{$lbl} = 0;
  return (['tagbody', ':' . $lbl,
           $self->_lower_block(_rest_list($rest), $vi, undef)])
    if !defined $tail_ctx;
  # Tail position (sub body / value block): a tagbody yields NIL, so
  # bracket the remainder in (setf RET (progn …)) and read RET after —
  # the labeled-loop/bare-block branch's task-#64 regime (#126: this die
  # used to send every sub body containing a standalone label to v1).
  $self->{_blk_ret_counter} //= 0;
  my $ret = '--pcl-blk-ret--' . $self->{_blk_ret_counter}++;
  return (['let', ['list', ['list', $ret, 'nil']],
           ['tagbody', ':' . $lbl,
            ['setf', $ret,
             ['progn', $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)]]],
           $ret]);
}

# A compound statement (Pl::Stmt kind compound): a labelled loop or bare block
# that a `goto` targets opens its tagbody here; then the common tail.
sub _blk_compound {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # -- `LBL: while (…) {…}` / `LBL: { … }` targeted by a `goto LBL`: PPI glues
  # a label onto a LOOP or a BARE BLOCK (only those two — `LBL: if (…)` and
  # `LBL: $x++;` leave the label standalone), so the branch above never sees
  # this shape and the `(go :LBL)` the expression machinery emits had no tag
  # at all.  Perl's `goto LABEL` jumps to the labeled STATEMENT, i.e. re-runs
  # the loop from the top: open the tagbody just before it and lower the run
  # unchanged inside (the mark makes the re-entry fall through to the normal
  # statement path).  The label's own loop-control block/catch tags are a
  # different namespace, so `last LBL` inside is untouched.
  if (defined $rec->{label}
      && !delete $self->{_goto_tagged}{ refaddr($first) }) {
    my @s = ($first, @{ _rest_list($rest) });
    my $lbl = $rec->{label};
    if ($lbl =~ /^\w+$/
        && grep { Pl::Stmt::mentions_goto($_, $lbl) } @s) {
      $self->{_goto_tagged}{ refaddr($first) } = 1;
      local $self->{_goto_fwd}{$lbl} = 0;   # inside its tagbody: backward (#2013)
      my @inner = $self->_lower_block(\@s, $vi, $tail_ctx);
      # A tagbody yields NIL, so in value position bracket the run in
      # (setf RET (progn …)) and read RET after it — the same regime as the
      # bare block's task-#64 tail handling.
      return (['tagbody', ':' . $lbl, ['progn', @inner]])
        if !defined $tail_ctx;
      $self->{_blk_ret_counter} //= 0;
      my $ret = '--pcl-blk-ret--' . $self->{_blk_ret_counter}++;
      return (['let', ['list', ['list', $ret, 'nil']],
               ['tagbody', ':' . $lbl, ['setf', $ret, ['progn', @inner]]],
               $ret]);
    }
  }
  return $self->_blk_tail($rec, $first, $rest, $vi, $tail_ctx, $first_tail);
}

# An expression statement (Pl::Stmt kind expr).
# -- expression-embedded `my` in a plain statement (`open my $fh, …`,
# `weaken(my $p = \%tb)`): the lexical scopes to the enclosing BLOCK — let-
# bind fresh containers around the statement AND the block remainder,
# registered via _reg_lex so both the native and seam assignment paths emit
# p-my-= (box-set), never p-scalar-= (whose box-in-box ref storage broke
# weak-ref identity — hashassign.t 217/218).  VETO when a named sub
# elsewhere in the segment references the name: those shapes relied on the
# old forward-defvar'd global as the shared cell, and lexicalizing the decl
# would strand the sub's reference (the statement's own enclosing sub does
# not veto — its body IS the let's scope).
sub _blk_expr {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  if ($rec->{plain}) {
    # A PROMOTED embedded decl (#2534, _promote_captured's $emb_sym; the span
    # pass's extras) binds no `let`: it publishes its package cell exactly as
    # the promoted Statement::Variable branches do, and the statement then
    # writes the cell.
    # A name already let-bound in an ENCLOSING scope is declared again: the
    # embedded `my` SHADOWS it (#4625: `{ open my $fh, … }` inside a scope
    # holding a `$fh` re-opened the outer handle).  A statement that also
    # reads the outer variable (`chomp(my @env = grep {…} @env)`) had its
    # declarator renamed before lowering (#4642, _rename_rereading_embedded_mys);
    # one it could not rename (a `${x}` brace) keeps the outer one, as before.
    my @pre = $self->_emb_promoted_cells($first);
    my @emb = grep { !$self->{_file_lex_renamed}{$_}
                  && !$self->_stmt_mentions_again($first, $_) }
              $self->_embedded_my_names($first);
    if (@emb) {
      my @f = $self->_embedded_my_let($first, $vi, \@emb, sub {
                ($self->_lower_stmt($first, $vi, $first_tail),
                 $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)) });
      return (@pre, @f) if @f;
    }
    return (@pre, $self->_blk_tail($rec, $first, $rest, $vi, $tail_ctx, $first_tail));
  }
  return $self->_blk_tail($rec, $first, $rest, $vi, $tail_ctx, $first_tail);
}

# The package cells of a statement's PROMOTED embedded / chained declarators
# (_emb_promoted: #2534's promoter, the span pass's extras #4425), published
# before the statement in place of a `let`.  A span-promoted one reaches a
# string eval as every span cell does (_eval_reach_promoted: its pair at the
# words that see it; the M-F alias only outside the program unit, #5270).
# The promoter refuses a later string eval for its embedded decls (#2534), so
# its own need none.
sub _emb_promoted_cells {
  my ($self, $first) = @_;
  my @alias;
  for my $n ($self->_embedded_my_names($first)) {
    my $why = delete $self->{_emb_promoted}{$n} or next;
    push @{ $self->{_captured_decls} }, _promoted_decl_cell($n);
    push @alias, $self->_eval_reach_promoted($n) if $why eq q{span};
  }
  return @alias;
}

# The common tail of the statement kinds _lower_stmt lowers (expr, compound,
# return, loopctl): the licensed-handle scope hooks, then _lower_stmt.
sub _blk_tail {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $rec, $first, $rest, $vi, $tail_ctx, $first_tail) = @_;
  # -- a licensed handle declared in an if/unless/while/until CONDITION
  # (`if (open(my $fh, …)) {…}`) is freed at the exit of the ENCLOSING block,
  # not at the end of the statement (perl, probed: task #2006 (b)).  Its `let`
  # covers the statement only, so the enclosing block carries a hidden cell
  # the statement stores the handle box into, and the close is on that cell.
  if (my @late = $self->_fh_cond_late($first, $vi)) {
    local @{ $self->{_fh_late} }{ map { $_->[2] } @late } = @late;
    my $stmt_forms = [$self->_lower_stmt($first, $vi, $first_tail)];
    return (['let', ['list', map { ['list', $_->[1], 'nil'] } @late],
             ['p-scope-close', ['list', map { $_->[1] } @late],
              @$stmt_forms, $self->_lower_block(_rest_list($rest), $vi, $tail_ctx)]]);
  }
  # -- `undef $fh;' / `$fh = undef;' on a licensed handle drops its only
  # reference: perl closes it right there (task #2006 (b)).
  if (defined(my $drop = $self->_fh_drop_name($first, $vi))) {
    return (['%p-scope-close', cl_sym($drop)],
            $self->_lower_stmt($first, $vi, $first_tail),
            $BLK_REST);
  }
  # -- the same statement on any other LEXICAL scalar: a handle that ESCAPED
  # its opening block may sit in it, and the program says "done with it" --
  # its buffered bytes are written NOW (a FLUSH, never a close: another holder
  # may exist; task #4794).  One type test when the value is no handle.  A
  # container cleared THROUGH A REFERENCE flushes what its referent held
  # (#5407, _fh_drop_deref_flush).
  if (defined(my $flush = $self->_fh_drop_flush_form($first, $vi))) {
    return ($flush,
            $self->_lower_stmt($first, $vi, $first_tail),
            $BLK_REST);
  }

  # -- everything else appends a form and continues at the same depth.
  return ($self->_lower_stmt($first, $vi, $first_tail), $BLK_REST);
}

# Declarator SYMBOLS of an expression-embedded `my` at the top level of a
# PLAIN statement (`open my $fh, …`, `weaken(my $p = \%tb)`, `func(my @a)`,
# `++my $x->{k}`) — they scope to the enclosing BLOCK (M2).  A `my` nested
# inside a block within the statement belongs to that block — skipped.
# (`state` never reaches lowering un-renamed — the state pre-pass is
# authoritative.)
sub _embedded_my_syms {
  my ($self, $stmt) = @_;
  return map { $_->[1] } _decl_syms_under($stmt, words => 'my', plain => 1);
}

# THE lowering of an expression-embedded `my` (M2; #3431 routes declarations
# here too): fresh containers let-bound around BODY->() — the statement AND
# the block remainder — registered via _reg_lex so both the native and seam
# assignment paths emit p-my-= (box-set), never p-scalar-= (whose box-in-box
# ref storage broke weak-ref identity — hashassign.t 217/218).  Returns ()
# when VETOED: a named sub elsewhere in the segment references the name.
# INSIDE A SUB BODY the veto's premise is false and the question is not even
# asked (#265/#272, re-shaped by #291): another sub cannot possibly share a
# lexical declared inside THIS sub's body, so there is nothing to strand — and
# the package global of that name keeps its own cell either way, since the
# forward-decl pass no longer excludes let-bound names.  At FILE level the
# premise holds and the veto stands: Capture-Tiny's Utils.pm really does share
# the cell (#199).
sub _embedded_my_let {
  my ($self, $first, $vi, $emb, $body) = @_;
  return if !_enclosing_sub_body($first)
         && $self->_embedded_my_veto_names(
              $self->{_seg_named_subs} // [], $first, $emb);
  $self->_reg_lex(@$emb);
  return (_decl_let([map { _decl_fresh($_, $vi) } @$emb],
           $self->_fh_scope_close($first, $vi, $emb, $body->())));
}

# The embedded `my` names in a DECLARATION's initializer (#3431): the plain
# declarators _embedded_my_syms finds, minus those at the statement's OWN
# level (the leading declarator, and a chained `my @c = my @d = …`, which is
# #3404 / #3452's shape), minus names already bound here.  A name the
# statement mentions again (`my $l = (my $x = $x + 1)`: perl reads the OUTER
# `$x` in the initializer) is left to the old path — the let would shadow it.
# A SCALAR declaration's chained declarator (`my $c = my $d = EXPR`, #4544)
# is NOT excluded: the scalar arm lowers its initializer as an expression, so
# a chained `my` there is an expression-embedded `my` and takes this let —
# fresh per execution (a recursion / a closure per loop iteration).  The
# DECLARATOR SYMBOLS are _decl_init_embedded_my_syms's -- the one reading the
# capture promoter's candidates share (_embedded_decl_candidates).
sub _decl_init_embedded_my_names {
  my ($self, $stmt) = @_;
  return grep { !$self->{_file_lex_renamed}{$_} }
         map  { $_->content } $self->_decl_init_embedded_my_syms($stmt);
}

# ($all: every declarator, the re-mentioned ones too -- the #4642 rename's
# candidates.)
sub _decl_init_embedded_my_syms {
  my ($self, $stmt, $all) = @_;
  my @own = $stmt->schildren;
  @own = ($own[0]) if Pl::Stmt::single_scalar_decl($stmt);
  my %own = map { refaddr($_) => 1 } @own;
  my %seen;
  return grep {
    my $nm = $_->content;
    !$seen{$nm}++ && ($all || !$self->_stmt_mentions_again($stmt, $nm))
  } map  { $_->[1] }
    grep { !$own{ refaddr $_->[0] } }
    _decl_syms_under($stmt, words => 'my', plain => 1);
}

# Does STMT mention NAME again besides its declarator?  A `my` is visible only
# after its statement, so every other mention reads the OUTER variable (`my $l
# = (my $x = $x + 1)`, `chomp(my @env = grep {…} @env)`) -- the fresh let
# would shadow it.  ONE predicate for the declaration arm, the plain arm and
# the rename that removes the need for both (_rename_rereading_embedded_mys,
# #4642): the BINDER's count of the statement's mentions as spelled now
# (Binder::mentions_in -- an element `$env[0]`, `$#env` and interpolated text
# count; the old text count missed the element spellings).
sub _stmt_mentions_again {
  my ($self, $stmt, $name) = @_;
  my $bd = Pl::Binder::for_captures($self, $stmt);
  my $n  = $bd ? $bd->mentions_in($stmt, $name) : undef;
  die sprintf("PCL internal: the binder holds no record of the statement at line %s (asked about %s)\n",
    $stmt->line_number // '?', $name) unless defined $n;
  return $n > 0 ? 1 : 0;
}

# #4642: an expression-embedded `my` re-mentioned by its own statement
# (`chomp(my @env = grep { s/^A=// } @env)`, `foo(my $x = $x + 1)`): the
# other mentions read the OUTER variable -- an enclosing lexical or the
# package global -- but the embedded-`my` let (M2 / #3431) is opened AROUND
# the statement, so it would shadow them; both arms therefore kept the outer
# variable for such a name, and the statement WROTE it.  The declarator is
# renamed instead -- with exactly its binding's uses, all after the
# statement (_rename_binding) -- to a fresh `NAME__shadow__N`, which the
# eval capture alist strips back to NAME: the let binds the fresh name and the
# statement's other mentions keep reading the outer one.  Runs after the
# exception rename (its `__excl__` names are fresh already) and before the
# capture promotion and the lowering, so all of them see one spelling.  A
# `${x}` code brace in the scope (no token the rewrite reaches) keeps the old
# path.
sub _rename_rereading_embedded_mys {
  my ($self, $seg) = @_;
  for my $cand ($self->_embedded_decl_candidates($seg->{stmts}, 1)) {
    my ($top, $sym) = @$cand;
    my $name = $sym->content;
    next if $name =~ /__(?:file|state|shadow|excl|lex|evalcap|lexsub)__\w*\z/;
    next unless $self->_stmt_mentions_again($top, $name);
    my $root = $self->_decl_scope($sym) or next;
    (my $bare = $name) =~ s/^[\$\@\%]//;
    next if _has_code_brace_deref($root, $bare);
    $self->_rename_binding($sym,
      _reg_rename($name, $name . q(__shadow__) . $self->{_shadow_rename_counter}++,
                  q(:reread-shadow)));
  }
  return;
}

# The same declarations, as a de-duplicated list of NAMES.
sub _embedded_my_names {
  my ($self, $stmt) = @_;
  my %seen;
  return grep { !$seen{$_}++ } map { $_->content } $self->_embedded_my_syms($stmt);
}

# Named subs + Scheduled blocks under @$stmts.  Shared by the segment driver
# and the pre-pass below so both read the same population.
sub _collect_named_subs {
  my ($stmts) = @_;
  my @ns;
  for my $child (@$stmts) {
    next unless ref $child && $child->isa('PPI::Node');
    push @ns, $child if $child->isa('PPI::Statement::Sub');
    push @ns, @{ $child->find('PPI::Statement::Sub') || [] };
  }
  return [ grep { $_->name || $_->isa('PPI::Statement::Scheduled') } @ns ];
}

# Which of @$names (the statement's expression-embedded `my` declarators) does
# a named sub OTHER than the one holding $stmt USE?  That is exactly the
# condition under which _lower_block refuses to let-bind an expression-
# embedded `my` -- the sub shares the forward-defvar'd global as its cell, so
# lexicalizing the decl would strand it (Capture-Tiny's Utils.pm, #199).  ONE
# predicate, read by the refusal AND by the pre-pass that removes the need for
# it, so the two can never disagree (the s363 detector/rewriter rule).
#
# The question is the BINDER's (#4641): a use of THE BINDING the declarator
# makes (Binder::uses_of), lying inside such a sub -- never a text match of
# the bare name.  The text scan vetoed on ANY sigil (`sub h { my @d }` vetoed a
# loop's `my $d`: one shared cell, the closures per iteration shared it), and
# its two exemptions (the sub declares its own, with no free reference) were a
# private scope walk the binder answers by construction: a sub's own `my $fh`
# is another binding, a use BEFORE the declaration is a global's, an inner
# shadow's use is the shadow's.  A literal text in the sub that a string eval
# in the binding's range may compile counts too (the port-2 eval rule,
# Binder::text_uses_in).
sub _embedded_my_veto_names {
  my ($self, $subs, $stmt, $names) = @_;
  my @other = grep { !_elem_within($stmt, $_) } @$subs;
  return () unless @other && @$names;
  my %want = map { ($_ => 1) } @$names;
  my $bd = Pl::Binder::for_captures($self, $stmt)
    or die "PCL internal: the embedded-`my` veto has no binder for this document\n";
  my %bad;
  for my $d (_decl_syms_under($stmt, words => 'my', plain => 1)) {
    my $sym = $d->[1];
    my $n = $sym->content;
    next if !$want{$n} || $bad{$n};
    my $b = $bd->decl_binding($sym)
      or die "PCL internal: the binder holds no declaration for `$n` at line "
           . ($sym->line_number // '?') . "\n";
    my @uses = map { $_->{tok} } $bd->uses_of($b);
    for my $sub (@other) {
      my $r = $bd->ord_range($sub, $sub) or next;
      my @in = grep { _elem_within($_, $sub) } @uses;
      push @in, $bd->text_uses_in($b, @$r) if !@in;
      if (@in) { $bad{$n} = 1; last }
    }
  }
  return grep { $bad{$_} } @$names;
}

sub _lower_stmt {
  my ($self, $stmt, $vi, $tail_ctx) = @_;
  # #364: the same publication as in _lower_block, for the statements that
  # reach here on their own (a compound's parts, a for-head's init/step);
  # `local` for the same reason (#5860).
  local $self->fallback_parser->lex_home->{_eval_site_features} =
    $self->{_eval_features_by_stmt}{ refaddr $stmt };
  local $self->{_eval_site_words} = $self->{_eval_words_by_stmt}{ refaddr $stmt };   # #2630
  $self->_publish_strict_refs($stmt);         # #2103, same clock
  local $self->{_cur_vi} = $vi;      # #1140, same pairing (see _lower_block)

  # `class NAME ;` in a file that has actually switched the feature on: the
  # indirect-object reading PCL would otherwise emit is a silent method call
  # where the author declared a class.  Refuse perl-shaped, like the Track A
  # families — but on code that COMPILES, so the key is the STRICT one (no
  # version-bundle evidence).  See Pl::Parser::class_statement_refusal.  The
  # same hook refuses a `defer BLOCK` compound (PPI §52): feature_statement_refusal.
  #
  # THE UNIT IS THE STATEMENT (RULED s465, USER; task #1037): the refusal is a
  # run-time die at this statement's own site, announced at transpile, so every
  # other statement of the file still compiles and runs.  ONE builder for both
  # refusal routes — Pl::Parser::refused_statement_form (which keeps the
  # eval-string transpile die, #363).
  # (#3370 is the second refusal fact: a statement holding a `local` term no
  # lowering reaches -- _stmt_refusal reads both.)
  my $rec  = Pl::Stmt::classify($stmt, refusal => $self->_stmt_refusal($stmt));
  my $kind = $rec->{kind};
  return raw($self->fallback_parser->refused_statement_form($stmt, $rec->{why}))
    if $kind eq 'refused';
  return $self->_lower_compound($stmt, $vi, $tail_ctx)
    if $kind eq 'compound' || $kind eq 'label';
  return $self->_lower_break_stmt($stmt, $vi, $tail_ctx)
    if $kind eq 'return' || $kind eq 'loopctl';
  die "Parser2 TODO: " . ref($stmt) if $kind eq 'scheduled' || $kind eq 'package';
  return $self->_lower_expr_stmt($stmt, $vi, $tail_ctx);
}

# #4168: a `return` at the top level of a MODULE unit (outside every sub)
# answers by the `module_true` state AT THE RETURN, not at the file's end:
# perl marks the return op where it is compiled (op.c op_convert_list,
# OPf_SPECIAL) and pp_leaveeval reads that mark.  FORM is wrapped
# (p-unit-return T-OR-NIL FORM); the loader (%p-unit-result) reads it.
sub _unit_return_form {
  my ($self, $stmt, $form) = @_;
  return $form if !$self->module_unit || $self->environment->in_subroutine;
  my $loc = $stmt->location or return $form;
  my $doc = $stmt->top;
  my $regions = $self->{_module_true_regions}{ refaddr $doc }
    //= Pl::Parser::feature_regions_of($doc, 'module_true');
  return ['p-unit-return',
          Pl::Parser::feature_at($regions, $loc) ? 't' : 'nil', $form];
}

# A `return` / `next` / `last` / `redo` / `goto` statement (Pl::Stmt kinds
# return, loopctl); the spans come from Pl::Stmt::break_shape.
sub _lower_break_stmt {
  my ($self, $stmt, $vi, $tail_ctx) = @_;
  my $bs = Pl::Stmt::break_shape($stmt);
  my $kw = $bs->{kw};
  if ($kw eq 'return') {
    # `return if COND` / `return unless COND`: after shifting `return` the
    # modifier keyword is at index 0, which _split_modifier (scans from 1)
    # would miss — mis-lowering to (p-return (p-if COND)).  Detect a leading
    # modifier here; the value expr is then empty (return undef/()).
    my ($expr, $mod, $cond) = @$bs{qw(expr mod cond)};
    return $self->_fallback_stmt($stmt) if _modifier_needs_fallback($mod);
    # A multi-element return list gates to v1, whose expression machinery
    # knows list-operator arity and spreads true top-level commas as
    # separate p-return args.  v2's native lowering gets both variants
    # wrong: a LIST-VALUED element makes the native list construction emit
    # (vector … (p-flatten @a) …), which p-return does NOT splice
    # (`return (0,@a)` leaked the marker); an all-scalar comma list emits
    # one (if *wantarray* (vector …) (progn …)) arg, which wrongly treats
    # a :void caller context — toplevel, sort comparator — as list where
    # the macro's spread dispatch is (eq *wantarray* t) (sort.t "Ret: blk
    # ret", s308).  Detection is STRUCTURAL — a comma among the statement's
    # own tokens (`return $a, $b` and `return bless \$x, "C"` both gate;
    # only the expression parser could tell them apart) or inside a lone
    # parenthesized list (`return ($a, $b)`).  Commas nested in call
    # parens (`return f($a, $b)`) stay native.  Whole-stmt gate, so a
    # trailing if/unless modifier rides along.  Single list-valued returns
    # (`return @a` / `return map …`) are NOT wrapped in a vector and work.
    return $self->_fallback_stmt($stmt) if $bs->{top_comma};
    # ── TAIL POSITION (task #994, Kind-A gate `tail-return`) ─────────────
    # This `return` IS the sub body's last statement, so its value is the
    # frame's value and reaches the caller through the very same
    # `(p-sub-frame …)` exit an implicit tail does.  The throw to :p-return
    # is then pure overhead.  `p-return-value` is NOT: two of its arms fire
    # on a value the frame exit does not touch (an ARRAY in scalar context
    # is its element COUNT, raw nil in list context is the empty list), and
    # dropping them made `(return @a) . ""` print ARRAY(0x1) where perl
    # prints 3 (probed, scratch/arrctx.pl).  `p-tail-value` is that call
    # with its IDENTITY fast path inlined -- two type tests for the
    # ordinary scalar return.  What is saved is the throw, the catch, the
    # *wantarray* rebind and the out-of-line call: ~10 % of fib(27).
    #
    # The CONTEXT is the one thing that must be re-supplied: `p-return`
    # evaluates its value under *pcl-caller-wantarray*, and under the
    # sub-body :void regime the ambient *wantarray* is :void.  Wrap in
    # p-caller-ctx exactly when that regime is active — when it is not, no
    # bind was ever emitted and *wantarray* still IS the caller's.
    # A statement MODIFIER is excluded (the value is then conditional; that
    # is _modifier_ret_form's business), and a comma list has already gated
    # to v1 above.
    # THE FACT before the switch (task #1213): `--facts` prints the licence
    # on the general `p-return` form when PCL_OPT has the emission off.
    my $tail_ok = (!$mod
                   && defined $self->{_body_tail_stmt}
                   && $self->{_body_tail_stmt} == refaddr($stmt)) ? 1 : 0;
    if ($tail_ok && Pl::Passes::enabled('tail-return')) {
      my $tform = @$expr
        ? ['p-tail-value', $self->_lower_expr($expr, $stmt, 'inherit', 1)]
        : ['p-return-empty'];
      return Pl::Passes::fact('tail-return', 1,
        $self->environment->wa_void_active
          ? Pl::CLForm::ctx_bind('*pcl-caller-wantarray*', $tform)
          : $tform);
    }
    # A returned call must see the CALLER's context (no *wantarray* bind).
    # Bare `return;` must be a ZERO-arg (p-return): in list context it
    # contributes 0 elements (`()`), scalar/void → undef.  `(p-return
    # (p-undef))` would wrongly yield a 1-element list in list context
    # (v1 emits the bare `(p-return)` — sub.t check_ret(-1) list).
    my $form = @$expr
      ? ['p-return', $self->_lower_expr($expr, $stmt, 'inherit', 1)]
      : ['p-return'];
    $form = Pl::Passes::fact('tail-return', $tail_ok, $form);
    $form = $self->_unit_return_form($stmt, $form);
    return _apply_modifier($form, $mod, $cond, $self, $stmt, $tail_ctx);
  }
  # goto/next/last/redo: keep the keyword and let the ORIGINAL expression
  # machinery lower the whole thing (goto &sub tail-calls with the LIVE @_;
  # the $body_uses_args gate in _lower_sub has already kept the @_ binding
  # for any sub whose body mentions goto, so the forwarded @_ exists).
  my ($expr, $mod, $cond) = @$bs{qw(expr mod cond)};
  return $self->_fallback_stmt($stmt) if _modifier_needs_fallback($mod);
  my $form = $self->_lower_expr($expr, $stmt);
  return _apply_modifier($form, $mod, $cond, $self, $stmt, $tail_ctx);
}

# `$s = "${s}REST"` on the str-buffer slot NAME (STR = VarAnnotator::
# append_rest's answer).  The string is lowered whole and its first piece --
# the variable itself -- taken off: the other pieces are all evaluated before
# anything is appended, so a REST that reads `$s` reads the old value.  A
# string whose form is not that shape keeps the plain store.
sub _append_interp_form {
  my ($self, $name, $str, $vi, $stmt) = @_;
  my $sym  = cl_sym($name);
  my $form = $self->_lower_expr([$str], $stmt, undef, 1);
  return ['setf', $sym, _wrap_freeze($vi->{$name}, $name, $form)]
    if !(ref $form eq 'ARRAY' && @$form > 2 && $form->[0] eq 'p-string-concat'
         && !ref $form->[1] && $form->[1] eq $sym);
  my @pieces = @$form[2 .. $#$form];
  my $lit = @pieces == 1 && !ref $pieces[0] && $pieces[0] =~ /\A"/;
  return [$lit ? '%pcl-str-append' : '%pcl-str-append-interp', $sym, @pieces];
}

# The expression statement (Pl::Stmt kind expr, and every kind _lower_stmt
# lowers as an expression); the spans come from Pl::Stmt::expr_shape.
sub _lower_expr_stmt {
  my ($self, $stmt, $vi, $tail_ctx) = @_;


  # -- plain expression statement
  my $x = Pl::Stmt::expr_shape($stmt);

  # Bare `...` (yada yada): dies "Unimplemented at $0 line N." — a STATEMENT
  # form v1 handles above its expression parse (Parser.pm), so the seam
  # cannot lower it.  Native mirror of v1's emission; also fixes the file-
  # level bare `...` (broken PARSE ERROR raw before task #78).
  if ($x->{yada}) {
    my $line = $x->{line};
    return ['p-die', '"Unimplemented"', ':loc',
            ['format', 'nil', '"~A line ~D"', ['to-string', ['unbox', '$0']], $line]];
  }

  my ($expr, $mod, $cond) = @$x{qw(expr mod cond)};
  # while/until/for/foreach statement modifiers (and do{}while, which splits
  # the same way) are outside the native subset — whole-statement fallback
  # through v1, which owns their loop/do-while semantics.
  return $self->_fallback_stmt($stmt) if _modifier_needs_fallback($mod);

  # `()` as the value of its body (`sub f { … ; () }`): the empty list, not
  # raw NIL (#2680, _empty_value_form).
  return $self->_empty_value_form($tail_ctx)
    if !$mod && defined $tail_ctx && "$tail_ctx" eq 'inherit'
    && _is_empty_list_expr($expr);

  # A postfix `EXPR if/unless COND` whose value is the sub's return ($tail_ctx
  # defined) yields the COND value when the body is skipped (`sub f { 5 if 0 }`
  # → 0), like a block bare-if — same ret-var transform as the block form.
  # The body lowers in the TAIL's context like a plain expression tail would
  # (s308b): a map tail is LIST, so `map { (A, B) if C }` keeps both
  # elements — the default lowering flattened the list to its last element.
  if (defined $tail_ctx && $mod && $mod =~ /^(?:if|unless)$/) {
    # The ret-var name and the CONDITION are built here, before the body, so
    # this site's lowering order is unchanged; the shape itself is
    # _modifier_ret_form, shared with _apply_modifier (task #920).
    my $ret = '--pcl-if-ret--' . $self->{_if_ret_counter}++;
    my $condform = $self->_lower_expr($cond, $stmt, undef, 1);
    return $self->_restore_caller_wa($tail_ctx,
           _modifier_ret_form($mod, $ret, $condform,
                              $self->_lower_expr($expr, $stmt, $tail_ctx)));
  }

  # `$x = RHS;` on a let-bound scalar → native form: `setf` when $x is a raw
  # (unboxed) slot — RHS proven arithmetic by VarAnnotator, so the stored
  # value is a raw number — else `p-my-=` (box-set; never the special-
  # proclaiming p-scalar-=).
  # (`$name` is the PERL name -- the key of $vi -- and every token emitted for
  # it is cl_sym's spelling, the one the binding and the reads use: a bare
  # non-ASCII `$é` reads as another symbol under :invert, #5514.)
  my $as = $x->{assign};
  if ($as && $as->{op} eq '=' && !$self->{_file_lex_renamed}{ $as->{name} }) {
    my $name = $as->{name};
    # `$s = $s . REST` / `$s = "${s}REST"` on a str-buffer slot IS the append
    # — the same predicate VarAnnotator counted as the slot's `.=` write
    # (s494p, #2098; #6782).
    if ($vi->{$name} && $vi->{$name}{strbuf}) {
      my @rest = Pl::VarAnnotator::append_rest($expr);
      return refaddr($rest[0]) == refaddr($as->{rhs}[0])
             ? $self->_append_interp_form($name, $rest[0], $vi, $stmt)
             : ['%pcl-str-append', cl_sym($name), $self->_lower_expr(\@rest, $stmt)]
        if @rest;
    }
    my $rhs = $as->{rhs};
    if ($vi->{$name} && $vi->{$name}{unboxable}) {
      return ['setf', cl_sym($name),
              _wrap_freeze($vi->{$name}, $name, $self->_lower_expr($rhs, $stmt, undef, 1))];
    }
    if ($self->{_let_bound_vars}{$name}) {
      return ['p-my-=', cl_sym($name), $self->_lower_expr($rhs, $stmt, undef, 1)];
    }
  }

  # `$x OP= RHS;` (coercing compound op) on a RAW slot → the op's -raw macro
  # twin, e.g. (p-incf-raw $x …) = (setf $x (+ (to-number $x) …)).
  # VarAnnotator leaves $x unboxable only when EVERY compound write is a
  # coercing op at native statement root (its %RAW_COMPOUND regime), so this
  # branch and the verdict key on the same shape; a boxed $x falls through to
  # the generic path (p-incf … = box-set), unchanged from before task #62.
  if ($as && !$self->{_file_lex_renamed}{ $as->{name} }) {
    my $name   = $as->{name};
    my $sym    = cl_sym($name);
    my $rawmac = Pl::VarAnnotator::raw_compound_macro($as->{op});
    if ($rawmac && $vi->{$name} && $vi->{$name}{unboxable}) {
      # S1 str-buffer slot: `.=` appends in place (fill-pointer extend)
      # instead of the allocate-a-fresh-concatenation -raw twin.
      return ['%pcl-str-append', $sym,
              $self->_lower_expr([@$expr[2 .. $#$expr]], $stmt)]
        if $vi->{$name}{strbuf} && $as->{op} eq '.=';
      # Kind-A `numeric-slot' (task #1183): a slot VarAnnotator proved can
      # only ever hold a plain number needs no overload guard, and the guard's
      # cost is its BRANCH, not its tests (-62.5 % on the 4e6 `*=`/`%=` loop;
      # see %compound-arith-form).  Only the ops whose runtime template reads
      # the marker are given it.
      my $numfact = ($vi->{$name}{numonly}
                     && Pl::VarAnnotator::numeric_marker_op($as->{op}))
                    ? 1 : 0;
      my @marker = ($numfact && Pl::Passes::enabled('numeric-slot'))
                   ? (':numeric') : ();
      my $rhs = $self->_lower_expr([@$expr[2 .. $#$expr]], $stmt);
      # Under `use integer' the integer family's compound form, raw store
      # (task #3781) -- the SAME region question (this statement's answer,
      # published by _publish_strict_refs) and the same form ExprToCL's boxed
      # path asks (gen_binary_op_form), so a raw and a boxed `$x += 2.5`
      # cannot disagree.
      my $int = $self->fallback_parser->lex_home->{_use_integer_stmt}
              ? Pl::ExprToCL::integer_compound_form($as->{op}, $sym, $rhs, 1,
                                                    @marker)
              : undef;
      return Pl::Passes::fact('numeric-slot', $numfact,
        $int // [$rawmac, $sym, $rhs, @marker]);
    }
  }

  # `$x++;` / `++$x;` / `--$x;` / `$x--;` as its own statement on a RAW slot
  # (A-num): VarAnnotator allows the root-incdec event only when every other
  # write is numeric-valued, so the numeric -raw twin matches perl (magical
  # string increment is unreachable).  A postfix incdec in TAIL position
  # returns the OLD value — prog1.
  if (my $id = $x->{incdec}) {
    my ($name, $opc, $post) = @$id{qw(name op post)};
    if (!$self->{_file_lex_renamed}{$name}
        && $vi->{$name} && $vi->{$name}{unboxable}) {
      my $numfact = $vi->{$name}{numonly} ? 1 : 0;
      my $sym  = cl_sym($name);
      my $form = [$opc eq '++' ? 'p-incf-raw' : 'p-decf-raw', $sym,
                  ($numfact && Pl::Passes::enabled('numeric-slot'))
                    ? (':numeric') : ()];
      $form = Pl::Passes::fact('numeric-slot', $numfact, $form);
      return ($post && defined $tail_ctx) ? ['prog1', $sym, $form] : $form;
    }
  }

  # Statement position: the value is discarded (void) — except for a block
  # tail whose value the enclosing sub returns ($tail_ctx = 'inherit').
  my $vctx = $tail_ctx // ':void';
  # `delete $h{K};' / `delete $r->{K};' / `pop @a;' / `shift;' / `splice(@a,
  # ...);' as a whole VOID statement (Pl::Stmt::drop_value_shape): the
  # dropped element(s) are flushed when one holds an escaped output handle, as
  # `undef $x;' flushes the variable's (task #4794 shape 4, #5354; ir-spec
  # §6.5b) -- the statement's own value, read once.  A void `splice' is
  # lowered in LIST context there, so its value is every removed element (the
  # value is discarded: nothing else reads the context).  Gated with that flush
  # (`fh-scope-close').  In EVAL text the statement's value may be the eval's
  # own (its last statement is lowered `inherit`: the eval site's context is a
  # run-time fact), and an `eval q{ delete $h{fh} };` drops the element all
  # the same -- the wrap returns the value it flushed, so it serves the tail
  # too (k-09, #5255).
  # A sub's (or a block's) TAIL drops the same way (#5405, s543m: `sub close_it
  # { delete $self->{fh} }` is the ordinary spelling): the wrap returns the
  # value it flushed, read once, in the context the tail inherits.
  # An `if' / `unless' modifier (the only ones that reach here) wraps the
  # flushing form, so the flush runs exactly when the statement does (`$h{fh}
  # = undef if $done;', the s543m review's F1 row 16; a TAIL with a modifier
  # took the early return above and is not flushed).
  my $drop_ok = (!$mod || $mod eq 'if' || $mod eq 'unless')
    && Pl::Passes::enabled('fh-scope-close')
    && ($vctx eq ':void' || "$vctx" eq 'inherit');
  my $drop = $x->{drop_value} && $drop_ok;
  my $form = $self->_lower_expr($expr, $stmt,
    ($drop && $x->{drop_value} eq 'list' && $vctx eq ':void') ? 1 : $vctx);
  # (Outside eval text a TAIL flushes only when its caller discards the value:
  # `my $fh = $o->take_fh` keeps the handle -- the macro's `:tail`.)
  $form = ['p-flush-dropped-value', $form,
           ("$vctx" eq 'inherit' && !$self->eval_mode) ? (':tail') : ()] if $drop;
  # `$h{K} = undef;' / `$r->{K} = undef;' / `$a[I] = undef;' (#5405): the OLD
  # element is flushed before the store (p-flush-dropped-store: the key once,
  # the slot PEEKED -- no FETCH, nothing vivified).  Only the store forms the
  # macro knows, whose container is a plain variable and a holder the clear's
  # flush would read too (_drop_store_form_p: a promoted, `our' or qualified
  # aggregate included, the s543m review's F1).
  $form = ['p-flush-dropped-store', $form]
    if $x->{drop_store} && $drop_ok && _drop_store_form_p($form);
  # A BAREWORD ALONE AS A STATEMENT is perl's STRING CONSTANT, not a call
  # (task #1249(7)) — rewritten IN the lowered form, so every context wrap the
  # ordinary lowering put around the call is preserved exactly.
  if ($x->{bareword}) {
    $form = $self->_rewrite_bareword_stmt($x->{bareword}, $form);
  }
  # A void FALLBACK `m//g` match must bind *wantarray* :void explicitly: v1 adds
  # this wrap at the statement level, but _parse_expression(VOID_CTX) does not, so
  # the /g match would inherit the CALLER's list context dynamically and match
  # GLOBALLY (`$a =~ /(.)/g;` in a list-called sub advanced through the whole
  # string, so `$1` was the LAST char, not the first).  Narrowed to g-matches
  # only — wrapping EVERY void statement is both wrong (over-scopes wantarray)
  # and needless overhead (it perturbed `print $i;` shapes and every call).
  # Under an active sub-body :void regime the ambient is already :void.
  if ($vctx eq ':void'
      # (every expression lowers through the one generator now — the old
      # native/fallback distinction that lived here is gone, Phase A)
      && _stmt_has_global_match($stmt)
      && !$self->environment->wa_void_active) {
    $form = Pl::CLForm::ctx_bind(':void', $form);
  }
  return $self->_restore_caller_wa($tail_ctx,
         _apply_modifier($form, $mod, $cond, $self, $stmt));
}

# Perl parses `$x = A, B` / `$x = A or B` as `($x = A), B` / `($x = A) or B`
# — assignment (and OP=) binds TIGHTER than `,`/`=>`/`or`/`and`/`xor`.
# Splitting the statement tokens at the operator would fold such a tail into
# the RHS (op/lex_assign.t: `$a = readlink 'x', 'y'` must leave $a undef; a
# folded `$a = 0 or f()` assigned f()'s value).  A depth-0 operator below
# assignment precedence therefore disqualifies the native token split; the
# generic expression machinery owns the whole statement instead — including
# the parenless list-op ambiguity (`$x = f 1, 2`, where the comma DOES belong
# to the call).  Structures (parens/braces) are single PPI children, so a
# scan over the statement's schildren only sees depth-0 operators.  An
# unboxable (raw-slot) $x cannot be stranded by this reroute: a comma/or
# statement write is not an arithmetic native-root event under either token
# association, so VarAnnotator has already left such variables boxed.
sub _tail_below_assign_prec {
  my ($expr) = @_;
  return defined _lowprec_idx($expr, 2) ? 1 : 0;
}

# The below-assignment precedence table itself lives in
# Pl::PExpr::TokenUtils (task #138) — v1's `local` handler needs the same
# classification, and neither statement parser may depend on the other.
# These two are thin local names for it.
sub _lowprec_idx        { Pl::PExpr::TokenUtils::lowprec_idx(@_) }

# Is $form exactly ONE scalar assignment to $name, and nothing else?  Then the
# depth-0 low-prec token _lowprec_idx saw was a list-operator argument
# separator, not a statement tail — PExpr consumed it into the RHS.  Returns
# the RHS form, or undef for every other shape (a comma expression, a raw
# seam string, an assignment to something else).  Used by the #298 re-route in
# _lower_block; deliberately exact, since the caller's fallback is a refusal.
sub _sole_assign_rhs {
  my ($form, $name) = @_;
  return undef unless ref($form) eq 'ARRAY' && @$form == 3;
  my ($head, $target) = @{$form}[0, 1];
  return undef if ref $head || ref $target;
  return undef unless defined $head && defined $target;
  return undef unless $head eq 'p-scalar-=' || $head eq 'p-my-=';
  return undef unless $target eq $name;
  return $form->[2];
}
sub _lowprec_split_safe { Pl::PExpr::TokenUtils::lowprec_split_safe(@_) }

# Leaf-level tail wrap under the sub-body :void regime (task #60): the body
# bound *wantarray* to :void once, but a tail (implicit-return) statement's
# value must be computed in the CALLER's context — restore it from
# *pcl-caller-wantarray* for this one statement.  Applied at the innermost
# expression statement (compound tails thread $tail_ctx down to their branch
# leaves), never around a whole compound — its non-tail inner statements must
# stay in the :void ambient.  Explicit `return` never reaches here (Break
# branch; the p-return macro restores the caller context itself).
sub _restore_caller_wa {
  my ($self, $tail_ctx, @forms) = @_;
  return @forms
    unless defined $tail_ctx && "$tail_ctx" eq 'inherit'
    && $self->environment->wa_void_active && @forms;
  return Pl::CLForm::ctx_bind('*pcl-caller-wantarray*', @forms);
}

# ── A VALUE OF "NOTHING" (task #2680, ir-spec §5) ─────────────────────────────
# perl's value of an EMPTY body — a sub, a `do`/`eval` block, a taken if/unless
# branch, a bare block — and of a body whose last statement is the empty list
# `()`, is the EMPTY LIST in list context and undef in scalar context: exactly
# what a bare `return;` yields (rule 11: the sibling), without the throw.  The
# body used to end in nothing / `(progn)`, i.e. raw NIL, which a list site
# keeps as ONE undef element (`(e3(), 1)` had 2 elements where perl has 1).
# Only for an 'inherit' tail — the value's context is the reader's: map's
# LIST tail already treats NIL as zero elements, and statement position has no
# value.  The form reads *wantarray*; under the sub-body :void regime the
# caller's context is restored first, as for every tail.
sub _empty_value_form {
  my ($self, $tail_ctx) = @_;
  return ($self->_restore_caller_wa($tail_ctx, ['p-return-empty']))[0];
}

# `()`, `( )`, `(())` — a parenthesised list with nothing in it, at any depth.
sub _is_empty_list_expr {
  my ($expr) = @_;
  return 0 if !(@$expr == 1 && $expr->[0]->isa('PPI::Structure::List'));
  my @in = $expr->[0]->schildren;
  return 1 if !@in;
  return 0 if !(@in == 1 && $in[0]->isa('PPI::Statement'));
  return _is_empty_list_expr([_strip_semi($in[0]->schildren)]);
}

# True if the statement contains an `m//g` match (list-vs-scalar context
# sensitive).  s///g / tr///g are not context-sensitive (they act globally in
# any context), so they are excluded.
# A BAREWORD standing alone as a whole STATEMENT (task #1249(7)).
#
# perl decides this at COMPILE time and answers a STRING CONSTANT: under `no
# strict subs` a name that is not callable there is its own text, so `PERL;`
# as a file's last statement is a NO-OP ("Useless use of a constant in void
# context") and `sub f { FOO }` returns "FOO".  PCL emitted `(pl-PERL)` and
# died "Undefined subroutine &main::PERL called", killing the whole run —
# ir-conform 213-oo and 239-refs match perl's stdout byte for byte and differ
# ONLY in that exit code.
#
# #266's THREE-VALUED classifier decides, and its two negatives are not
# interchangeable here either — this is the SAME asymmetry at a new site:
#   yes     – callable at this point: the call stands, unchanged.
#   not-yet – this file declares the name BELOW, so the compiler has POSITIVE
#             knowledge that perl does not know it here: perl's answer, the
#             STRING, is emitted directly.
#   no      – nothing this compiler can see, and PCL's callable set is
#             INCOMPLETE (a `use` whose export list the prototype scan could
#             not read).  Guessing either way is wrong, so the question goes
#             to the IMAGE: `p-bareword-value` calls the sub if one exists at
#             that name and otherwise answers the string.  Both outcomes are
#             perl's; the emission it replaces died in both directions.
#
# TWO GUARDS, both measured by corpus-diff rather than reasoned about:
#   * a name the EMITTER maps to a runtime builtin (`study;`, `reset;` — real
#     perl builtins that Config's arity table does not carry, so the
#     classifier answers `no`) must keep its `(p-study)` call.  The emitter's
#     own naming rule answers that, through Pl::ExprToCL::source_call_is_builtin
#     (a non-keyword runtime name is a sub call there too, #1611);
#   * the rewrite happens IN the lowered form, replacing only the `(pl-NAME)`
#     node, so every context wrap the ordinary lowering built around the call
#     — `p-void-ctx`, a sub-body regime, a tail's caller context — is kept.
sub _rewrite_bareword_stmt {
  my ($self, $word, $form) = @_;
  my $name = $word->content // '';
  return $form if $name !~ /\A[^\W\d]\w*(?:(?:::|')[^\W\d]\w*)*\z/;
  return $form if Pl::ExprToCL::source_call_is_builtin($name);
  my $expr_o = Pl::PExpr->new(
    environment   => $self->environment,
    parser        => $self->fallback_parser,
    analysis_only => 1,
  );
  my $verdict = $expr_o->_bareword_callable_here($name, $word);
  return $form if $verdict eq 'yes';
  # The shape test above admits only word characters, `::` and `'`, so nothing
  # in the name needs CL string escaping.
  my $lit = '"' . $name . '"';
  my $new = $verdict eq 'not-yet' ? $lit : ['p-bareword-value', $lit];
  my ($out, $hits) = _swap_lone_call($form, $new);
  # The statement is ONE word, so the lowering holds exactly one call node.
  # Anything else means the shape assumption broke: leave the emission alone
  # rather than rewrite something this rule was not measured against.
  return $hits == 1 ? $out : $form;
}

# Replace the single `(pl-NAME)` / `(PKG::pl-NAME)` call node inside FORM with
# NEW.  Returns (form, hit-count) — the caller only accepts a count of one.
sub _swap_lone_call {
  my ($form, $new) = @_;
  return ($form, 0) if !ref($form) || ref($form) ne 'ARRAY';
  if (@$form == 1 && !ref($form->[0]) && defined $form->[0]
      && $form->[0] =~ /(?:\A|::|\|)pl-/) {
    return ($new, 1);
  }
  my ($hits, @out) = (0);
  for my $part (@$form) {
    my ($p, $h) = _swap_lone_call($part, $new);
    $hits += $h;
    push @out, $p;
  }
  return (\@out, $hits);
}

sub _stmt_has_global_match {
  my ($stmt) = @_;
  for my $t (@{ $stmt->find('PPI::Token::Regexp::Match') || [] }) {
    my %m = $t->get_modifiers;
    return 1 if $m{g};
  }
  return 0;
}

# THE MATCH-VARIABLE SCOPE OF A BLOCK (task #684, s550b; docs/ir-spec.md
# "Match variables").  perl puts the match variables ($1.., $&, @-, %+) back
# when it leaves a block: an if / elsif / else / unless block, a bare block, a
# while / until / foreach / C-for LOOP (once, around the whole loop), a
# C-for's body (per iteration), a map / grep / sort / do block.  The lowered
# forms are wrapped in p-match-scope ONLY when the walk p-sub-frame's
# :no-match gate uses finds a match-state writer in them, so a block that
# cannot match costs nothing.  ONE helper for every site (rule 11).  A block a
# loop control can jump out of takes the `:exits` shape (an unwind-protect);
# every other block the cheap one (restored at its normal exit only: a die is
# restored by the eval that catches it) -- the unwind-protect in every block
# cost re/pat.t's compile 57 % more memory and the run its heap (s550b).
sub _match_scoped {
  my ($self, @forms) = @_;
  return @forms if !@forms;
  my ($writes, $exits) = Pl::Manifest::match_scope_facts(@forms);
  return @forms if !$writes;
  return (['p-match-scope', ($exits ? (':exits') : ()), @forms]);
}

# A while / until loop Pl::Parser::_desugar_loop_modifiers made from a
# statement MODIFIER (`EXPR while COND;`) is not a match-variable scope in
# perl, where the block loop is: that pass records each one it made.
sub _from_loop_modifier {
  my ($self, $stmt) = @_;
  my $made = $self->fallback_parser->{_modifier_loops} or return 0;
  return $made->{ $stmt->line_number . "\0" . $stmt->content } ? 1 : 0;
}

# A foreach LIST and a C-for INIT run BEFORE perl enters the loop's scope, so
# a capture they leave survives the loop (`for ("a1" =~ /(\w)(\d)/) {}`
# leaves $1 "a").  The loop is wrapped only when that head writes nothing;
# the loop form is found under the lets its variable needs -- a `my` INIT is
# such a let's binding (`for (my $i = f() =~ /(x)/ ...; ...)`), read too --
# and a shape not found answers TRUE (no wrap: the state as before #684,
# never a new wrong).
sub _loop_head_writes {
  my ($form) = @_;
  while (ref $form eq 'ARRAY' && @$form) {
    my $h = $form->[0];
    if (!ref $h && $h =~ /\Ap-(foreach|for)(?:-|\z)/) {
      my $spec = $form->[1];
      return 1 if ref $spec ne 'ARRAY';
      my @head = @$spec[($1 eq 'foreach' ? 2 : 1) .. $#$spec];
      return @head ? Pl::Manifest::may_write_match_state(@head) : 0;
    }
    return 1 if !ref $h && $h eq 'p-let' && ref $form->[1]
      && Pl::Manifest::may_write_match_state($form->[1]);
    $form = $form->[-1];
  }
  return 1;
}

sub _lower_compound {
  my ($self, $stmt, $vi, $tail_ctx) = @_;
  my $c = Pl::Stmt::compound_shape($stmt);
  my @k = @{ $c->{k} };

  # Optional leading `LABEL:` — rides along on loops (`OUTER: while …`) and
  # bare blocks (`SKIP: { … }`).  Standalone labels (goto targets) and
  # labeled if/unless stay TODO → v1.
  my $label = $c->{label};
  die "Parser2 TODO: standalone label\n" if $c->{ckind} eq 'empty';

  # Bare block { … } = a loop-once: last/next/redo all work inside it.
  if ($c->{ckind} eq 'block') {
    # `{ … } continue { … }` (labelled or not) keeps the continue INSIDE the
    # compound (PPI §51, fixed on PCL's PPI branch).
    my $cont = $c->{cont};
    die "Parser2 TODO: continue without a block\n" if $c->{cont_missing};
    # The dynamic-loop-exit licence (task #1022 half (b)): a bare block is a
    # loop-once, so a `last` from a sub it calls exits it — perl-tests
    # loopctl.t's `dynamically scoped` row and t/op/rt119311.t's six
    # `{ foo(sub { …; last }) }` sites are exactly this shape.  A `continue`
    # block used to decline (it sits after the tagbody, where the wrapper could
    # not re-enter it); it is now handed to p-dyn-once, which runs it on a
    # caught `next` and skips it on a `last` as perl does (task #1161).
    # The continue block is scanned too: it runs inside the frame, so a sub it
    # calls can exit the block (`{ } continue { f() }` with `sub f { last }` —
    # probed vs perl).  The compound-loop path already scans its whole
    # statement for the same reason (see _dyn_keys).
    my $dyn = $self->_dyn_keys([$c->{block}->schildren,
                                defined $cont ? $cont->schildren : ()]) ? 1 : 0;
    return ($self->_match_scoped(
      $self->_lower_bare_block($c->{block}, $label, $vi, $cont, $tail_ctx, $dyn)))[0];
  }

  my $kw = $c->{kw};
  die "Parser2 TODO: label on non-loop compound '$kw'\n"
    if defined $label && !$c->{loop};

  return $self->_lower_if_stmt($c, $stmt, $vi, $tail_ctx) if $c->{ckind} eq 'if';

  # The dynamic-loop-exit licence is read from the UNTOUCHED tokens, before
  # any lowering: PExpr's cleanup mutates them destructively.
  my @dyn = $self->_dyn_keys(\@k);

  if ($c->{ckind} eq 'while') {
    my $mod = $self->_from_loop_modifier($stmt);   # read before PExpr's cleanup
    my $loop = $self->_lower_while_stmt($c, $stmt, $vi, $tail_ctx, \@dyn);
    return $mod ? $loop : ($self->_match_scoped($loop))[0];
  }

  # PPI 1.291 sometimes hands a foreach's parenthesised LIST a
  # PPI::Structure::For instead of a Structure::List — measured on
  # `for my $sub (sub :lvalue {$_}, sub :lvalue {return $_})` (op/sub_lval.t,
  # #268), where the anon-sub blocks inside the parens confuse its lexer.  The
  # source shape decides, not PPI's class name: a C-style `for` NEVER has a
  # loop VARIABLE before the parens, and it always has `;` separators.  Fix it
  # here, before either branch reads @k, so the whole foreach path (range
  # split, aliasing, loop-var scoping) sees the list it would have seen.
  # Same lexer, same class of failure as #253 — see docs/ppi-upstream-bugs.md.

  bless $c->{rebless}, 'PPI::Structure::List' if $c->{rebless};
  if ($c->{ckind} eq 'for-c') {
    my $loop = $self->_lower_cfor_stmt($c, $stmt, $vi, $tail_ctx, \@dyn);
    return _loop_head_writes($loop) ? $loop : ($self->_match_scoped($loop))[0];
  }

  if ($c->{ckind} eq 'foreach') {
    my $loop = $self->_lower_foreach_stmt($c, $stmt, $vi, $tail_ctx, \@dyn);
    return _loop_head_writes($loop) ? $loop : ($self->_match_scoped($loop))[0];
  }

  # `try BLOCK catch (VAR) BLOCK [finally BLOCK]` — perl 5.34's feature 'try'.
  # The finally block is the one after the `finally` word (PCL's PPI keeps it
  # in the Compound, docs/ppi-upstream-bugs.md §18).  Everything else about the
  # construct is in the p-try macro's docstring — this end only has to hand it
  # three lowered blocks and the catch variable's CL name.
  return $self->_lower_try_stmt($c, $stmt, $vi, $tail_ctx) if $c->{ckind} eq 'try';

  die "Parser2 TODO: compound '$kw'";
}

sub _lower_if_stmt {
  my ($self, $cs, $stmt, $vi, $tail_ctx) = @_;
  # Collect (keyword, condition, block) clauses: if/unless, elsif*, else?.
  my @clauses = @{ $cs->{clauses} };
  # #1747: a clause block on a nested goto's path (_goto_nested_fire) --
  # with the entry flag F set, every earlier test is skipped and this
  # clause's test is taken: `(p-if F nil TEST)` / `(p-if F 1 TEST)`.
  if (my $br = $self->{_goto_disp} && $self->{_goto_disp}{branch}) {
    my ($t) = grep { $br->{ refaddr $clauses[$_]{block} } } 0 .. $#clauses;
    if (defined $t) {
      my $F = $br->{ refaddr $clauses[$t]{block} };
      $clauses[$_]{steer} = [$F, $_ == $t ? '1' : 'nil'] for 0 .. $t;
    }
  }
  my $steer = sub {
    my ($c, $test) = @_;
    return $c->{steer} ? ['p-if', @{ $c->{steer} }, $test] : $test;
  };
  # A `my` declared in any condition head scopes to the whole construct —
  # register the names as let-bound around cond+body lowering, then wrap the
  # result in a fresh boxed let (lexical shadow of any outer same-named var).
  my @cond_mys = $self->_cond_my_names(map { $_->{cond} } @clauses);
  my (%sv_live, %sv_lb);
  if (@cond_mys) {
    %sv_live = %{ $self->{_live_lex} // {} };
    %sv_lb   = %{ $self->{_let_bound_vars} // {} };
    $self->_reg_lex(@cond_mys);
  }
  my $result;
  # A bare if/unless (no else) whose value is the enclosing sub's return
  # ($tail_ctx defined) returns, in Perl, the CONDITION value when false
  # (`sub f { if(0){5} }` → 0) and the body value when true.  Replicate v1's
  # `--pcl-if-ret--` ret-var transform natively: each cond is captured into
  # RET *and* used as the test (so a false chain leaves RET = the last cond),
  # each taken branch overwrites RET with its body value, and the whole form
  # yields RET.  (An empty true branch → RET = nil = undef, matching perl; v1
  # wrongly keeps the cond there — the documented not-supported corner.)
  if (defined $tail_ctx && (!@clauses || $clauses[-1]{kw} ne 'else')) {
    my $ret = '--pcl-if-ret--' . $self->{_if_ret_counter}++;
    my $chain = 'nil';
    for my $c (reverse @clauses) {
      my $test = ['setf', $ret, $self->_lower_expr([_cond_parts($c->{cond})], $stmt, undef, 1)];
      $test = ['p-!', $test] if $c->{kw} eq 'unless';
      $test = $steer->($c, $test);
      $chain = ['p-if', $test,
                ['setf', $ret, ['progn', $self->_match_scoped(
                  $self->_lower_scope([$c->{block}->schildren], $vi, $tail_ctx))]],
                $chain];
    }
    $result = ['let', ['list', ['list', $ret, 'nil']], $chain, $ret];
  }
  else {
    # Build nested p-if forms from the tail (else innermost) outward.
    # A tail if/unless is the enclosing block's VALUE — its branch blocks
    # inherit $tail_ctx (loop/plain compounds don't propagate values).
    my $form;
    if (@clauses && $clauses[-1]{kw} eq 'else') {
      my $c = pop @clauses;
      $form = ['progn', $self->_match_scoped(
        $self->_lower_scope([$c->{block}->schildren], $vi, $tail_ctx))];
    }
    while (my $c = pop @clauses) {
      my $cond = $self->_lower_expr([_cond_parts($c->{cond})], $stmt, undef, 1);
      $cond = ['p-!', $cond] if $c->{kw} eq 'unless';
      $cond = $steer->($c, $cond);
      $form = ['p-if', $cond,
               ['progn', $self->_match_scoped(
                 $self->_lower_scope([$c->{block}->schildren], $vi, $tail_ctx))],
               (defined $form ? ($form) : ())];
    }
    $result = $form;
  }
  if (@cond_mys) {
    $self->{_live_lex} = \%sv_live;
    $self->{_let_bound_vars} = \%sv_lb;
    $result = $self->_wrap_cond_mys(
                $self->_fh_late_store($stmt, $result, @cond_mys), @cond_mys);
  }
  return $result;
}

sub _lower_while_stmt {
  my ($self, $c, $stmt, $vi, $tail_ctx, $dyn) = @_;
  my ($label, $kw, @k, @dyn) = ($c->{label}, $c->{kw}, @{ $c->{k} });
  @dyn = @$dyn;
  my $cond_s = $c->{cond};
  # The FIRST Structure::Block is the loop body; a second (after `continue`)
  # is the continue block, handled by _continue_keys.
  my $block  = $c->{block};
  # `my` in the loop condition scopes to the loop — register + wrap (as for if).
  my @cond_mys = $self->_cond_my_names($cond_s);
  my (%sv_live, %sv_lb);
  if (@cond_mys) {
    %sv_live = %{ $self->{_live_lex} // {} };
    %sv_lb   = %{ $self->{_let_bound_vars} // {} };
    $self->_reg_lex(@cond_mys);
  }
  # `while ()` is perl's infinite loop — the empty condition is constant
  # TRUE, exactly as an empty COND section of a C-style `for` is (the arm
  # below spells that as `['list','t']`; `p-while`'s cond is a bare form, so
  # it is plain `t` here).  Without this the empty parts list reached
  # _lower_expr and died "Parser2: empty expression", taking the whole FILE
  # with it: HTTP::Tiny's `_do_timeout` writer loop is one such statement and
  # cost the dist 31 of its 32 test files (#1607's measurement, s481b).
  my @cond_parts = _cond_parts($cond_s);
  my $cond = @cond_parts ? $self->_lower_expr(\@cond_parts, $stmt, undef, 1) : 't';
  # Perl loop conditions whose value comes from each/readline/readdir/glob
  # terminate on *undef*, not false-but-defined ("0" line, each's index 0),
  # and a bare `<FH>` implicitly assigns to $_ — v1's _auto_defined_cond,
  # applied at the raw seam (native conds can't contain these calls).
  # v1 skips the rewrite for `until`, matching perl.
  $cond = $self->_auto_defined_raw($cond) if $kw eq 'while';
  # `until` is its own head, never `(p-while (p-! COND))`: the loop's VALUE
  # (a sub's last statement) is the condition's last value, and perl's until
  # leaves the RAW condition there, not its negation (#4281; ir-spec §6).
  # #3374 #6970: a condition `my` is a FRESH variable each iteration in perl
  # -- each test starts a new container, and the body rebinds the name to it,
  # so whatever keeps the variable (a reference, a closure) keeps its own
  # iteration's.  One that provably nothing keeps reuses its container.
  my @fresh = _cond_mys_fresh($cond_s, \@cond_mys, $vi);
  $cond = ['progn', (map { ['setf', cl_sym($_), _fresh_container($_)] } @fresh), $cond]
    if @fresh;
  my @body = $self->_lower_scope([$block->schildren], $vi);
  @body = (_decl_let([map { _decl_entry($_, _sigil_class($_), cl_sym($_), $vi) } @fresh], @body))
    if @fresh;
  my @cont = $self->_continue_keys(\@k, $vi);
  $cont[1] = _decl_let([map { _decl_entry($_, _sigil_class($_), cl_sym($_), $vi) } @fresh], $cont[1])
    if @fresh && @cont;
  my $result = [($kw eq 'until' ? 'p-until' : 'p-while'), $cond, _label_keys($label), @dyn,
                @body,
                @cont];
  if (@cond_mys) {
    $self->{_live_lex} = \%sv_live;
    $self->{_let_bound_vars} = \%sv_lb;
    $result = $self->_wrap_cond_mys(
                $self->_fh_late_store($stmt, $result, @cond_mys), @cond_mys);
  }
  return $result;
}

sub _lower_cfor_stmt {
  my ($self, $c, $stmt, $vi, $tail_ctx, $dyn) = @_;
  my ($label, @dyn) = ($c->{label}, @$dyn);
  # C-style for (INIT; COND; STEP) BLOCK.  Sections are POSITIONAL: an
  # empty one is a PPI::Statement::Null (`;`) placeholder, and trailing
  # empties are simply absent.  Empty init/step → no form; empty cond →
  # constant true (v1's _process_c_style_for defaults).
  my $block = $c->{block};
  # p-for IGNORES :continue and C-style-for + continue is invalid Perl anyway
  # — gate defensively (never legitimately reached).
  die "Parser2 TODO: C-style for with continue block\n"
    if $c->{has_continue};
  die "Parser2 TODO: for(;;) with extra sections" if $c->{nsections} > 3;
  my ($init_s, $cond_s, $step_s) = @$c{qw(init cond step)};

  # The whole C-for HEAD is one lexical scope, and every `my` in it scopes to
  # the loop — exactly like `while (my $x = …)`.  Save the lexical registries
  # before ANY of it registers and restore at every exit: a leak puts the
  # (unbound-after-the-let) name into a later sibling's string-eval capture
  # alist (bop.t %res section abort).
  my %saved_lb  = %{ $self->{_let_bound_vars} // {} };
  my %saved_lex = %{ $self->{_live_lex} // {} };

  # Multiple `my` decls in the init (`for (my $i = 0, my $j = 10; …)`) are the
  # comma operator: `(my $i = 0), (my $j = 10)`.  _single_scalar_decl would
  # misparse the whole comma-list as $i's RHS, so bind ALL declared counters in
  # a boxed let and lower the init as one expression (a progn of assignments,
  # matching v1) — no unboxing carve-out for the multi-counter case.
  my @init_mys = $init_s ? $self->_cond_my_names($init_s) : ();
  if (@init_mys >= 2) {
    my @head_mys = $self->_cond_my_names($cond_s, $step_s);
    $self->_reg_lex(@head_mys, @init_mys);
    my $initform = ['list', $self->_lower_expr([_strip_semi($init_s->schildren)], $stmt)];
    my $cond = $cond_s
      ? ['list', $self->_auto_defined_raw(
                   $self->_lower_expr([_strip_semi($cond_s->schildren)], $stmt, undef, 1))]
      : ['list', 't'];
    my $step = $step_s ? ['list', $self->_lower_stmt($step_s, $vi)] : ['list'];
    my @body = $self->_match_scoped($self->_lower_scope([$block->schildren], $vi));
    my $form = _decl_let([map { _decl_entry($_, ':box', '(make-p-box nil)', $vi) } @init_mys],
                ['p-for', $initform, $cond, $step, _label_keys($label), @dyn, @body]);
    $self->{_let_bound_vars} = \%saved_lb;
    $self->{_live_lex} = \%saved_lex;
    return $self->_wrap_cond_mys($form, @head_mys);
  }

  # A `my $i = INIT` init binds the counter in a let AROUND the p-for —
  # register the name BEFORE lowering cond/step/body so fallback expressions
  # see it as let-bound.  Unboxable (e.g. step `$i = $i + 1`) → raw slot;
  # else boxed (a `$i++` step keeps VarAnnotator conservative).
  # The counter is scoped to the loop (head + body), like the foreach branch
  # below — see the registry save above.
  my ($name, $init) = $init_s ? $self->_single_scalar_decl($init_s) : ();

  # #297: every OTHER `my` in the head — one in the CONDITION or the STEP, and
  # an init `_single_scalar_decl` declined (`my ($x) = …`, `my @a = …`) — gets
  # ONE fresh boxed/container let around the whole construct (_wrap_cond_mys),
  # exactly as a `while`/`if` condition-my does; the section itself lowers to
  # the per-iteration assignment into it.  Without the let the declaration was
  # a bare write into the package cell, so the name stayed defined (and shared
  # with the global) after the loop.  $name is excluded: its own let is below,
  # and it may take a raw/unboxed slot a `(make-p-box nil)` wrap would defeat.
  my @head_mys = grep { !defined $name || $_ ne $name }
                 $self->_cond_my_names($cond_s, $step_s, $init_s);
  $self->_reg_lex(@head_mys) if @head_mys;
  $self->_reg_lex($name) if $name;
  # #138: a SINGLE `my` with a comma tail (`for (my $i = 0, $j = 9; …)`) —
  # the tail is not part of $i's init (perl: `(my $i = 0), ($j = 9)`), and
  # folding it made $i start at 9, so the loop ran zero times.  The >= 2
  # branch above already documents the shape; this is its one-`my` sibling.
  # As in the `my` statement branch, hand the whole `$i = …` run to the
  # expression machinery instead of re-deciding the parenless list-operator
  # ambiguity here, and pin the counter BOXED (a comma write is not a
  # native-root arithmetic event, so no raw-slot verdict is applicable).
  my $lowprec_run;
  if ($name && defined $init && defined _lowprec_idx($init, 0)) {
    my @ik = _strip_semi($init_s->schildren);
    $lowprec_run = [@ik[1 .. $#ik]];
    $vi = { %$vi, $name => { unboxable => 0 } };
  }

  # (The s286b ++-step carve-out — re-analyze WITHOUT the step, emit
  # `(setf $i (p-± $i 1))` — is gone: the A-num root-incdec regime (task
  # #62) approves the same counters in the VarAnnotator pass itself, and
  # its numeric-write-family gate also fixes the carve-out's latent bug:
  # a string-seeded counter (`my $i = "aa"; …; $i++`) now stays boxed so
  # perl's MAGICAL string increment still runs — the carve-out numified
  # it, hanging `for (my $i = "aa"; $i ne "ad"; $i++)`.)
  #
  # RENAMED counters (an `$x__file__N` promotion, say) are
  # invisible to the block-level $vi (keyed by ORIGINAL names), so re-run
  # the annotator over just this loop's statements — init/cond/STEP/body,
  # step INCLUDED (A-num classifies it; the old carve-out had to exclude
  # it) — and adopt an approving verdict.  The loop var is loop-scoped
  # (let around p-for), so the loop region is the whole visibility span.
  if ($name && !$lowprec_run && !($vi->{$name} && $vi->{$name}{unboxable})) {
    my $vi2 = Pl::VarAnnotator->analyze(
      [(grep { defined } $init_s, $cond_s, $step_s), $block->schildren],
      undef, $self->_cur_sub_info, $self);
    if ($vi2->{$name} && $vi2->{$name}{unboxable}) {
      # adopt the WHOLE entry: a B-verdict (coerce => num/str) must keep
      # its strict-wrap marker or the writes would store unfrozen values
      $vi = { %$vi, $name => $vi2->{$name} };
    }
  }
  my $cond = $cond_s
    ? ['list', $self->_auto_defined_raw(
                 $self->_lower_expr([_strip_semi($cond_s->schildren)], $stmt, undef, 1))]
    : ['list', 't'];
  my $step = $step_s ? ['list', $self->_lower_stmt($step_s, $vi)] : ['list'];
  # the body is a match scope PER ITERATION (#684); the loop is one more
  my @body = $self->_match_scoped($self->_lower_scope([$block->schildren], $vi));

  my $form;
  if ($name) {
    my $initval = defined $init && !$lowprec_run
      ? $self->_lower_expr($init, $stmt) : '(p-undef)';
    if ($lowprec_run) {
      $form = _decl_let([_decl_entry($name, ':box', '(make-p-box nil)', $vi)],
               ['p-for', ['list', $self->_lower_expr($lowprec_run, $stmt, ':void')],
                $cond, $step, _label_keys($label), @dyn, @body]);
    } elsif ($vi->{$name} && $vi->{$name}{unboxable}) {
      # a B-verdict/str-buffer counter must freeze/bufferize its init too
      $form = _decl_let([_decl_entry($name, _slot_class($vi->{$name}),
                                     _wrap_freeze($vi->{$name}, $name, $initval), $vi)],
               ['p-for', ['list'], $cond, $step, _label_keys($label), @dyn, @body]);
    } else {
      $form = _decl_let([_decl_entry($name, ':box', '(make-p-box nil)', $vi)],
               ['p-for', ['list', ['p-my-=', cl_sym($name), $initval]], $cond, $step,
                _label_keys($label), @dyn, @body]);
    }
  } else {
    $form = ['p-for',
             ['list', ($init_s ? ($self->_lower_stmt($init_s, $vi)) : ())],
             $cond, $step, _label_keys($label), @dyn, @body];
  }
  $self->{_let_bound_vars} = \%saved_lb;
  $self->{_live_lex} = \%saved_lex;
  return $self->_wrap_cond_mys($form, @head_mys);
}

sub _lower_foreach_stmt {
  my ($self, $c, $stmt, $vi, $tail_ctx, $dyn) = @_;
  my ($label, @k, @dyn) = ($c->{label}, @{ $c->{k} });
  @dyn = @$dyn;
  # A DEREFERENCE as the loop variable (`for $$f (LIST)`, `for ${*$f}
  # (LIST)`, docs/ppi-upstream-bugs.md §6 §29) aliases whatever the
  # reference names; it has no lowering yet (task #1580).  PCL's PPI now
  # lexes it, so it reaches here.  Taking the first Block for the body
  # (it is the dereference's) or the Symbol for the variable would be a
  # silent wrong, and a transpile-time die would cost the whole file, so
  # the STATEMENT is dropped the s433 way: announced, and a perl-shaped
  # run-time die at the site (Pl::Parser::_dropped_statement_cl).
  if ($c->{cast}) {
    my $why = "foreach whose loop variable is a dereference (#1580)";
    my $fb  = $self->fallback_parser;
    # The compound can be lowered twice (a speculative lowering first);
    # the announcement names the statement once.
    $fb->_announce_dropped_statement([$stmt], $stmt, $why)
      if !$self->{_drop_announced}{ Scalar::Util::refaddr($stmt) }++;
    return Pl::CLForm::raw($fb->_dropped_statement_cl([$stmt], $stmt, $why));
  }
  my ($list, $block, $var) = @$c{qw(list block var)};
  die "Parser2 TODO: foreach without list" unless $list && $block;
  my $name = $c->{name};
  # `foreach MY $x` declares a fresh lexical, so the loop must bind one — no
  # matter what a package variable of the same name is doing.  The loop macro
  # cannot see the declaration (the name is not bound in its macroexpansion
  # environment yet), so say it: `:my t` overrides %p-cell-loop-var-p, which
  # would otherwise localize the global's cell and leak the loop value into
  # every sub the body calls (#294).  `foreach our $x` / `foreach $x` carry no
  # key — there the macro's environment reading IS the right answer.
  my $loop_my = $c->{loop_my};
  # `for $Pkg::x (...)`: the BINDING must be the CL-ordered global
  # (Pkg::$x) — the raw perl order is unreadable ($MAIN package error) —
  # while $name stays the perl name for $vi/_reg_lex bookkeeping.
  my $cl_name = Pl::ExprToCL::qualified_var_to_cl($name, $self->environment);
  # The LIST is evaluated in the OUTER scope (the loop var is not yet bound).
  my @list_parts = @{ $c->{list_parts} };
  # A single aliasable lvalue ELEMENT (`for ($a[i])`, `for ($h{k})`) must bind
  # the loop var to a box that WRITES THROUGH to the live container.
  # _foreach_alias_rewrite gives (FROM-HEAD, TO-HEAD), AST-guarded on the
  # sole-element shape; swap the lowered element's call head to its box-
  # returning form (v1's mechanism, docs/foreach-aliasing.md).  The container
  # (%h/@a) is already a box, so no extra VarAnnotator work is needed.
  #
  # The MAGIC-lvalue shape (`for (substr($s,..))` / pos / vec) additionally
  # needs the scalar arg force-boxed and is used only by substr.t — which also
  # over-taxes the compiler's default heap through the per-statement void-wrap
  # (a v2-wide issue, CLAUDE.md #8 / s285).  Keep it gated to v1 until both are
  # addressed (E2 void-wrap hoist).
  my @alias_hd = Pl::Parser::_foreach_alias_rewrite(\@list_parts);
  # A list that is EXACTLY one range (`for $v (A..B)`) lowers to the
  # counting-loop macro p-foreach-range: endpoints evaluated once, numeric
  # ranges never materialize the vector (perl's own foreach-range
  # optimization; docs/bench-exec-investigation.md).  Detection is AST-level
  # (_foreach_range_split over the top-level PPI tokens) and must run
  # BEFORE whole-list lowering — PExpr's cleanup mutates the shared tokens
  # destructively, so each token list is lowered exactly once.  The
  # numeric-vs-magical-string decision happens at RUNTIME inside the macro
  # (%p-range-classify), so 'a'..'e' takes the same route and falls back
  # internally.  Shapes the guard rejects (`reverse 1..9`, `1..3, 7`,
  # `1..$x ? 3 : 5`) and endpoints the native lowerer can't do (eval-guard)
  # keep the p-foreach path — a skip is a missed optimization, never a
  # miscompile.  (Postfix `EXPR for A..B` is a different lowering site,
  # not covered here.)
  my ($from_form, $to_form, $range_raw, $topic_fact);
  # Kind-A gate (Pl::Passes, PCL_OPT): off, the range materializes through
  # the general p-foreach path — a skip is a missed optimization, never a
  # miscompile (the same contract as the guard-rejected shapes above).
  # THE FACT (the list IS a bare range) is computed before the switch, so
  # `--facts` prints the licence on the general p-foreach form with the
  # emission off (task #1213).  The SPLIT is a pure shape test over the
  # untouched tokens; only the lowering below is destructive, and that stays
  # behind the gate.
  my @range = @alias_hd ? () : _foreach_range_split(\@list_parts);
  my $range_fact = @range ? 1 : 0;
  @range = () unless Pl::Passes::enabled('foreach-range');
  if (@range) {
    ($from_form, $to_form) = eval {
      ($self->_lower_expr($range[0], $stmt), $self->_lower_expr($range[1], $stmt));
    };
    # RAW loop var (no per-iteration box) when the segment VarAnnotator
    # proved the name unboxable — the same name-keyed verdict every other
    # raw-slot decision consults ($vi is conservative: a capture/\$i/local
    # of the name ANYWHERE in the segment vetoes it).  Never for $_: the
    # global must stay a box (s///, chomp write through it).
    $range_raw = 1
      if defined $to_form && $var && $vi->{$name} && $vi->{$name}{unboxable};
    # #761 (Kind-A `raw-topic`): the TOPIC loop `for (A..B) {…}` has no
    # declaration, so it never had a $vi verdict to consult and always took
    # the boxed arm — a fresh `make-p-box` per iteration.  MEASURED (the §9
    # variant recipe, 5M iterations against the runtime core): the box
    # ALLOCATION is essentially the whole tax — special-bind + fresh box
    # 0.168 s, special-bind + RAW value 0.016 s, plain lexical + raw
    # 0.015 s.  So `$_` keeps its NAME and its dynamic binding (a callee
    # that reaches the global still sees the current element) and only the
    # VALUE goes raw; no rename, no new macro — %expand-foreach-range's raw
    # arm already applies, because `%p-cell-loop-var-p` answers NIL for the
    # exception-set specials.  Reading a raw value is always safe (every
    # p-op coerces), so the gate only has to prove nothing WRITES THROUGH
    # the box, aliases it, or hands it to code this compiler cannot see.
    $topic_fact = (defined $to_form && !$var && _topic_raw_ok($block)) ? 1 : 0;
    $range_raw = 1 if $topic_fact && Pl::Passes::enabled('raw-topic');
  }
  my $list_form;
  unless (defined $to_form) {
    # A list whose every DEPTH-0 element is a single SCALAR operand has a
    # statically known length, so it must not go through the run-time
    # flattener: until s543e (#1955) %p-flatten-for-list took a box wrapping
    # a vector for an @array box and spread the referent (`for ($r)` ran
    # once per element of @$r; a box is now ONE element).  The sigil is compile-time
    # knowledge — emit the `(vector …)` shape instead, which keeps each
    # box as one element (so `for ($x) { $_ = 1 }` writes through).  Same
    # rule at k=1 and k>1; resolver + rationale:
    # Pl::Parser::_foreach_scalar_elements.
    my @el = Pl::Parser::_foreach_scalar_elements(\@list_parts);
    if (@el > 1) {
      # Each element's token run is lowered EXACTLY ONCE and the whole
      # list never is — PExpr's cleanup mutates the shared tokens
      # destructively (same discipline as the range split above).  The
      # alias VERDICTS are therefore taken over the untouched tokens,
      # BEFORE any lowering runs; the head swap then maps onto the lowered
      # elements BY POSITION.  This is the sole-element rewrite applied per
      # element — one verdict function, one head-swapper, k of them.
      my @hd = map { [ Pl::Parser::_foreach_alias_rewrite($_) ] } @el;
      my @forms;
      for my $i (0 .. $#el) {
        my $f = $self->_lower_expr($el[$i], $stmt, 1);
        $f = _alias_box_form($f, @{ $hd[$i] })
          // die "Parser2 TODO: foreach over an aliasable lvalue element\n"
          if @{ $hd[$i] };
        push @forms, $f;
      }
      $list_form = ['vector', @forms];
    }
    else {
      $list_form = $self->_lower_expr(\@list_parts, $stmt, 1);
      if (@alias_hd) {
        $list_form = _alias_box_form($list_form, @alias_hd)
          // die "Parser2 TODO: foreach over an aliasable lvalue element\n";
      }
      $list_form = ['vector', $list_form] if @el;
    }
  }
  # The loop variable is scoped to the BODY only: register it, lower the
  # body (and a continue block, which sees the loop var), then restore
  # _let_bound_vars/_live_lex so it does not leak into sibling statements.
  # Without this, a later sibling's string-eval capture alist would list the
  # (now-unbound) loop var → unbound-variable at load (W3 regression seen in
  # cmpchain.t).  _seg_lex keeps it (forward-decl).
  my %saved_lb  = %{ $self->{_let_bound_vars} // {} };
  my %saved_lex = %{ $self->{_live_lex} // {} };
  # The TOPIC loop binds the GLOBAL `$_` dynamically — it is not a lexical,
  # and registering it put `(cons "$_" $_)` into every string eval's capture
  # alist in the body, so the eval's OWN inner `for (7) { … $_ … }` read the
  # captured outer box instead of its loop value (`for (1,2) { eval 'for (7)
  # { print $_ }' }` printed 1 2, perl 7 7).  v1 always excluded it for the
  # same reason (Pl::Parser's foreach: `$cl_loop_var ne '$_'`); s494p found
  # the difference when the modifier spelling started taking this arm.
  $self->_reg_lex($name) if $name ne '$_';
  my @body = $self->_lower_scope([$block->schildren], $vi);
  my @cont = $self->_continue_keys(\@k, $vi);
  $self->{_let_bound_vars} = \%saved_lb;
  $self->{_live_lex} = \%saved_lex;
  my @my_keys = $loop_my ? (':my', 't') : ();
  # #862 ARM A (Kind-A `foreach-raw`, gated inside the verdict): a `my` loop
  # variable the annotator proved READ-ONLY needs no element identity, so
  # p-foreach-raw binds the slot as it stands instead of promoting every
  # element to a box (which, promotion being monotone, taxes every LATER
  # read of that array too).  The verdict is name-keyed like every other one
  # and already requires the my-spelling; `$loop_my` is re-asserted here
  # because it is what makes `:my t` present, and p-foreach-raw refuses the
  # package-cell arm.
  my $ro = $loop_my && $var && $vi->{$name} && $vi->{$name}{foreach_ro};
  # The same conjuncts over the UNGATED verdict, for `--facts` (task #1213):
  # `foreach_ro` is suppressed by PCL_OPT=-foreach-raw, `foreach_ro_fact` is
  # not, so the licence can still be printed on the general form.
  my $ro_fact = $loop_my && $var && $vi->{$name} && $vi->{$name}{foreach_ro_fact};
  # #1140: the read-only verdict is about the LOOP VARIABLE, and that is not
  # the whole question.  `for my $x (@fa) { $fa[0] = 99; print $x }` printed
  # 1 where perl prints 99 — the slot's VALUE was bound before another path
  # wrote the slot.  When the list is a bare `my @a` of THIS region, the
  # array facts answer it: `escapes` covers a write through a reference, a
  # callee or a closure, `written_in` a direct write in this loop's own
  # body.  The conjunct is applied HERE, not folded into `foreach_ro`,
  # because the verdict is name-keyed and two loops can share `$x` while
  # iterating different arrays.  An array with no entry — a package array,
  # `@_`, a lexical declared in an enclosing region — keeps the pre-#1140
  # verdict; that boundary is the family's, stated in VarAnnotator.
  #
  # THIS IS ALSO WHAT MAKES `classic-sort`'s FOREACH LICENCE EXACT.  That
  # pass counts a `p-foreach-raw` list as a copying consumer by consulting
  # this very verdict, so `for my $x (sort { $a <=> $b } @fs) { $fs[1] = 99 }`
  # stops taking the value-sorting fast path for the same reason the plain
  # loop stops taking the raw arm — hence "every array named in the list",
  # not just a bare `@a`.
  if ($ro || $ro_fact) {
    for my $la (_list_array_names(\@list_parts)) {
      my $af = $vi->{$la} or next;
      next unless $af->{escapes} || $af->{written_in}{ refaddr $block };
      $ro = 0;
      $ro_fact = 0;
      last;
    }
  }
  # #1184 (Kind-A `foreach-arrays`): when the list is nothing but BARE named
  # arrays and the loop already qualifies for the read-only arm, iterate them
  # IN TURN instead of flattening them into a temporary first — the
  # flattening is 88 % of the `feread2` bench row.  The licence needs no new
  # fact: `$ro` above is exactly the two conjuncts (the loop variable is
  # read-only, and every array named in the list neither escapes nor is
  # written in this body), and `_foreach_bare_arrays` adds only the SHAPE
  # test.  Emitted as `(vector @a @b)` plus `:arrays t`, so the run's sources
  # are evaluated once at loop entry.
  my (@arrays, $arrays_fact);
  if ($ro_fact && !defined $to_form) {
    my @bare = Pl::Parser::_foreach_bare_arrays(\@list_parts);
    # Only arrays this segment DECLARED have facts; the conjunct above
    # skipped any name with no entry, so re-assert it here rather than
    # licensing the run on an unmeasured array.
    @bare = () if grep { !$vi->{$_} } @bare;
    $arrays_fact = @bare ? 1 : 0;
    @arrays = @bare if $ro && Pl::Passes::enabled('foreach-arrays');
  }
  my @array_keys = @arrays ? (':arrays', 't') : ();
  $list_form = ['vector', map { cl_sym($_) } @arrays] if @arrays;
  # A foreach's `continue` block used to make the loop DECLINE the
  # dynamic-exit licence (it reads the loop variable, so it lives inside the
  # per-iteration binding, where a caught `next` cannot re-enter it) — and a
  # dynamic exit into such a loop then died.  It now travels with the frame:
  # the runtime moves it to a driver POST-FORM and carries the element in a
  # temporary, so it sees the same box the body saw (%p-foreach-continue-post,
  # task #1161).
  my $loop = defined $to_form
    ? [($range_raw ? 'p-foreach-range-raw' : 'p-foreach-range'),
       ['list', $cl_name, $from_form, $to_form],
       _label_keys($label), @dyn, @my_keys, @body, @cont]
    : [($ro ? 'p-foreach-raw' : 'p-foreach'), ['list', $cl_name, $list_form],
       _label_keys($label), @dyn, @array_keys, @my_keys, @body, @cont];
  # THE FOUR LOOP LICENCES, printed on whichever form was chosen (#1213).
  # One wrap point for all four: the facts were computed above, ungated, so
  # the same names appear under `PCL_OPT=none --facts`.
  $loop = Pl::Passes::fact('foreach-range',  $range_fact,  $loop);
  $loop = Pl::Passes::fact('raw-topic',      $topic_fact,  $loop);
  $loop = Pl::Passes::fact('foreach-arrays', $arrays_fact, $loop);
  $loop = Pl::Passes::fact('foreach-raw',    $ro_fact,     $loop);
  return $loop;
}

sub _lower_try_stmt {
  my ($self, $c, $stmt, $vi, $tail_ctx) = @_;
  my @blocks = @{ $c->{blocks} };
  my ($clist, $has_catch, $fin_block) = @$c{qw(clist has_catch fin_block)};
  # A missing/odd shape DIES naming itself rather than lowering half a
  # construct: perl requires the catch block, and a `try` whose catch we
  # cannot see would silently swallow every exception.
  die "Parser2 TODO: try without a catch (VAR) BLOCK\n"
    unless $has_catch && @blocks == 2 && $clist;
  die "Parser2 TODO: catch variable is not a single scalar\n"
    unless defined $c->{catch_var};
  my $name   = $c->{catch_var};
  my $cl_var = Pl::ExprToCL::qualified_var_to_cl($name, $self->environment);
  # Both blocks are VALUE positions (`do { try {…} catch ($e) {…} }` yields
  # the executed one's last value), so both inherit $tail_ctx.  The finally
  # block never yields a value — perl discards it.
  my @try = $self->_lower_scope([$blocks[0]->schildren], $vi, $tail_ctx);
  # The catch variable is scoped to the catch block only — register, lower,
  # restore, as the foreach loop variable does.
  my %saved_lb  = %{ $self->{_let_bound_vars} // {} };
  my %saved_lex = %{ $self->{_live_lex} // {} };
  $self->_reg_lex($name);
  my @catch = $self->_lower_scope([$blocks[1]->schildren], $vi, $tail_ctx);
  $self->{_let_bound_vars} = \%saved_lb;
  $self->{_live_lex} = \%saved_lex;
  my @fin = defined $fin_block
    ? $self->_lower_scope([$fin_block->schildren], $vi) : ();
  return ['p-try', ['progn', @try], ['list', $cl_var, ['progn', @catch]],
          (@fin ? (['progn', @fin]) : ())];
}

# Sole-range foreach-list detection lives in Pl::VarAnnotator
# (foreach_range_split) — the annotator uses the SAME test to decide that the
# loop var aliases nothing (→ raw-slot candidate), so there is exactly one
# definition of "the list is one range".
sub _foreach_range_split { Pl::VarAnnotator::foreach_range_split(@_) }

# #1140: every unqualified array NAMED anywhere in a foreach LIST.  Not just
# a bare `@a`: perl's foreach aliases whatever the list produces, and `sort`,
# `reverse`, `values` and a plain comma list all hand the SOURCE array's
# elements through (probed — `$_++ for reverse @a` increments @a), so
# `for my $x (sort { $a <=> $b } @fs) { $fs[1] = 99; print $x }` is perl 99
# too.  Over-collecting is the safe direction: an array named in the list but
# not actually aliased only costs the loop its raw arm.
sub _list_array_names {
  my ($parts) = @_;
  my %seen;
  for my $p (grep { ref $_ } @$parts) {
    my @toks = $p->isa('PPI::Node') ? $p->tokens : ($p);
    for my $t (@toks) {
      next unless $t->isa('PPI::Token::Symbol');
      my $c = $t->content // '';
      $seen{$c} = 1                if $c =~ /^\@\w+$/;   # @a, @a[…]
      $seen{'@' . $1} = 1          if $c =~ /^\$(\w+)$/  # $a[i] — element
                                   && do { my $nx = $t->snext_sibling;
                                           $nx && $nx->isa('PPI::Structure::Subscript')
                                              && $nx->start && $nx->start->content eq '[' };
    }
  }
  return keys %seen;
}

# #761: the constructs a raw-topic loop body may contain.  Deliberately a
# SHORT ALLOWLIST rather than a denylist — the question "can this reach code
# that writes through $_'s box" has no safe negative answer over an open set,
# and a rejected body only loses an optimization.  Everything here is either a
# keyword that calls nothing, or a builtin that reads its operand and returns
# a value.  `sort`/`map`/`grep`/`sub` are absent on purpose (they run a block,
# and sort rebinds $a/$b); so is every I/O word (a `""` overload handler is
# user code); so is `shift` (it reads @_, and in a sub body that is caller
# state).  A Word that is a hash KEY or a fat-comma LHS is not a call and is
# allowed by position, not by name.
my %TOPIC_RAW_WORD = map { $_ => 1 } qw(
  my our if elsif else unless while until for foreach last next redo return
  and or not xor eq ne lt gt le ge cmp x
  abs int sqrt hex oct ord chr length uc lc ucfirst lcfirst
  scalar defined exists delete keys values ref reverse push unshift
  sprintf join index rindex sin cos atan2 exp log
  print say printf
);
# `unshift` joined `push` in s510p (task #2773): it COPIES each operand into a
# new slot exactly as push does (the one %p-array-store-scalar rule), so a raw
# $_ is invisible to it -- and without it `unshift @a, $_ for 1..$n` boxed $_
# on every iteration (14 % of the unshiftq row).
# `print`/`say`/`printf` joined in s517c (task #3221, RULED s516): they
# stringify their operands exactly as `join`/`sprintf` do (a `""` overload
# handler runs either way, and sees its operand, not the global $_), and
# without them `print {$fh} $_ for 1..$n` boxed $_ per iteration (fhprint
# -27 %).  The one route they add is a TIED handle's PRINT/PRINTF method --
# see the RESIDUE note below.
# NOT on the list, and each for a reason worth keeping written down:
#   substr  — 4-arg substr($_,0,1,"x") writes THROUGH its first argument, and
#             the lvalue spelling only sometimes trips the write-list gate
#   shift/pop — harmless to $_, but they read @_ / an array the body may also
#             be iterating; left out until something measures a need
#   warn    — it can enter $SIG{__WARN__}, a handler that is user code
#   sort/map/grep/sub — they run a BLOCK (and sort rebinds $a/$b)
#   do — `do BLOCK` would be fine, `do FILE` runs a file

# True when `for (A..B) BLOCK` may bind $_ to the RAW counter (task #761).
#
# RESIDUE, written down rather than guessed at: user code can still be reached
# from a body this returns 1 for, by a route with no token to see — an
# operator that finds an `overload` handler on a blessed operand, a tied
# variable's FETCH, a TIED handle's PRINT/PRINTF method (reached by
# print/say/printf, #3221), a DESTROY at collection.  Such a handler that
# READS the global $_ still sees the current element ($_ keeps its dynamic
# binding); one that WRITES it (`$_ = 9` in a tied PRINT, probed s517c: perl
# <9><9><9>, raw <1><2><3>) is not seen by the rest of the loop body, since
# there is no box to write through.  Nothing in the four corpora does; if something
# ever does, `PCL_OPT=-raw-topic` is the switch and the fix is to demand a
# `use overload`-free file the way the B-regime freeze already does.
sub _topic_raw_ok {
  my ($block) = @_;
  # The shared per-name gate list is the write/alias half: `$_ = …`, `\$_`,
  # `$_++`, `$_ .= …`, `$_ =~ …`, `local $_`, `chomp $_`, `tie $_`, a nested
  # `for $_ (…)`.  Text-shaped, so it over-fires — the safe direction.
  return 0 if Pl::VarAnnotator::text_gate_tags('$_', $block->content, 1);
  return _topic_raw_tokens_ok([$block->tokens]);
}

# A `->` that CALLS code (#6641): whatever follows it but a subscript
# (`->[0]`, `->{k}`: a deref) or a postfix deref of DATA (`->@*`, `->%*`,
# `->$*`, `->$#*`, a slice `->@[…]` / `->@{…}` / `->%[…]` / `->%{…}`).  A
# List is a code-ref call (`$c->(…)`); a Word is a METHOD name -- also one
# spelled like a keyword or an allowlisted builtin (`$o->next`, `->print`,
# `->values`), a `SUPER::` or qualified one --; a Symbol is a computed
# method (`->$m`, `->$m(…)`); any other Cast (`->${\ …}`, `->&*`) calls too.
sub _topic_arrow_calls {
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

# The token walk of _topic_raw_ok, also over the CODE of an interpolation
# (`"@{[ $o->next ]}"`, `"${\ f() }"`, `"$h{ f() }"`: perl compiles it as an
# expression of the body -- Pl::InterpScan::code_spans, read as a fragment
# the way the binder reads it).
sub _topic_raw_tokens_ok {
  my ($tokens) = @_;
  for my $t (@$tokens) {
    # ANY regex construct: a bare `//`, `s///` or `tr///` acts on $_ with no
    # `=~` for the gate above to see, and two of those three WRITE it.
    return 0 if $t->isa('PPI::Token::Regexp')
             || $t->isa('PPI::Token::QuoteLike::Regexp');
    # A readline `<$fh>` is I/O, and as a `while` condition it ASSIGNS $_
    # with no `$_` in the text (#6660: `for (1..N) { while (<$fh>) {} }`
    # re-read its raw counter forever).
    return 0 if $t->isa('PPI::Token::QuoteLike::Readline');
    if ($t->isa('PPI::Token::Quote') || $t->isa('PPI::Token::HereDoc')
        || $t->isa('PPI::Token::QuoteLike')) {
      require Pl::Binder;
      for my $it (Pl::Binder::_interp_texts($t)) {
        return 0 if !_topic_raw_interp_ok($it->[0]);
      }
      next;
    }
    # A CODE-REF call carries no Word for the name check below to catch:
    # `$c->(…)` is an Operator `->` whose next sibling is a List, and
    # `&$c(…)` / `&{$c}(…)` are an `&` Cast.  Found by corpus-diff, not by
    # reasoning: perl-tests/closure.t calls `$foo[$_]->(4 - $_)` inside a
    # topic loop, and the callee may read the global $_.  A METHOD call is a
    # call too, whatever its name (#6641): _topic_arrow_calls.
    if ($t->isa('PPI::Token::Operator') && $t->content eq '->') {
      return 0 if _topic_arrow_calls($t);
      next;
    }
    return 0 if $t->isa('PPI::Token::Cast') && $t->content eq '&';
    # `&f` / `&f(...)` / `&$c` is ONE Symbol token, a call too (#7856)
    return 0 if $t->isa('PPI::Token::Symbol') && $t->content =~ /^&/;
    next unless $t->isa('PPI::Token::Word');
    next if $TOPIC_RAW_WORD{ $t->content };
    my $par = $t->parent;
    next if $par && $par->isa('PPI::Structure::Subscript');   # $h{key}
    my $nx = $t->snext_sibling;
    next if $nx && $nx->isa('PPI::Token::Operator')
         && $nx->content eq '=>';                             # key => …
    return 0;             # may be a call into code this compiler cannot see
  }
  return 1;
}

# One interpolating TEXT of the body: its code spans pass the same walk.  A text
# the scanner refuses, or code PPI cannot read, refuses (the safe direction:
# the loop only loses its licence).
sub _topic_raw_interp_ok {
  my ($text) = @_;
  return 1 if $text !~ /[\$\@]/;
  my $evs = eval { Pl::InterpScan::scan($text, postderef_qq => 1) };
  return 0 if ref($evs) ne 'ARRAY';   # a text the scanner refuses: refuse too
  for my $ev (@$evs) {
    # a bareword hash key (`"$h{name}"`) is a string, not a call
    my %key = map { ($_->{guts_span}[0] => 1) }
              grep { $_->{open} eq '{' && $_->{guts_span} } @{ $ev->{chain} || [] };
    for my $sp (Pl::InterpScan::code_spans($ev)) {
      my $code = substr($text, $sp->[0], $sp->[1] - $sp->[0]);
      next if $key{ $sp->[0] } && $code =~ /^\s*-?[^\W\d]\w*\s*\z/;
      my $frag = eval { Pl::Parser::fragment_doc($code) } or return 0;
      return 0 if !_topic_raw_tokens_ok([$frag->tokens]);
    }
  }
  return 1;
}

# Rewrite a lowered foreach-list element's call head FROM → TO (its box-
# returning form) so the loop var aliases the live container slot.  The two
# representations `_lower_expr` produces for these shapes:
#   - native list form `['p-gethash', @args]` / `['p-aref', @args]` — pure
#     AST head-swap (the box head takes the identical args);
#   - a Raw seam chunk for substr/pos/vec (wrapped in a `(let ((*wantarray* t))
#     …)`) — swap the FIRST `(FROM ` head token, exactly as v1 does (the outer
#     call precedes its args in prefix notation, so the first is the right one).
# Returns undef if the lowering was neither shape (the AST check disagreed with
# the emission) so the caller can gate cleanly rather than miscompile.
sub _alias_box_form {
  my ($form, $from, $to) = @_;
  # #5642: inside `use bytes` the lowered head is the call's byte twin
  # (`p-substr-bytes`); its cell is the twin's, by the same rewriter.
  my $twin = $Pl::ExprToCL::BYTES_TWIN{$from};
  if (ref($form) eq 'ARRAY' && @$form && !ref $form->[0] && $twin
      && $form->[0] eq $twin && $to eq "$from-lvalue-cell") {
    my $cell = Pl::ExprToCL::_write_through_form($form);
    return $cell if defined $cell;
  }
  if (ref($form) eq 'ARRAY' && @$form && !ref $form->[0] && $form->[0] eq $from) {
    # A magic-lvalue builtin (substr / pos / vec) becomes its write-through
    # CELL with its TARGET argument a place -- `(p-gethash %h "k")` is the
    # element's VALUE, and the cell's setter had nowhere to write (#4309:
    # `for (substr($h{k}, 0, 1)) { $_ = "h" }` died read-only).  The one
    # rewriter `\substr(...)` and a sub argument already use (ExprToCL's
    # _write_through_form, rule 11), never a second.
    if ($to eq "$from-lvalue-cell") {
      my $cell = Pl::ExprToCL::_write_through_form($form);
      return $cell if defined $cell;
    }
    return [$to, @{$form}[1 .. $#$form]];
  }
  if (Pl::CLForm::is_raw($form)) {
    my $text = $$form;
    return undef unless $text =~ s/\(\Q$from\E /($to /;
    return Pl::CLForm::raw($text);
  }
  # Since the E2.final root flip the seam returns TREES, so the call head for
  # substr/pos/vec sits NESTED under the (let ((*wantarray* t)) …) context
  # wrap.  Preorder, leftmost-first descent = v1's first-text-occurrence swap
  # in prefix notation.  Rebuilds only the spine above the swapped call.
  if (ref($form) eq 'ARRAY') {
    for my $i (1 .. $#$form) {
      next unless ref $form->[$i];
      my $sub = _alias_box_form($form->[$i], $from, $to);
      next unless defined $sub;
      my @copy = @$form;
      $copy[$i] = $sub;
      return \@copy;
    }
  }
  return undef;
}

# `:label NAME` pair for the loop macros' parse-loop-keys (must come first in
# the body-and-keys tail), or nothing.
sub _label_keys {
  my ($label) = @_;
  return () unless defined $label;
  return (':label', cl_sym($label));
}

# `:dyn t` — THE DYNAMIC-LOOP-EXIT LICENCE for one loop (task #1022 half (b),
# narrowed by the #1162 ruling; ir-spec §6.2; Kind-A gate `dyn-loop-exit`).
# @$ELEMS is the whole loop STATEMENT's significant children: a loop is framed
# only when it can REACH a marked exit site (Pl::PExpr::TokenUtils::may_dyn_exit
# over this unit's MAY-DYN-EXIT set), and a loop that cannot is emitted exactly
# as before and pays nothing — which matters because the frame's `catch` costs
# ~4.8 MB of SBCL compile IR (#1162).
#
# Scanning the WHOLE statement rather than only the body is deliberate: the
# condition and a `continue` block DO run inside the frame, and the sections
# that do not (a C-for INIT, a foreach LIST) sit outside the `catch` in the
# expansion, so counting them can only cost a frame — never mis-catch a throw.
sub _dyn_keys {
  my ($self, $elems) = @_;
  return () unless Pl::Passes::enabled('dyn-loop-exit');
  return () unless Pl::PExpr::TokenUtils::may_dyn_exit(
                     $elems, $self->environment->dyn_exit_subs);
  return (':dyn', 't');
}

# `:continue (progn …)` pair for a while/foreach `continue { … }` block, placed
# AFTER the loop body (parse-loop-keys finds :continue by position; v1 emits it
# last), or nothing.  The continue block is its own lexical scope.
sub _continue_keys {
  my ($self, $k, $vi) = @_;
  my ($ci) = grep { $k->[$_]->isa('PPI::Token::Word')
                    && $k->[$_]->content eq 'continue' } 0 .. $#$k;
  return () unless defined $ci;
  my ($cont_block) = grep { $_->isa('PPI::Structure::Block') } @{$k}[$ci + 1 .. $#$k];
  die "Parser2 TODO: continue without a block\n" unless $cont_block;
  return (':continue', ['progn', $self->_lower_scope([$cont_block->schildren], $vi)]);
}

# A bare block is a single-iteration loop: last/next/redo work inside it.
# The shapes replicate v1's _process_bare_block exactly — unlabeled uses the
# plain (block nil (tagbody :redo … :next)) that unlabeled p-last/p-next/
# p-redo target; labeled adds the LAST/NEXT/REDO catch tags that the
# *-dynamic throws (e.g. Test::More's skip() doing `last SKIP` from inside a
# called sub) unwind to.  The (let ((*package* *package*))) wrapper stops an
# (in-package …) reached inside the block (module loads via the statement
# fallback) from leaking to subsequent top-level forms.  `my` scoping needs
# no bookkeeping: _lower_block's nested lets sit inside the tagbody, and a
# (go …) legally jumps out of them.
sub _lower_bare_block {
  my ($self, $block, $label, $vi, $cont, $tail_ctx, $dyn) = @_;
  # `{ … } continue { … }` — the continue block (its own lexical scope) runs
  # after normal completion or `next`, is skipped by `last` (which exits the
  # enclosing block/LAST catch), and is not re-run by `redo` (which re-enters
  # the tagbody).  v1's placement: after the tagbody, inside the block (or
  # inside the LAST catch, after the NEXT catch, for the labeled shape).
  my @cont = defined $cont
    ? (['progn', $self->_lower_scope([$cont->schildren], $vi)])
    : ();
  # On a FRAMED block the continue form moves OUT of $inner and becomes
  # p-dyn-once's second argument, because a caught dynamic `next` must still
  # run it (perl ends a loop-once on `next`, but only after the continue
  # block).  It is lowered ONCE and emitted in exactly one of the two places.
  my $dyn_cont = ($dyn && @cont) ? 1 : 0;
  my @in_cont  = $dyn_cont ? () : @cont;
  # Tail position (task #64): tagbody always yields NIL, which dropped the
  # block's value — Perl returns the last statement's value from a loop-once
  # bare block in sub-tail position.  Same regime as v1's text emitter:
  # unlabeled, no continue → bracket the body in (setf RET (progn …)) inside
  # the tagbody and read RET after the block.  `last` return-from's past the
  # setf (RET stays nil), `redo` re-runs and re-assigns, `next` skips to
  # :next — loop-once semantics unchanged.
  my $value_tail = !defined $label && !@cont && defined $tail_ctx;
  my @body = $self->_lower_scope([$block->schildren], $vi,
                                 $value_tail ? $tail_ctx : undef);
  my $inner;
  if (defined $label) {
    # The `(block nil …)` is what an UNLABELLED `last` inside a LABELLED bare
    # block targets, and it was missing: `L: { $x=1; last; $x=2 }` emitted a
    # `(return-from nil nil)` with no such block in scope and the whole form
    # died at load ("return for unknown block: nil"), where perl leaves the
    # block with $x = 1 (task #1160).  Worse in the nested spelling — an
    # enclosing loop's `(block nil …)` caught it, so `for (…) { L: { last } }`
    # exited the FOR loop instead of the bare block, silently.  It wraps the
    # NEXT catch AND the continue forms, so a bare `last` skips the continue
    # block exactly as `last L` does.
    $inner =
      ['block', cl_sym($label),
        ['catch', "(pcl::%pcl-loop-tag \"LAST\" '" . cl_sym($label) . ")",
          ['block', 'nil',
            ['catch', "(pcl::%pcl-loop-tag \"NEXT\" '" . cl_sym($label) . ")",
              ['tagbody', ':redo',
                ['catch', "(pcl::%pcl-loop-tag \"REDO\" '" . cl_sym($label) . ")",
                  ['progn', @body, '(go :next)']],
                '(go :redo)',
                ':next']],
            @in_cont]]];
  } elsif ($value_tail) {
    $self->{_blk_ret_counter} //= 0;
    my $ret = '--pcl-blk-ret--' . $self->{_blk_ret_counter}++;
    $inner = ['let', ['list', ['list', $ret, 'nil']],
               ['block', 'nil',
                 ['tagbody', ':redo',
                   ['setf', $ret, ['progn', @body]],
                   ':next']],
               $ret];
  } else {
    $inner = ['block', 'nil', ['tagbody', ':redo', @body, ':next'], @in_cont];
  }
  # The dynamic-loop-exit frame (task #1022 half (b)): a WRAPPER suffices for a
  # loop-once — it carries no state across iterations, so a caught `redo` is a
  # restart, a `last` ends the block and a `next` ends it after the continue
  # block.  $inner keeps its own `(block nil …)`, so every LEXICAL exit inside
  # it is untouched.
  $inner = ['p-dyn-once', $inner, ($dyn_cont ? @cont : ())] if $dyn;
  return ['let', ['list', ['list', '*package*', '*package*']], $inner];
}

# ---------------------------------------- embedded blocks (task #78, E2)

# lower_embedded_block — THE answer to "how is this expression-embedded block
# compiled" while Parser2 is lowering (Phase B3 of
# docs/plan-one-compiler-s411.md).  PExpr's block sites ask their parser
# (Pl::Parser::embed_block), which forwards to this through the `_v2_embed`
# hook that capture_v1 / _lower_expr install around every lowering parse.
# The hook ALWAYS answers: the structural route when it can — the
# inline_lambda node then carries `body_form` (an arrayref of CLForms for the
# lambda body) and ExprToCL's gen_inline_lambda_form emits the whole lambda
# structurally — and otherwise v1's text compile of the block, run HERE inside
# capture_v1 (its hoists drained to _captured_decls at this one place) and
# returned as ONE raw form.  Nothing declines to PExpr any more; a hook-less
# parser (no Parser2 above it) answers with v1's text itself.
# Kinds: 'map' | 'grep' | 'sort' | 'eval' answer BODY forms; 'do' | 'sub'
# answer the whole LAMBDA form.
# A tail Statement::Variable whose _lower_block value semantics are known
# correct (the $decl_tail machinery): `state` (appends its cell, or dies →
# clean decline via the eval), single-scalar `my` (any init shape), and
# container/list `my` with an init (the assignment form returns the place)
# or a bare SINGLE container (appended).  NOT convertible: `our` (no-init
# returns nil, should be the var) and bare multi decls (`my ($a,@b);` —
# value would need list construction).  Pure token read, no side effects.
# (Pl::Stmt::is_empty_my_decl -- moved there with its notes, s533a)

# (Pl::Stmt::is_no_name_my_decl -- moved there with its notes, s533a)

# An embedded block's (map / grep / sort / eval / do / anon sub) TAIL declaration
# the structural lowering takes: a convertible one, or a `local` statement --
# lowered as trees since s533c, its value the localized target's (v1's text
# machinery that the decline used to reach is deleted).  A string eval ending
# in a `local` keeps its own refusal (_tail_decl_convertible alone).
sub _tail_block_stmt_ok {
  my ($self, $stmt) = @_;
  return Pl::Stmt::is_local_stmt($stmt) || $self->_tail_decl_convertible($stmt);
}

sub _tail_decl_convertible {
  my ($self, $stmt) = @_;
  return 1 if _is_empty_my_decl($stmt);
  my @sk = _strip_semi($stmt->schildren);
  return 0 unless @sk && $sk[0]->isa('PPI::Token::Word');
  my $kw = $sk[0]->content;
  return 1 if $kw eq 'state';
  # `our NAMES OP= RHS` as the eval's last statement: _lower_our_decl returns
  # the assignment EXPRESSION as its only form, and _lower_block returns ()
  # for the empty remainder, so the assignment is already the tail value —
  # nothing to convert.  `eval "our \$VERSION = '1.01'"` is a routine module
  # idiom and was the whole CPAN-board half of audit family F2 (task #227).
  # A no-init `our` converts too — _lower_block appends the declared
  # variable's read in tail position, which is the value perl gives.
  if ($kw eq 'our') {
    return 1 if @sk == 2;
    # Any operator tail, not only an assignment: `our $x++` lowers to the
    # post-increment expression exactly as `our $x = 1` lowers to the
    # assignment, and in both cases that expression IS _lower_our_decl's only
    # form, hence already the tail value.  (Same widening as there.)
    return $sk[2]->isa('PPI::Token::Operator') ? 1 : 0;
  }
  return 0 unless $kw eq 'my';
  my ($name) = $self->_single_scalar_decl($stmt);
  return 1 if $name;
  my ($vars, $has_init) = $self->_multi_decl($stmt);
  return 0 unless $vars;
  return 1 if $has_init || @$vars == 1;
  # A bare MULTI decl's tail value is the LIST of its names, which the
  # lowering now emits by running the name list through the expression
  # machinery — but only when the names are parenthesised (`my ($c,$d)`).
  my @k = _strip_semi($stmt->schildren);
  return @k >= 2 && $k[1]->isa('PPI::Structure::List') ? 1 : 0;
}

# The `package` statements under NODE that switch the package -- a `class`
# statement (PPI §53) is a Package statement PCL refuses whole
# (Pl::Parser::feature_statement_refusal), never a switch, so it does not
# send an embedded block down v1's package route (where it would be lowered
# as a package block and refused piecemeal, at its `field`).
sub _package_switches {
  my ($self, $node) = @_;
  my $fp = $self->fallback_parser;
  return grep { !$fp->feature_statement_refusal($_) }
         @{ $node->find('PPI::Statement::Package') || [] };
}

# THE RAW-SLOT FACT (#7420): VarAnnotator's verdict entry of the live scalar
# NAME when its slot is RAW, else undef.  Every embedded block (eval / do / map /
# grep / sort, an anonymous sub) is annotated as a region of its OWN, whose
# verdicts name only what IT declares; the enclosing regions' verdicts are kept
# in `_outer_vi' (lower_embedded_block), so an outer raw slot is still known to
# be one inside the block.  The innermost region that has the name answers.
sub raw_slot_fact {
  my ($self, $name) = @_;
  return undef if !($self->{_let_bound_vars} && $self->{_let_bound_vars}{$name});
  my $vf = ($self->{_cur_vi} // {})->{$name} // ($self->{_outer_vi} // {})->{$name};
  return $vf && $vf->{unboxable} ? $vf : undef;
}

sub lower_embedded_block {
  my ($self, $block, $kind) = @_;
  local $self->{_outer_vi} = { %{ $self->{_outer_vi} // {} }, %{ $self->{_cur_vi} // {} } };
  local $self->{_cur_vi}   = {};
  my $forms = $kind eq 'sub' ? $self->_lower_embedded_anon($block)
                             : $self->_lower_embedded_body($block, $kind);
  if ($forms) {
    # do{} is a plain 0-arg lambda; progn — not (block nil) — keeps it
    # loop-transparent (an unlabeled last/next inside reaches the enclosing
    # loop, as in perl).
    return ['lambda', ['list'], ['progn', @$forms]] if $kind eq 'do';
    return $forms;
  }
  return $self->_embed_via_v1($block, $kind);
}

# The v1 route for a block the structural lowering declined: v1's block
# compiler runs on the seam parser inside capture_v1 — parse_block_as_function
# pushes the hoists it finds inside the block (a `use`, a BEGIN, an `our`
# defvar) into the current section, and the capture's drain hoists them to
# _captured_decls = the section TOP, outside every lexical `let`.  A hoisted
# body that references a lexical LIVE here would read an unbound global from
# up there — the same conservative text scan _hoist_nested_sub uses; over-
# firing only costs a die, never correctness.
sub _embed_via_v1 {
  my ($self, $block, $kind) = @_;
  warn "pcl-raw\tdecl:hook-declined\t$kind\n" if $ENV{PCL_E2_RAW_CENSUS};
  my $p = $self->fallback_parser;
  my $cap = $p->capture_v1(sub { $p->embed_block_v1($block, $kind) },
                           bucket => 'definitions', hook => $self->_embed_hook);
  my @drained = (@{ $cap->{decls} }, @{ $cap->{defs} }, @{ $cap->{runtime} });
  if (@drained && %{ $self->{_live_lex} // {} }) {
    my $txt = join "\n", @drained;
    for my $var (sort keys %{ $self->{_live_lex} }) {
      (my $bare = $var) =~ s/^[\$\@\%]//;
      die "Parser2 TODO: embedded block's hoisted text captures live lexical '$bare'\n"
        if $txt =~ /(?:[\$\@\%]|\$\#)\Q$bare\E\b/;
    }
  }
  push @{ $self->{_captured_decls} }, @drained;
  return $cap->{result};
}

# The structural lowering of a map/grep/sort/eval/do block BODY: an arrayref
# of CLForms, or undef to decline (the caller takes the v1 route).
sub _lower_embedded_body {
  my ($self, $block, $for_func) = @_;
  # `map { {k => $_} } …` / `map({k => $_}, LIST)`: the braces are one
  # hash-constructor EXPRESSION, not a statement list — the form twin of the
  # v1 helper suffices.  Only map/grep: perl reads `{ WORD => …` after them
  # as an anon hash (the paren form); after eval/do/sub the braces are
  # always a BLOCK whose statement is a LIST (`eval { k => 1 }` is (k, 1)),
  # so the hash route is wrong there — it was applied to every kind until
  # s412 (`sub { a => 1 }` printed a garbage lambda and crashed; `do { b => 2 }`
  # gave a hashref).  A grep/map hash block that fails the form route falls
  # to v1's text route below.
  if (($for_func eq 'map' || $for_func eq 'grep')
      && Pl::PExpr::_block_is_hash_constructor($block)) {
    my $f = $self->fallback_parser->parse_hash_block_to_cl_form($block);
    if (!$f || _embed_form_unsafe($f)) {
      warn "pcl-raw\tdecl:hash-ctor\n" if $ENV{PCL_E2_RAW_CENSUS};
      return undef;
    }
    return [$f];
  }
  my @stmts = grep { ref $_ && $_->significant && !$_->isa('PPI::Statement::Null') }
              $block->schildren;
  # An empty `do { }` / `eval { }` is the empty list in list context (#2680,
  # _empty_value_form's value, read in the block's OWN context — the enclosing
  # sub's :void regime does not reach in here, see wa_void_active below); map's
  # LIST tail and a grep/sort test read NIL correctly as it is.
  if (!@stmts) {
    return [ ($for_func eq 'do' || $for_func eq 'eval')
             ? ['p-return-empty'] : 'nil' ];
  }

  # A `package` statement ANYWHERE in the block: the native nested-package
  # branch relies on a dynamic *pcl-current-package* binding for the runtime
  # restore, which a bare map / grep / sort / eval / do lambda does not have
  # (the switch leaked out of `map { package XM; … }`), so the body is wrapped
  # in that binding below -- v1's revert let, the one an anon sub's lambda
  # carries (_anon_home_pkg_binding).  Lowered here and not on v1's route, a
  # `use` in the block runs at its own position in the #55 interleave and a
  # named sub nested in it is defined at its closing brace (#6301); v1 put
  # the `use` inside the lambda (an import per map element) or at the
  # section head.
  my $pkg_switch = $self->_package_switches($block) ? 1 : 0;

  # Tail shapes v1 lowers differently: scheduled/sub tails still decline.
  # A tail DECLARATION converts when its value semantics are covered by the
  # $decl_tail machinery in _lower_block (s307).  A tail COMPOUND converts
  # (s308): _lower_compound threads $tail_ctx to its branch leaves.  A tail
  # if/unless statement MODIFIER converts (s308b): _lower_stmt's
  # defined-tail_ctx ret-var transform yields the cond value when the body
  # is skipped — v1's plain (p-if COND EXPR) wrongly dropped it (`map
  # { X if C }` lost the "" element perl produces); loop modifiers take the
  # statement-level _fallback_stmt inside the converted block.  A tail
  # INCLUDE converts (Phase C, s412): _lower_block routes it through
  # _fallback_stmt, whose runtime raw IS the tail value — `(p-require "X")`
  # for `eval { require X }` (require's value, as perl), and a `use`/`no`
  # emits no runtime form at all, so the block's value is the previous
  # statement's — which is perl's too (a `use` runs nothing at run time).
  my $tail = $stmts[-1];
  if (!$tail->isa('PPI::Statement')
      || ($tail->isa('PPI::Statement::Variable')
          && !$self->_tail_block_stmt_ok($tail))
      || $tail->isa('PPI::Statement::Scheduled')
      || $tail->isa('PPI::Statement::Sub')
      || $tail->isa('PPI::Statement::Package')) {
    warn "pcl-raw\tbody-decl:tail-" . (ref($tail) =~ s/^PPI::Statement:*//r || 'stmt') . "\n"
      if $ENV{PCL_E2_RAW_CENSUS};
    return undef;
  }

  my $env = $self->environment;
  # Decline must be side-effect-free: snapshot everything a partial lowering
  # can touch, restore on failure so v1's re-lowering of the same block does
  # not duplicate hoists or see fat-comma-rewritten tokens.
  my $ppi_snap    = _ppi_state_snapshot(@stmts);
  my %saved_lex   = %{ $self->{_live_lex} // {} };
  my %saved_lb    = %{ $self->{_let_bound_vars} // {} };
  my $scope_depth = scalar @{ $env->scope_stack };
  my @side_snaps  = map { [$_, scalar @{ $self->{$_} // [] }] }
                    qw(_captured_decls _hoisted_decls _hoisted_defs
                       _hoisted_def_lines _sched_defs _sched_lines);

  # Tail context.  v1 suppresses EVERY dynamic *wantarray* wrap on the tail
  # statement's spine call (the env tail_position flag) so the ENCLOSING
  # binding flows: p-map binds t, p-grep nil, the sort lambda's own
  # (*wantarray* nil) wrapper nil, and an eval{} inherits its call site's
  # context (perl: eval BLOCK propagates context — a ':void' tail bind here
  # broke `my @x = eval { f() }`).  'inherit' reproduces that: no bind
  # native or seam.  map instead passes LIST (v1 parses map tails LIST_CTX
  # for the range/flatten structure); its explicit t bind is dynamically
  # identical to p-map's own.  The enclosing macro rebinds *wantarray*, so
  # the sub-body :void regime does not reach in here (v1 clears
  # wa_void_active the same way).
  my $tail_ctx = $for_func eq 'map' ? 1 : 'inherit';
  my $forms = eval {
    local $env->{wa_void_active} = 0;
    my $vi = Pl::VarAnnotator->analyze(\@stmts, undef, $self->_cur_sub_info, $self);
    $env->push_scope;
    [ $self->_lower_block(\@stmts, $vi, $tail_ctx) ];
  };
  pop @{ $env->scope_stack } while @{ $env->scope_stack } > $scope_depth;
  $self->{_live_lex} = \%saved_lex;
  $self->{_let_bound_vars} = \%saved_lb;

  if (!$forms || !@$forms || grep { _embed_form_unsafe($_) } @$forms) {
    if ($ENV{PCL_E2_RAW_CENSUS}) {
      my $why = !$forms ? 'lower-died: ' . substr(($@ // '') =~ s/\s+/ /gr, 0, 60)
              : !@$forms ? 'empty-forms'
              : 'embed-unsafe';
      warn "pcl-raw\tbody-decl:$why\n";
    }
    for my $s (@side_snaps) {
      splice @{ $self->{$s->[0]} }, $s->[1] if $self->{$s->[0]};
    }
    _ppi_state_restore($ppi_snap);
    return undef;
  }
  # a map / grep / sort / do block is a match scope, per element / call (#684)
  $forms = [$self->_match_scoped(@$forms)] if $for_func =~ /\A(?:map|grep|sort|do)\z/;
  return [['let', ['list', ['list', '*pcl-current-package*', '*pcl-current-package*']],
           @$forms]] if $pkg_switch;
  return $forms;
}

# task #78 step 2: anonymous `sub { … }` in expression position — the
# raw_lambda sibling of the map/grep/sort/eval re-host.  Returns v1's exact
# lambda WRAPPER as one CLForm (`&rest %_args` + `@_` flatten +
# *pcl-caller-wantarray* snapshot + the p-sub-frame leave rule), with the body
# lowered like a named sub body (_lower_body_regime: void regime + tail
# caller-context restore).  Unlike a NAMED sub (hoisted, so _lower_sub
# clears _let_bound_vars), an anon sub CLOSES OVER the enclosing lexicals —
# the live sets are kept, only body-local additions are unwound.  undef =
# decline (v1's parse_block_as_function text as before).
sub _lower_embedded_anon {
  my ($self, $block) = @_;
  my $census = $ENV{PCL_E2_RAW_CENSUS};
  my @stmts = grep { ref $_ && $_->significant && !$_->isa('PPI::Statement::Null') }
              $block->schildren;
  if (!@stmts) {
    # Empty sub {}: v1's wrapper, whose body's value is the empty list (#2680
    # — _lower_body_regime's empty-body answer; it used to be an empty :void
    # let, i.e. raw NIL, one undef element in a list).
    return $self->_anon_sub_named(
           ['lambda', ['list', '&rest', '%_args'],
            ['let', ['list',
                     ['list', '@_', ['p-flatten-args', '%_args']],
                     $self->_anon_home_pkg_binding,
                     ['list', '*pcl-caller-wantarray*', '*wantarray*']],
             ['p-sub-frame', ':no-match',
              ['block', 'nil', ['p-return-empty']]]]]);
  }

  # A package switch in the body lowers natively (#6301): the lambda below
  # binds *pcl-current-package* per call (_anon_home_pkg_binding), which is
  # the runtime restore the native nested-package branch relies on -- a bare
  # map / grep / do lambda has none, so the block form still declines.
  # Lowered here, a `use` in the body joins the #55 interleave at its own
  # position (_blk_sched) and a named sub nested in it is defined at its
  # closing brace (_hoist_nested_sub, _def_pos), as in a named sub; v1's
  # route put both at the section head (`exception { package R; use
  # Moo::Role; sub m {} }` imported before every BEGIN above it) or left the
  # named sub undefined until the anon sub first RAN.
  # A tail declaration converts when the $decl_tail machinery covers its
  # value semantics (s307).
  if ($stmts[-1]->isa('PPI::Statement::Variable')
      && !$self->_tail_block_stmt_ok($stmts[-1])) {
    warn "pcl-raw\tanon-decl:tail-decl\n" if $census;
    return undef;
  }

  my $env = $self->environment;
  my $ppi_snap    = _ppi_state_snapshot(@stmts);
  my %saved_lex   = %{ $self->{_live_lex} // {} };
  my %saved_lb    = %{ $self->{_let_bound_vars} // {} };
  my $scope_depth = scalar @{ $env->scope_stack };
  my @side_snaps  = map { [$_, scalar @{ $self->{$_} // [] }] }
                    qw(_captured_decls _hoisted_decls _hoisted_defs
                       _hoisted_def_lines _sched_defs _sched_lines);

  $env->in_subroutine($env->in_subroutine + 1);
  my $forms = eval {
    # Fresh context: the enclosing sub's :void regime does not reach into
    # the lambda (its dynamic *wantarray* at call time is the CALLER's).
    local $env->{wa_void_active} = 0;
    my $vi = Pl::VarAnnotator->analyze(\@stmts, undef, $self->_cur_sub_info, $self);
    $env->push_scope;
    [ $self->_lower_body_regime(\@stmts, $vi) ];
  };
  $env->in_subroutine($env->in_subroutine - 1);
  pop @{ $env->scope_stack } while @{ $env->scope_stack } > $scope_depth;
  $self->{_live_lex} = \%saved_lex;
  $self->{_let_bound_vars} = \%saved_lb;

  if (!$forms || !@$forms || grep { _embed_form_unsafe($_) } @$forms) {
    if ($census) {
      my $why = !$forms ? 'lower-died: ' . substr(($@ // '') =~ s/\s+/ /gr, 0, 60)
              : !@$forms ? 'empty-forms'
              : 'embed-unsafe';
      warn "pcl-raw\tanon-decl:$why\n";
    }
    for my $s (@side_snaps) {
      splice @{ $self->{$s->[0]} }, $s->[1] if $self->{$s->[0]};
    }
    _ppi_state_restore($ppi_snap);
    return undef;
  }
  # The capture scope only where the body can write the match state (task
  # #5545): Pl::Manifest's walk, the one a named sub's `:needs` comes from;
  # an unproven body keeps the frame's default scope.
  my @no_match = Pl::Manifest::may_write_match_state(@$forms) ? () : (':no-match');
  my $lambda = ['lambda', ['list', '&rest', '%_args'],
                ['let', ['list',
                         ['list', '@_', ['p-flatten-args', '%_args']],
                         $self->_anon_home_pkg_binding,
                         ['list', '*pcl-caller-wantarray*', '*wantarray*']],
                 ['p-sub-frame', @no_match,
                  ['block', 'nil', @$forms]]]];
  # A sub that compiles perl at run time is CLONED per evaluation, and the
  # CLONE is its call frame (p-cloned-sub): the inner function is one object
  # shared by every clone, so a frame naming it could not carry the name
  # Sub::Util::set_subname gives one clone (s552h: caller(0)[3] and
  # next::method inside a renamed sub with a string eval read PKG::__ANON__).
  # Such a body always reads frames (a string eval may call `caller').
  return ['p-cloned-sub', ['p-anon-sub', '"' . $self->_anon_home_pkg . '"', $lambda]]
    if _anon_compiles_at_runtime($block);
  return $self->_anon_sub_named($lambda, $block);
}

# ── PER-EVALUATION CLONING (task #1083) ──────────────────────────────────────
# perl re-uses ONE CV for a `sub {…}` evaluated repeatedly, and clones a fresh
# one only when the body CAN COMPILE PERL AT RUN TIME — PL_cv_has_eval.
# Measured over nine shapes (perl 5.40.3, scratch/s470bi/p1083/b.pl):
#
#   same       sub { 1 }              sub { my $x; $x }      sub { s/$x/1/ }
#              sub { use re "eval"; 1 }   sub { s/1/1/e }    sub { eval { 1 } }
#   different  sub { eval "1" }       sub { s/1/1/ee }
#              sub { use re "eval"; my $x; s/$x/1/ }
#
# PCL matched the `same` half BY ACCIDENT: a lambda with no free lexical is
# hoisted into a constant by SBCL, so two evaluations are one object — and it
# therefore missed the whole `different` half (t/op/closure.t rows 273/274,
# an `isnt` on two subs made in one loop).  This is the discriminator; the
# wrapper is `p-cloned-sub` in the runtime, which carries the why.
#
# The three events, and why each is asked the way it is:
#   * a string `eval` — an `eval` Word NOT followed by a Block.  Same test the
#     file/named-sub scan in `parse` makes (`:string-eval`); asked here of a
#     BLOCK rather than the document, because the answer is per anon sub.
#   * `s///ee` — the SECOND `e` evals the replacement's RESULT as perl code.
#     PPI's get_modifiers collapses `ee` to `e => 1` (probed), so the count
#     comes from the trailing modifier letters of the token text.
#   * `use re 'eval'` in scope AND a pattern built at run time.  BOTH are
#     required: the pragma alone and an interpolated pattern alone are each
#     `same` in perl.
#
# A NESTED `sub {…}` is NOT excluded, and that is measured, not assumed:
# `sub { sub { my $q = sub { eval "1" }; 2 } }` is DIFFERENT in perl, so the
# mark propagates OUT of an inner sub — the outer must hand back a fresh inner
# each time.  `sub { sub { my $q = sub { 1 }; 2 } }` stays SAME.
sub _anon_compiles_at_runtime {
  my ($block) = @_;
  my $hits = $block->find(sub {
    my $e = $_[1];
    return 1 if Pl::PExpr::TokenUtils::eval_word($e);
    return 1 if $e->isa('PPI::Token::Regexp::Substitute');
    return 1 if $e->isa('PPI::Token::Regexp::Match');
    return '';
  }) || [];
  for my $tok (@$hits) {
    if ($tok->isa('PPI::Token::Word')) {
      my $nx = $tok->snext_sibling;
      next if $nx && $nx->isa('PPI::Structure::Block');   # eval BLOCK compiles nothing
      return 1;
    }
    return 1 if Pl::PExpr::TokenUtils::subst_e_count($tok) >= 2;
    return 1 if _regex_pattern_interpolates($tok) && _re_eval_in_scope($tok);
  }
  return 0;
}

# Does this regex build its pattern at RUN time?  A sigil followed by a name
# or a brace, in a pattern whose delimiter is not the non-interpolating `'`.
sub _regex_pattern_interpolates {
  my ($tok) = @_;
  return 0 if $tok->content =~ /^(?:s|m|qr)?'/;
  my $pat = eval { $tok->get_match_string };
  return 0 unless defined $pat;
  return $pat =~ /(?<!\\)[\$\@][\{\w]/ ? 1 : 0;
}

# Is `use re 'eval'` lexically in force at TOK?  perl scopes the pragma
# lexically, so the walk goes out through every enclosing block to the
# document and looks at the statements that PRECEDE the one TOK is in.
sub _re_eval_in_scope { return re_pragma_at($_[0])->{eval} }

# THE `use re` / `no re` SCOPE WALK (one walk for both of the pragma's
# lexical facts -- `eval` and the DEFAULT MODIFIERS of `use re '/FLAGS'`,
# task #4042; ir-spec §10 "default modifiers").  perl scopes the pragma
# lexically: the statements that PRECEDE TOK in every enclosing block, from
# the document inward, are applied in source order, the way re.pm's bits()
# applies them to %^H at each statement's compile.  Answers
# { eval => 0|1, flags => LETTERS } where LETTERS are the default modifier
# letters in force (`xx` as two x's, the charset as its letters), '' for none.
#
# re.pm's rules, read from its bits() (5.40.3): a `/...` argument turns each
# letter on (`use`) or off (`no`); a second `x` in one argument is `xx`, a
# second `a` is `aa`; the charset letters d/l/u/a/aa are EXCLUSIVE (the last
# `use` wins, a `no` removes only the charset it names); `no re` with no
# argument turns everything off.  A document with no `re` include at all is
# answered from a per-document flag, so the common case costs one parent walk.
sub re_pragma_at {
  my ($tok) = @_;
  # A string eval's compile starts from its SITE's state (#4101, $RE_SEED);
  # its own `use re` / `no re` statements apply on top, in source order.
  my $none = $RE_SEED ? { eval => $RE_SEED->{eval}, flags => $RE_SEED->{flags} }
                      : { eval => 0, flags => '' };
  my @chain;
  my $node = $tok;
  while (my $parent = $node->parent) {
    unshift @chain, [$parent, $node]
      if $parent->isa('PPI::Structure::Block') || $parent->isa('PPI::Document');
    $node = $parent;
  }
  return $none unless $node->isa('PPI::Document');
  $node->{_pcl_has_re_pragma} //= ($node->find(sub {
    $_[1]->isa('PPI::Statement::Include') && ($_[1]->module // '') eq 're'
  }) ? 1 : 0);
  return $none unless $node->{_pcl_has_re_pragma};
  my %st = (eval => 0, bits => {}, charset => '');
  _re_seed_state(\%st, $RE_SEED) if $RE_SEED;
  for my $pair (@chain) {
    my ($parent, $inner) = @$pair;
    for my $sib ($parent->schildren) {
      last if $sib == $inner;
      next unless $sib->isa('PPI::Statement::Include');
      next unless ($sib->module // '') eq 're';
      _re_pragma_apply(\%st, $sib);
    }
  }
  my $b = $st{bits};
  my $flags = join '', map { $b->{$_} ? $_ : '' } qw(m s i x);
  $flags .= 'x' if $b->{xx};
  $flags .= join '', map { $b->{$_} ? $_ : '' } qw(n p);
  $flags .= $st{charset} if $st{charset} ne '' && $st{charset} ne 'd';
  return { eval => $st{eval}, flags => $flags };
}

# THE INHERITED `use re` STATE of a string eval (#4101): perl compiles the
# eval text with its site's hints, so the site's default modifiers and
# `use re 'eval'` are in force from the text's first statement.  The site
# hands them over as the pseudo-features `re-flags:LETTERS` / `re-eval`
# (_scan_eval_site_features); parse() binds $RE_SEED to them for the unit.
sub _eval_re_seed {
  my ($self) = @_;
  return undef unless $self->eval_mode;
  my ($flags, $eval) = ('', 0);
  for my $f (@{ $self->eval_features // [] }) {
    if ($f =~ /\Are-flags:(\w+)\z/) { $flags = $1 }
    elsif ($f eq 're-eval')         { $eval  = 1 }
  }
  return ($flags ne '' || $eval) ? { flags => $flags, eval => $eval } : undef;
}

# The walk's state from a seed's LETTERS, the inverse of re_pragma_at's
# answer: a second `x` is `xx`, a trailing a / aa / l / u is the charset.
sub _re_seed_state {
  my ($st, $seed) = @_;
  $st->{eval} = $seed->{eval} ? 1 : 0;
  my $nx = 0;
  for my $c ($seed->{flags} =~ /(aa|.)/g) {
    if ($c =~ /\A(?:[lu]|aa?)\z/) { $st->{charset} = $c; next }
    $c = 'xx' if $c eq 'x' && ++$nx == 2;
    $st->{bits}{$c} = 1;
  }
  return;
}

# Apply ONE `use re ...` / `no re ...` statement to the walk's state (re.pm's
# bits(), the subset that is lexical: eval and the `/FLAGS` defaults).
sub _re_pragma_apply {
  my ($st, $inc) = @_;
  my $on = ($inc->type // 'use') eq 'use';
  my @args;
  for my $t (@{ $inc->find(sub {
               $_[1]->isa('PPI::Token::Quote') || $_[1]->isa('PPI::Token::QuoteLike::Words')
             }) || [] }) {
    push @args, $t->isa('PPI::Token::QuoteLike::Words') ? $t->literal : $t->string;
  }
  if (!@args) {
    # `no re;` turns every subpragma off; `use re;` does nothing.
    %$st = (eval => 0, bits => {}, charset => '') if !$on;
    return;
  }
  for my $s (@args) {
    if ($s eq 'eval') { $st->{eval} = $on ? 1 : 0; next }
    next unless $s =~ s{^/}{};
    my $na = ($s =~ tr/a//);
    $s =~ tr/a//d;
    my @letters = split //, $s;
    push @letters, ($na >= 2 ? 'aa' : 'a') if $na;
    my $nx = 0;
    for my $c (@letters) {
      if ($c =~ /\A(?:[dlu]|aa?)\z/) {
        if ($on) { $st->{charset} = $c }
        elsif ($st->{charset} eq $c) { $st->{charset} = '' }
        next;
      }
      $c = 'xx' if $c eq 'x' && ++$nx == 2;
      next unless $c =~ /\A(?:[msixnp]|xx)\z/;
      $st->{bits}{$c} = $on ? 1 : 0;
    }
  }
}

# A pattern literal's own modifier LETTERS with the `use re '/FLAGS'` defaults
# in force at TOK merged in (task #4042): perl ORs the default modifiers into
# every pattern compiled in the scope, except that an explicit charset
# modifier on the pattern replaces the default charset.  `xx` is kept as two
# x's (the literal's own spelling of it).
sub re_merge_default_flags {
  my ($own, $tok) = @_;
  $own //= '';
  my $def = re_pragma_at($tok)->{flags};
  return $own if $def eq '';
  my $out = $own;
  my $own_cs = $own =~ /[adlu]/;
  my ($dx, $ox) = (($def =~ tr/x//), ($own =~ tr/x//));
  $out .= 'x' x ($dx - $ox) if $dx > $ox;
  for my $c (split //, $def) {
    next if $c eq 'x';
    if ($c =~ /[adlu]/) { next if $own_cs; $out .= $c; next }
    $out .= $c if index($out, $c) < 0;
  }
  return $out;
}


# The `(*pcl-current-package* "Pkg")` binding an anon sub's wrapper carries
# (task #515).  A sub's home package is the package it was COMPILED in, and
# every "unqualified name → current package" rule that runs at RUN time reads
# `*pcl-current-package*` (ir-spec §7.1, s442d) — the symbolic sub resolver
# %p-resolve-sub-symbol above all.  A NAMED sub gets this from p-sub, which
# rebinds per call to `(pcl-pkg-perl-name (symbol-package ',name))`; an anon
# lambda has no name to read a package off, so the emitter supplies the same
# fact as a compile-time constant.
#
# Without it the wrapper simply inherited whatever binding the CALLER had,
# and that is wrong in BOTH directions, which is why it is not a near-miss:
# `package X; our $c = sub { &{"xf"}() }` called from main resolved main::xf
# (perl: X::xf), and a closure built in main and handed to `X::run` resolved
# X::xf (perl: main::xf).  It also fixes `caller` one frame in: p-sub pushes
# the value of *pcl-current-package* as the caller's package, so a named sub
# called from an X closure reported main.
#
# This is the SAME binding p-sub makes and NOT a second mechanism; it goes in
# the wrapper's existing parallel `let` (it depends on none of the others).
# ONLY `sub {…}` literals get it: a map/grep/sort BLOCK is not a sub in perl
# and runs in the package that is current at the call, which is what the
# unbound lambda already does (probed — `package M; @r = map { &{"mf"}() } (1)`
# was already right).  The v1 text twin of this wrapper is
# Pl::Parser::parse_block_as_function's $is_anon_sub arm, which emits the same
# binding — the two spellings of one wrapper must not drift.
sub _anon_home_pkg {
  my ($self) = @_;
  return ($self->environment && $self->environment->current_package)
         ? $self->environment->current_package : 'main';
}
sub _anon_home_pkg_binding {
  my ($self) = @_;
  return ['list', '*pcl-current-package*', '"' . $self->_anon_home_pkg . '"'];
}

# The same home package NAMES the sub (task #3492): `(p-anon-sub "PKG" LAMBDA)`
# makes the function "PKG::__ANON__", which is how B's GV->STASH->NAME and
# builtin::sub_stash learn perl's CvSTASH (cl/pcl-runtime.lisp p-anon-sub).
# The v1 text twin is Pl::Parser::parse_block_as_function's $is_anon_sub arm.
sub _anon_sub_named {
  my ($self, $lambda, $block) = @_;
  return ['p-anon-sub', '"' . $self->_anon_home_pkg . '"',
          ($block && anon_reads_frames($block) ? (':frame') : ()), $lambda];
}

# Does an anonymous sub's BODY read the call frames (s539d, task #233 item
# 3)?  Then its p-anon-sub carries :frame and it is a frame of caller()'s
# walk, as perl's anonymous subs always are.  Only where it can be READ,
# because the frame costs +3.5 ns per call (the measurement is in
# p-anon-sub's docstring): the body calls the `caller' builtin, or compiles
# perl at run time (_anon_compiles_at_runtime: a string eval and its
# kin), whose code may.  A sub the body CALLS that calls caller(1) does not
# see this frame unless the body itself reads one -- the residue
# docs/not-supported.md ns-caller-fidelity names.  ONE predicate: the v1
# seam's anonymous-sub arm (Pl::Parser::parse_block_as_function) asks it too.
# A body that does `goto &f` (any `goto`: #6600, s552c) has a frame as well:
# p-goto-sub REPLACES the current frame -- it pops one and restores the
# caller's package from it -- so a frameless anonymous sub let it restore
# nothing at depth 0 (the target's `caller` named the anonymous sub's home
# package: `*import = sub { goto &Exporter::import }` exported into its own
# package) and pop the CALLER's frame below that.
# The THIRD word family is a method NAME (#6709, s552h): `->next::method',
# `->next::can', `->maybe::next::method' read the enclosing method's name and
# package from the frames (lib/mro.pm _nextcan), and Mojo::Base's `weak => 1'
# attributes call `shift->next::method(@_)' from an anonymous `new' renamed by
# Sub::Util::set_subname -- without a frame the walk found the sub that called
# `CLASS->new'.
# A name in any spelling the body can show counts (the reviewing session's
# s552h ruling: a missed frame must not let the walk pick the WRONG method,
# which it does when the frameless sub was renamed and the frame it finds is
# a method of the invocant's class): the method call `->next::method', the
# function call `next::method($self)', `&next::method' / `\&next::method',
# the name as a STRING (`->can('next::method')', `my $m = "next::method"'),
# and -- the name is then unknown here -- every DYNAMIC method call `->$m' /
# `->${ \ ... }', and every call through a CODE REFERENCE (`$c->(...)',
# `$h{c}(...)', `&$c', `&{...}'): a reference to next::method can be made
# anywhere (`my $nm = \&next::method' at file scope) and called in a renamed
# body.  The s552h census: 28 of Mojolicious' 408 anonymous subs had a frame,
# the code-reference rule adds 14; over the 174 CPAN-D distributions 1,004 of
# 21,718, adding 486 (2.2 %); each pays the frame's +3.5 ns a call.  What is
# left is a NAMED sub that the renamed body calls and that does
# `goto &next::method' (the goto replaces the named frame, and the renamed
# body is not one): docs/not-supported.md ns-mro, the ns-caller-fidelity
# residue.
my %FRAME_WORD   = map { $_ => 1 } qw(caller CORE::caller goto CORE::goto);
my %FRAME_METHOD = map { $_ => 1 } qw(next::method next::can maybe::next::method);
my $FRAME_METHOD_RE = qr/\b(?:maybe::)?next::(?:method|can)\b/;
sub anon_reads_frames {
  my ($block) = @_;
  my $calls = $block->find(sub {
    my $e = $_[1];
    if ($e->isa('PPI::Structure::List')) {          # `$c->(...)', `$h{c}(...)'
      my $p = $e->sprevious_sibling;
      return ($p && (($p->isa('PPI::Token::Operator') && $p->content eq '->')
                     || $p->isa('PPI::Structure::Subscript'))) ? 1 : '';
    }
    return 1 if $e->isa('PPI::Token::Cast') && $e->content eq '&';   # `&$c', `&{...}'
    if ($e->isa('PPI::Token::Operator') && $e->content eq '->') {
      my $n = $e->snext_sibling;
      return ($n && (($n->isa('PPI::Token::Symbol') && $n->content =~ /\A\$/)
                     || ($n->isa('PPI::Token::Cast') && $n->content eq '$'))) ? 1 : '';
    }
    if ($e->isa('PPI::Token::Symbol')) {
      return $FRAME_METHOD{$e->content =~ s/\A&//r} ? 1 : '';
    }
    if ($e->isa('PPI::Token::Quote')) {
      return $e->string =~ $FRAME_METHOD_RE ? 1 : '';
    }
    return '' unless $e->isa('PPI::Token::Word');
    my $c = $e->content;
    return 1 if $FRAME_METHOD{$c};
    return '' unless $FRAME_WORD{$c};
    my $p = $e->sprevious_sibling;
    return !($p && $p->isa('PPI::Token::Operator') && $p->content eq '->');
  });
  return 1 if $calls;
  return _anon_compiles_at_runtime($block) ? 1 : 0;
}

# Embed-safety scan — shared implementation lives in Pl::CLForm (PExpr's
# hash-constructor route needs it too and must not depend on Parser2).
sub _embed_form_unsafe { Pl::CLForm::embed_unsafe($_[0]) }

# Cached self-weakened closure installed as the fallback parser's `_v2_embed`
# slot (a plain coderef, so PExpr needs no Parser2 knowledge).
sub _embed_hook {
  my ($self) = @_;
  return $self->{_embed_hook} //= do {
    weaken(my $weak = $self);
    sub { $weak ? $weak->lower_embedded_block(@_) : undef };
  };
}

# ---------------------------------------------------------------- expressions

# ONE expression compiler (Phase A of docs/plan-one-compiler-s411.md): parse
# once, lower once.  $ctx describes the expression's position:
#   undef → scalar; 1 → list (a foreach list `2..$n` is a range, not a
#   scalar flip-flop); ':void' → statement position; 'inherit' →
#   return/sub-tail (the callee sees the CALLER's *wantarray*).
# History: until s411 this function first tried a second, strict-subset
# generator (ExprToCL2) on a discarded parse and re-parsed the same tokens
# through v1 when it declined — 88 % of the time.  Measured, the two
# generators' whole emission difference was two rules, both now Kind-A
# gates inside ExprToCL (`insensitive-call`, `elem-setf`); the second parse,
# the token snapshot/restore around it, the string context encoding and the
# native/fallback census went with it.
sub _lower_expr {
  # %opt: as_key => 1 compiles a hash ELEMENT's subscript by the emitter's key
  # rule (Pl::Parser::_parse_expression_form; the structured `local`, s533c).
  my ($self, $parts, $stmt, $ctx, $rvalue, %opt) = @_;
  my @parts = _strip_semi(@$parts);
  die "Parser2: empty expression" unless @parts;
  $self->_seam_note_expr(\@parts) if _seam_census();

  # v2's ctx → PExpr's numeric context (SCALAR_CTX 0, LIST_CTX 1, VOID_CTX 2,
  # INHERIT_CTX 3).  'inherit' MUST map to INHERIT_CTX so a context-sensitive
  # operator emits its runtime *wantarray* check (`return 1..4` → range in
  # list context, flip-flop in scalar); collapsing it to scalar always
  # produced flip-flop.
  my $fb_ctx = !defined $ctx        ? 0
             : "$ctx" eq '1'        ? 1
             : "$ctx" eq 'inherit'  ? 3
             : "$ctx" eq ':void'    ? 2
             :                        0;
  if (!$self->{_lower_expr_plain}) {
    if (my $why = $self->_gate_seam_my_shadow(@parts)) {
      return $self->_seam_shadow_drop(\@parts, $stmt, $why);
    }
  }
  # ONE parse, ONE generator, no capture: nothing emits v1 text during an
  # expression lowering any more — an embedded block the structural route
  # declines is compiled by v1 INSIDE the hook (lower_embedded_block →
  # _embed_via_v1, under its own capture_v1) — so this parse needs neither a
  # scratch section nor a drain.  Parser2::parse asserts the seam parser's
  # standing section is still empty at the end (assert_seam_clean).
  my $p = $self->fallback_parser;
  my $form = do {
    # The embedded-block hook is live for this whole parse: every block
    # PExpr meets is answered by lower_embedded_block.
    local $p->{_v2_embed} = $self->_embed_hook;
    # #2103: whether the expression's ROOT is an rvalue (a scalar initialiser,
    # an assignment RHS, a condition) — ExprToCL::_deref_is_rvalue asks it for
    # a dereference that IS the root.  Set on every lowering (0 by default), so
    # an embedded block's own expressions never inherit their host's answer.
    local $p->lex_home->{_deref_rvalue_root} = $rvalue ? 1 : 0;
    # E2.final root flip: the form entry (gen_node_form) — the tree's raw
    # residue is only the genuinely-declining subtrees.  The two facts are
    # what the Kind-A rules in ExprToCL read.
    # _lower_expr_plain: a lowering asked FOR the v1 statement layer (its
    # `local` bridge, local_stmt_text_for_v1) takes no facts -- v1's own
    # expression entry never passed them, and the facts belong to the
    # structural context, not to the block v1 is compiling.
    $p->_parse_expression_form(\@parts, $stmt, $fb_ctx,
      ($self->{_lower_expr_plain} ? () : (
        sub_info   => $self->_cur_sub_info,
        lexicals   => $self->{_let_bound_vars} // {},
        var_facts  => $self->{_cur_vi} // {})),
      ($opt{as_key} ? (as_key => 1) : ()));
  };
  die "Parser2: expression fallback failed for: " . join(' ', map { $_->content } @parts)
    unless defined $form;
  $self->_seam_lex_assign_fix($form);
  return $form;
}

# Legacy-boundary parity: the old pipeline rewrites (p-scalar-= $x …) to
# (p-my-= $x …) for let-bound names inside _emit, which the fallback seam
# bypasses (v2-native assignments never need this — they are lowered as
# p-my-=/setf forms).  Structural heads swap in place; raw residue chunks
# (declined subtrees) get v1's own text rewrite.
sub _seam_lex_assign_fix {
  my ($self, $form) = @_;
  my $lb = $self->{_let_bound_vars} // {};
  return unless %$lb;
  # `my $w; $w = sub { … $w->(…) … }` is a REFERENCE CYCLE: the closure
  # captures the very variable that holds it, so perl frees NEITHER — and this
  # runs once per seam expression.  Measured s406 (task #128): two CVs and
  # their pads leaked per transpile, ~8.5 kB for a 40-character eval string and
  # ~150 kB for a 1.4 kB one, growing linearly with no plateau — which is that
  # task's original report, "~6 GB after ~1400 eval requests" in a long-lived
  # `pl2cl --server`.  __SUB__ (feature current_sub, on under `use v5.30`)
  # recurses without naming itself, so the closure dies with its caller.
  my $walk = sub {
    my ($f) = @_;
    if (Pl::CLForm::is_raw($f)) {
      for my $var (keys %$lb) {
        my $pat = quotemeta("(p-scalar-= $var");
        $$f =~ s/$pat(?=[\s)])/(p-my-= $var/g;
      }
      return;
    }
    return unless ref $f eq 'ARRAY';
    $f->[0] = 'p-my-='
      if @$f >= 2 && !ref $f->[0] && $f->[0] eq 'p-scalar-='
      && !ref $f->[1] && $lb->{$f->[1]};
    __SUB__->($_) for @$f;
  };
  $walk->($form);
}

# Apply v1's _auto_defined_cond to a loop condition that lowered through the
# fallback seam: `(p-scalar-= $x (p-each …))` → wrapped in (p-defined $x),
# bare `(p-readline …)` → `(progn (p-setf $_ …) (p-defined $_))`, etc.
# Since the E2.final root flip the fallback returns TREES, so the four text
# rewrites are decided structurally here; a raw root (PARSE ERROR shape)
# still delegates to v1's text matcher.
my %AUTO_DEFINED_HEAD = map { $_ => 1 } qw(p-each p-readdir p-readline p-glob);
sub _auto_defined_raw {
  my ($self, $cond) = @_;
  return raw($self->fallback_parser->_auto_defined_cond($$cond))
    if Pl::CLForm::is_raw($cond);
  return $cond unless ref $cond eq 'ARRAY' && @$cond && !ref $cond->[0];
  my ($head, @a) = @$cond;
  if ($head =~ /^p-(?:scalar|my)-=$/ && @a == 2 && !ref $a[0] && $a[0] =~ /^\$/
      && _auto_defined_call($a[1])) {
    return ['progn', $cond, ['p-defined', $a[0]]];
  }
  # (`setf` as well as `p-setf`: ExprToCL's elem-setf rule writes a let-bound
  # container's element through CL setf directly, s411.  A TERNARY target,
  # `($c ? $a : $b) = readdir(D)`, is a scalar assignment too: defins.t t10.)
  if (($head eq 'p-setf' || $head eq 'setf') && @a == 2 && ref $a[0] eq 'ARRAY'
      && !ref $a[0][0] && $a[0][0] =~ /^p-(?:(?:gethash|aref)(?:-deref)?|if)$/
      && _auto_defined_call($a[1])) {
    return ['p-defined', $cond];
  }
  if ($head eq 'p-setf' && @a == 2 && !ref $a[0] && $a[0] eq '$_'
      && _auto_defined_call($a[1])) {
    return ['progn', $cond, ['p-defined', '$_']];
  }
  if (_auto_defined_call($cond)) {
    return ['progn', ['p-setf', '$_', $cond], ['p-defined', '$_']];
  }
  return $cond;
}

# An each/readdir/readline/glob call form, possibly under the emitter's
# CONTEXT BIND — `(p-scalar-ctx …)` since #281 item 1, and still a bare `let`
# where two variables are bound together — or a raw chunk with that text shape
# (a declined subtree in the RHS position).  BOTH spellings must be seen
# through: a context wrap the detector cannot see past silently drops perl's
# implicit defined() and turns `while (my $l = <FH>)` into a loop that stops on
# a "0" line (caught by the corpus A/B when the macros landed, s414).
my %CTX_MACRO_HEAD = map { $_ => 1 } qw(p-list-ctx p-scalar-ctx p-void-ctx p-caller-ctx);
sub _auto_defined_call {
  my ($f) = @_;
  if (Pl::CLForm::is_raw($f)) {
    return $$f =~ /^(?:\(let \(\(\*wantarray\* (?:nil|t)\)\) |\(p-(?:list|scalar|void|caller)-ctx )?\(p-(?:each|readdir|readline|glob)\b/;
  }
  return 0 unless ref $f eq 'ARRAY' && @$f && !ref $f->[0];
  return 1 if $AUTO_DEFINED_HEAD{$f->[0]};
  return _auto_defined_call($f->[-1]) if $f->[0] eq 'let' && @$f >= 3;
  return _auto_defined_call($f->[-1]) if $CTX_MACRO_HEAD{$f->[0]} && @$f >= 2;
  return 0;
}

# -------------------------------------------------- #189: writes through @_

# perl's @_ elements are ALIASES of the caller's arguments, so `$_[0] = …`
# inside a sub assigns the CALLER's variable.  PCL can only honour that when
# the caller handed over a BOX, and boxing every call argument is off the table
# (DECIDED: no blanket boxing of call arguments).  So the rare fact is detected
# where it lives — the callee's body — carried on sub_info, and consumed at
# call sites as one more VarAnnotator boxing event (`arg-to-writer`), exactly
# the way `chomp $x` already forces $x boxed.
#
# CONSERVATIVE BY CONSTRUCTION (fable-answers-s323.md §1.1): every @_ / $_[N]
# occurrence must be a PROVEN read, and the aliasing ESCAPES (\$_[N], \@_,
# `&callee;`, `goto &sub`, handing @_ to an unknown callee) count as writes.
# A false positive costs one boxed argument; a false negative re-creates the
# silent dirname bug with only the runtime's "Cannot modify non-boxed value"
# warning as a witness.  That warning stays as the backstop for what this
# scan cannot see (coderef calls, method dispatch, cross-file callees).

# Builtins that CONSUME values, so handing them @_ or $_[N] copies rather than
# aliases.  Anything not listed is treated as a callee that may alias.
# map/grep are NOT here: they alias $_ to their list elements, so they get the
# same body-scan rule as a foreach (see _map_grep_topic_writes) — listing them
# as value consumers was a probe-found false negative (s332).
my %ARG_VALUE_FN = map { $_ => 1 } qw(
  scalar defined ref exists delete wantarray return
  join sprintf printf print say die warn croak confess carp cluck
  push unshift shift pop splice sort reverse keys values each
  split length uc lc ucfirst lcfirst sprintf index rindex sprintf abs int);

# The Word whose argument list $node sits in — paren form `f(… $node …)` or
# bare form `f $node`.  Undef when $node is not in an argument position.
sub _arg_owner_word {
  my ($node) = @_;
  for (my $p = $node->parent; $p; $p = $p->parent) {
    last if $p->isa('PPI::Structure::Block');       # a block is not an arg list
    if ($p->isa('PPI::Structure::List')) {
      my $w = $p->sprevious_sibling;
      return ($w && $w->isa('PPI::Token::Word')) ? $w : undef;
    }
  }
  # Bare form: walk left over the comma-separated list to its leading Word.
  my $prev = $node->sprevious_sibling;
  while ($prev) {
    return $prev if $prev->isa('PPI::Token::Word');
    last if $prev->isa('PPI::Token::Operator') && $prev->content ne ',';
    $prev = $prev->sprevious_sibling;
  }
  return undef;
}

my $ASSIGN_OP_RE = qr/^(?:=|\*\*=|\|\|=|&&=|\/\/=|x=|<<=|>>=|[-+.*\/%|&^]=)$/;

# Builtins that VIVIFY the undefined reference they dereference:
# `push @{ $_[0] }, 7`, `keys %{ $_[0] }`, `exists ${ $_[0] }{k}`.
my %DEREF_VIVIFY_FN = map { $_ => 1 } qw(
  push unshift shift pop splice keys values each exists delete map grep);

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
  return 1 if $after && ($after->isa('PPI::Structure::Subscript')
                         || $after->isa('PPI::Token::Operator')
                         && $after->content =~ /\A(?:$ASSIGN_OP_RE|\+\+|--|=~|->)\z/);
  my $before = $cast->sprevious_sibling;
  return 1 if $before && ($before->isa('PPI::Token::Cast')
                          || $before->isa('PPI::Token::Operator')
                          && $before->content =~ /\A(?:\+\+|--)\z/);
  my $st = $cast->parent;
  my $li = $st && $st->isa('PPI::Statement') ? $st->parent : undef;
  return 1 if $li && $li->isa('PPI::Structure::List') && $li->parent
           && $li->parent->isa('PPI::Statement::Compound');   # a foreach list
  my $w = _arg_owner_word($cast) or return 0;
  return $DEREF_VIVIFY_FN{ $w->content } || !$ARG_VALUE_FN{ $w->content } ? 1 : 0;
}

# `$_[N]` (SYM is the '$_' Symbol, SUB its '[…]' subscript): written?
sub _args_elem_written {
  my ($sym, $subscript) = @_;
  return 1 if _deref_vivifies($sym, $subscript);
  my $next = $subscript->snext_sibling;
  if ($next && $next->isa('PPI::Token::Operator')) {
    my $c = $next->content;
    return 1 if $c =~ $ASSIGN_OP_RE || $c eq '++' || $c eq '--' || $c eq '=~';
  }
  my $prev = $sym->sprevious_sibling;
  if ($prev) {
    return 1 if $prev->isa('PPI::Token::Cast') && $prev->content eq '\\';   # \$_[0]
    return 1 if $prev->isa('PPI::Token::Operator')
             && ($prev->content eq '++' || $prev->content eq '--');
  }
  # `\( $_[0] )` -- the parenthesised refgen is a ref to the element too
  # (#3862; Pod::Simple::TiedOutFH writes its caller's scalar through it).
  if (!$prev) {
    my $st = $sym->parent;
    my $li = $st && $st->parent;
    if ($li && $li->isa('PPI::Structure::List')) {
      my $c = $li->sprevious_sibling;
      return 1 if $c && $c->isa('PPI::Token::Cast') && $c->content eq '\\';
    }
  }
  # An element in a FOREACH list is aliased by the loop variable (#4086), so
  # it is written exactly when the body writes that variable -- the rule @_
  # itself gets (_foreach_over_args_writes).  `for my $e ($_[0]) { $e =~ … }`
  # has no owner Word (the list follows the Symbol `$e`), so it fell to "not
  # an argument position" = a read, and a raw-slot caller passed a copy.
  {
    my $st = $sym->parent;
    my $li = $st && $st->isa('PPI::Statement') && $st->parent;
    my $co = $li && $li->isa('PPI::Structure::List') && $li->parent;
    if ($co && $co->isa('PPI::Statement::Compound')) {
      my $kw = $co->schild(0);
      $kw = $co->schild(1) if $kw && $kw->isa('PPI::Token::Label');
      return _foreach_over_args_writes($li)
        if $kw && $kw->isa('PPI::Token::Word')
        && $kw->content =~ /\A(?:for|foreach)\z/;
    }
  }
  my $w = _arg_owner_word($sym) or return 0;
  my $n = $w->content;
  return 1 if Pl::VarAnnotator::arg_writing_builtin($n);
  return 1 if $n eq 'substr' || $n eq 'vec' || $n eq 'pos';   # lvalue-capable
  return _map_grep_topic_writes($w, $sym) if $n eq 'map' || $n eq 'grep';
  return 0 if $ARG_VALUE_FN{$n};
  return 1;                       # unknown callee: the alias travels onward
}

# `@_` itself: does this occurrence let the aliases escape?
sub _args_array_escapes {
  my ($sym) = @_;
  my $prev = $sym->sprevious_sibling;
  return 1 if $prev && $prev->isa('PPI::Token::Cast') && $prev->content eq '\\';
  # RHS of an assignment COPIES (`my ($a,$b) = @_`), and so does a bare use in
  # a numeric/boolean position (`@_ == 2`, `if (@_)`, `"@_"`).
  return 0 if $prev && $prev->isa('PPI::Token::Operator')
           && $prev->content =~ $ASSIGN_OP_RE;
  my $w = _arg_owner_word($sym) or return 0;
  my $n = $w->content;
  return 1 if Pl::VarAnnotator::arg_writing_builtin($n);
  return _map_grep_topic_writes($w, $sym) if $n eq 'map' || $n eq 'grep';
  return 0 if $ARG_VALUE_FN{$n};
  return 1;
}

# A write to $_ that carries NO '$_' Symbol token: a bare `s///` or `tr///`
# (binding implicitly to $_) or an argument-less chomp/chop.  Without this,
# `s/x/y/ for @_` — the most common spelling of the aliasing loop — read as a
# no-write body (probe-found, s332).  /r never writes; a form bound with
# =~/!~ writes its explicit target, which the Symbol scan owns.
sub _implicit_topic_write {
  my ($root) = @_;
  my @toks = $root->isa('PPI::Token') ? ($root)
           : $root->can('find')       ? @{ $root->find('PPI::Token') || [] }
           :                            ();
  for my $t (@toks) {
    if ($t->isa('PPI::Token::Regexp::Substitute')
        || $t->isa('PPI::Token::Regexp::Transliterate')) {
      my $prev = $t->sprevious_sibling;
      next if $prev && $prev->isa('PPI::Token::Operator')
           && ($prev->content eq '=~' || $prev->content eq '!~');
      my $mods = eval { $t->get_modifiers } || {};
      next if $mods->{r};
      return 1;
    }
    if ($t->isa('PPI::Token::Word')
        && ($t->content eq 'chomp' || $t->content eq 'chop')) {
      my $next = $t->snext_sibling;
      return 1 if !$next
               || $next->isa('PPI::Token::Structure')
               || ($next->isa('PPI::Token::Word')
                   && $next->content =~ /^(?:for|foreach|if|unless|while|until|and|or)$/);
    }
  }
  return 0;
}

# map/grep ALIAS $_ to their list elements, so handing them @_ (or an alias
# variable) is a write exactly when the block/expr before the list writes $_ —
# the same rule as a foreach over @_.  SYM is the list argument; the nodes
# between the owner word and SYM are the block (block form) or the expression
# (expr form), in both the bare and the parenthesised spelling.
sub _map_grep_topic_writes {
  my ($w, $sym) = @_;
  my @before;
  for (my $s = $sym->sprevious_sibling; $s && $s != $w; $s = $s->sprevious_sibling) {
    push @before, $s;
  }
  return _nodes_write_var(\@before, '$_');
}

# A `foreach` over @_ ALIASES its loop variable to the arguments, so a write to
# the loop variable is a write to the caller's variable.  Returns true when the
# body writes it; a read-only iteration (`for my $x (@_) { push @o, $x }`) is
# the common case and stays unflagged.
sub _nodes_write_var {
  my ($nodes, $var) = @_;
  for my $root (@$nodes) {
    next unless ref $root;
    my @syms = $root->isa('PPI::Token::Symbol') ? ($root)
             : $root->can('find')               ? @{ $root->find('PPI::Token::Symbol') || [] }
             :                                    ();
    for my $sym (@syms) {
      next unless $sym->content eq $var;
      return 1 if _deref_vivifies($sym, $sym);
      my $next = $sym->snext_sibling;
      if ($next && $next->isa('PPI::Token::Operator')) {
        my $c = $next->content;
        return 1 if $c =~ $ASSIGN_OP_RE || $c eq '++' || $c eq '--' || $c eq '=~';
      }
      my $prev = $sym->sprevious_sibling;
      if ($prev) {
        return 1 if $prev->isa('PPI::Token::Cast') && $prev->content eq '\\';
        return 1 if $prev->isa('PPI::Token::Operator')
                 && ($prev->content eq '++' || $prev->content eq '--');
      }
      my $w = _arg_owner_word($sym) or next;
      my $n = $w->content;
      return 1 if Pl::VarAnnotator::arg_writing_builtin($n)
               || $n eq 'substr' || $n eq 'vec' || $n eq 'pos';
      if ($n eq 'map' || $n eq 'grep') {
        return 1 if _map_grep_topic_writes($w, $sym);
        next;
      }
      return 1 unless $ARG_VALUE_FN{$n};
    }
    return 1 if $var eq '$_' && _implicit_topic_write($root);
  }
  return 0;
}

sub _foreach_over_args_writes {
  my ($list) = @_;
  my $compound = $list->parent or return 1;
  return 1 unless $compound->isa('PPI::Statement::Compound');
  my $block;
  for my $c ($compound->schildren) { $block = $c if $c->isa('PPI::Structure::Block') }
  return 1 unless $block;                       # shape not understood → write
  # Loop variable: the Symbol before the list, else the implicit $_.
  my $var = '$_';
  for my $c ($compound->schildren) {
    last if $c == $list;
    $var = $c->content if $c->isa('PPI::Token::Symbol');
  }
  return _nodes_write_var([$block], $var);
}

# THE FACT: does SUB write through @_ to its caller's variables?
sub _sub_writes_args {
  my ($self, $sub) = @_;
  my $block = $sub->block or return 0;

  # (1) @_ PASSTHROUGH: a callee handed our LIVE @_ writes OUR caller's variables.
  return 1 if grep { _passes_args_on($_) } $block->tokens;

  # (2) Every @_ / $_[N] occurrence must be a proven read.  ($#_ is a count.)
  for my $sym (@{ $block->find('PPI::Token::Symbol') || [] }) {
    my $c = $sym->content;
    if ($c eq '@_') {
      my $p = $sym->parent;
      # foreach list gets the alias rule, not the escape rule.
      if ($p && $p->isa('PPI::Statement') && $p->parent
          && $p->parent->isa('PPI::Structure::List')
          && $p->parent->parent
          && $p->parent->parent->isa('PPI::Statement::Compound')) {
        return 1 if _foreach_over_args_writes($p->parent);
        next;
      }
      # Statement-modifier form `EXPR for @_` — same aliasing, no block: the
      # implicit $_ is the alias, so only a write to $_ in EXPR is a write.
      my $prev = $sym->sprevious_sibling;
      if ($prev && $prev->isa('PPI::Token::Word')
          && ($prev->content eq 'for' || $prev->content eq 'foreach')) {
        my @before;
        for my $sib ($p ? $p->schildren : ()) {
          last if $sib == $prev;
          push @before, $sib;
        }
        return 1 if _nodes_write_var(\@before, '$_');
        next;
      }
      # An @_ SLICE `@_[LIST]' is a list of the caller's elements, written
      # exactly when one `$_[N]' would be (`@_[0,1] = (8,9)', `@_[0,1] += 3',
      # `@_[0,1]++': #5466's lvalue slice) -- the element's one predicate.
      my $sl = $sym->snext_sibling;
      if ($sl && $sl->isa('PPI::Structure::Subscript')
          && ($sl->start // '') eq '[') {
        return 1 if _args_elem_written($sym, $sl);
        next;
      }
      return 1 if _args_array_escapes($sym);
      next;
    }
    next unless $c eq '$_';
    my $next = $sym->snext_sibling;
    next unless $next && $next->isa('PPI::Structure::Subscript')
             && ($next->start // '') eq '[';
    return 1 if _args_elem_written($sym, $next);
  }
  return 0;
}

# --------------------------------------------- what a sub's RETURNS prove
#
# ONE walk over every value a named sub can hand back — each explicit
# `return EXPR` and the implicit last-statement value — answering the two
# facts sub_info carries about them:
#
#   insensitive  the caller's *wantarray* provably cannot be observed: no
#                `wantarray` in the body, and every returned value is
#                scalar-SHAPED (Kind-A `insensitive-call`, ir-spec §4).
#   returns      the FAMILY ('num'/'str') of every returned value, when each
#                one is proven and they all agree (Kind-A `raw-return-family`,
#                task #77).  The oracle is VarAnnotator's own — the one that
#                licenses `$x = $a + $b` as a raw write — asked of the sub's
#                returns instead of of the RHS: a sub all of whose returns are
#                operator-coerced or literal hands back a fresh raw CL value,
#                so a call-site write `my $x = f()` is a PROVEN family write
#                and needs no strict-freeze wrapper.
#
# Both are conservative: any doubt → sensitive / no family.  They share the
# walk AND the parse — two questions about the same root, and the pre-pass
# already pays that parse once per return for the context fact.
#
# `find` returns DESCENDANTS, so a `return` inside a nested anon or named sub
# is counted here too.  That is conservative in the safe direction for both
# facts (an extra unproven return only removes a verdict), and it is what
# makes the walk sound without a scope model.
sub _sub_return_facts {
  my ($self, $sub) = @_;
  my %facts = (insensitive => 1, returns => undef);
  my $want_fam = Pl::Passes::enabled('raw-return-family');
  $facts{insensitive} = 0 if $sub->block->content =~ /\bwantarray\b/;

  my %fams;                     # families seen; '' = at least one unproven
  my $decided = sub { !$facts{insensitive} && $fams{''} };
  my $see = sub {               # one returned expression
    my ($expr) = @_;
    my ($scalar_rooted, $fam) = $self->_expr_root_facts($expr, $want_fam);
    $facts{insensitive} = 0 unless $scalar_rooted;
    $fams{ $fam // '' } = 1;
  };

  my $breaks = $sub->block->find('PPI::Statement::Break') || [];
  for my $b (@$breaks) {
    my @k = _strip_semi($b->schildren);
    my $kw = shift @k;
    next unless $kw;
    # `goto` LEAVES this sub's frame, so the value the caller receives is not
    # one this walk can see and the context it is produced in is not this
    # sub's.  `goto &NAME` / `goto &$ref` / `goto EXPR` REPLACE the frame
    # outright: the target runs in THIS sub's CALLER's context (ir-spec §6.4,
    # and p-goto-sub restores *wantarray* for exactly that reason), so this
    # sub's sensitivity IS the target's — unknown.  `goto LABEL` can land
    # anywhere, so its returned value is equally unproven.  Either way the
    # verdict is the one an unknown callee gets (#1045).
    if ($kw->content eq 'goto') {
      $facts{insensitive} = 0; $fams{''} = 1;
      last if $decided->();
      next;
    }
    next unless $kw->content eq 'return';
    if (!@k) { $facts{insensitive} = 0; $fams{''} = 1 }   # bare `return;`
    else     { my ($expr) = _split_modifier(\@k); $see->($expr) }
    last if $decided->();
  }

  my @stmts = grep { $_->significant && !$_->isa('PPI::Statement::Null') }
              $sub->block->schildren;
  my $last = @stmts ? $stmts[-1] : undef;
  if (!$last) { $facts{insensitive} = 0; $fams{''} = 1 }
  elsif ($last->isa('PPI::Statement::Break')) {
    # Its expression was counted with the other returns above.  But a
    # CONDITIONAL trailing return (`return 1 if $ok;`) also lets control fall
    # OFF the end, and that hands back undef / () — no family.  (The context
    # fact answered 1 here before this walk existed; it still does.)
    my @k = _strip_semi($last->schildren);
    shift @k;                                  # 'return'
    my (undef, $mod) = _split_modifier(\@k);
    $fams{''} = 1 if $mod || !@k;
  }
  elsif (ref($last) eq 'PPI::Statement' || $last->isa('PPI::Statement::Variable')) {
    my @k = _strip_semi($last->schildren);
    shift @k if @k && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'my';
    my ($expr) = _split_modifier(\@k);
    # for `my $x = INIT` the statement value is the assignment value
    $see->($expr);
  }
  else { $facts{insensitive} = 0; $fams{''} = 1 }   # compound/other tail

  my @f = keys %fams;
  $facts{returns} = $f[0] if $want_fam && @f == 1 && $f[0] ne '';
  return \%facts;
}

# The expression's ROOT forces scalar shape: an arithmetic/comparison operator
# (coerces its operands, yields one scalar), a scalar variable, a number, or a
# string literal.  A funcall root propagates the caller's context → NOT scalar.
# NOT included: && || // (context-transparent to their right operand) and
# x (repeats lists in list context).
my %SCALAR_ROOT_OP = map { $_ => 1 } qw(+ - * / % ** < > <= >= == != .
                                        eq ne lt gt le ge <=> cmp !);
# The two facts _sub_return_facts asks of ONE returned expression, from ONE
# analysis parse: is its root scalar-forcing, and (when the #77 gate is on)
# what family does VarAnnotator's oracle prove for it.
sub _expr_root_facts {
  my ($self, $parts, $want_family) = @_;
  my $r = $self->_with_analysis_parse($parts, sub {
    my ($expr_o, $id) = @_;
    return [ _scalar_rooted_root($expr_o, $id),
             $want_family
               # The oracle is asked with an EMPTY call table on purpose: a
               # sub's own return family must not depend on WHERE in the file
               # the subs it calls happen to be defined, which a table still
               # being built by this very pre-pass would make it.
               ? Pl::VarAnnotator::value_family({}, $expr_o, $id)
               : undef ];
  });
  return $r ? @$r : (0, undef);
}

# Parse PARTS for ANALYSIS and hand the tree to CB.
#
# parse_expr_to_tree runs cleanup_for_parsing, which DESTRUCTIVELY rewrites the
# `=>` operator to `,` (fat-comma auto-quote) on the SHARED PPI tokens.  This
# analysis runs during sub pre-registration, BEFORE the body is lowered — if we
# don't restore, the later _lower_expr sees `,` instead of `=>` and the fat
# comma's key auto-quote never fires (`bless { key => shift }` lowers `key` as a
# funcall — every OO constructor broke).  Snapshot + restore token content,
# exactly as _lower_expr does around its own native attempt.
#
# ANALYSIS-ONLY parse (PExpr `analysis_only`, Phase B1): embedded block bodies
# stay uncompiled, so this parse neither lowers through the `_v2_embed` hook
# nor emits v1 text.  The `local $SIG{__WARN__} = sub {}` that used to sit here
# silenced ONE line, PExpr's "Handle single node of unknown type" warn (`sub u
# { ... }` triggered it); that warn is gone since task #339, so the workaround
# left with its cause.
sub _with_analysis_parse {
  my ($self, $parts, $cb) = @_;
  my @parts = _strip_semi(@{ $parts // [] });
  return undef unless @parts;
  my @snap = map { [$_, $_->content] }
             map { $_->isa('PPI::Node') ? $_->tokens : $_ } @parts;
  my $out = eval {
    my $expr_o = Pl::PExpr->new(
      e             => \@parts,
      environment   => $self->environment,
      parser        => $self->fallback_parser,
      analysis_only => 1,
    );
    my ($id) = $expr_o->parse_expr_to_tree(\@parts);
    $cb->($expr_o, $id);
  };
  $_->[0]->set_content($_->[1]) for @snap;   # restore pristine tokens (cleanup mutates =>→,)
  return $out;
}

sub _scalar_rooted_root {
  my ($expr_o, $id) = @_;
  while (1) {
    my $node = $expr_o->get_a_node($id);
    my $kids = $expr_o->get_node_children($id);
    if ($expr_o->is_internal_node_type($node)) {
      my $t = $node->{type} // '';
      if ($t eq 'tree_val' && @$kids == 1) { $id = $kids->[0]; next }
      return 0;
    }
    return 1 if ref($node) eq 'PPI::Token::Operator' && @$kids
                && $SCALAR_ROOT_OP{ $node->content };
    return 1 if ref($node) && $node->isa('PPI::Token::Number');
    return 1 if ref($node) && $node->isa('PPI::Token::Quote');
    return 1 if ref($node) eq 'PPI::Token::Symbol' && !@$kids
                && $node->content =~ /^\$\w+$/;
    return 0;
  }
}

# ---------------------------------------------------------------- small helpers


# B-regime write freeze (docs/raw-numeric-verdict.md): a raw slot licensed by
# the USE-proof (coerce => 'num'/'str') stores every native write through the
# STRICT eager coercer — %pcl-to-number-strict / %pcl-to-string-strict die
# loudly on overload-capable refs and genuine dualvars instead of freezing
# them.  Uniform on every root write (a proven-arith RHS passes the check for
# one cheap typecheck at the rare write; uses stay unconditional raw reads).
# Plain unboxable entries (no coerce) pass through untouched.
sub _wrap_freeze {
  my ($vi_entry, $name, $form) = @_;
  if (my $c = $vi_entry->{coerce}) {
    $form = [$c eq 'num' ? '%pcl-to-number-strict' : '%pcl-to-string-strict',
             $form, "\"$name\""];
  }
  # S1 str-buffer slot: every plain write REPLACES the buffer with a fresh
  # adjustable fill-pointer string ((%pcl-str-append …) handles `.=`).
  $form = ['%pcl-str-buffer', $form] if $vi_entry->{strbuf};
  return $form;
}



# A `my` DECLARATION WITH A LOOP MODIFIER (#3375): `my $x = EXPR for LIST;`,
# `my ($a, $b) = EXPR while COND;`, `my @a = EXPR until COND;`.  Perl runs it
# as `for (LIST) { my $x = EXPR }` followed by a fresh `my $x;`: the
# declaration's pad entry is cleared at every iteration's scope exit, so EXPR
# (which still names the OUTER binding -- a `my` is visible only after its
# statement) never sees an earlier iteration's value, and after the loop the
# declared variable is a fresh undef / empty container (perl 5.40.3, every
# spelling, scratch/s522a/pr/m1*.pl; the behaviour since 5.10).  So the loop
# is lowered as exactly that BLOCK-form loop -- the ordinary foreach / while /
# until lowering, one mechanism, $_ aliasing and the while-readline defined
# test included -- re-parsed from the statement's own (post-rename) token
# text, line-aligned; the caller then lowers the declaration WITHOUT its init.
# A heredoc's body is not in its token's content, so that shape DIES (rule 12).
sub _decl_loop_modifier {
  my ($self, $stmt, $vi) = @_;
  my @ch = $stmt->children;
  pop @ch while @ch && ($ch[-1]->isa('PPI::Token::Whitespace')
    || ($ch[-1]->isa('PPI::Token::Structure') && $ch[-1]->content eq ';'));
  my ($mi) = grep { Pl::PExpr::Config::is_statement_modifier_word($ch[$_]) } 1 .. $#ch;
  die "Parser2 TODO: no loop modifier in: " . $stmt->content . "\n" unless defined $mi;
  die "Parser2 TODO: heredoc in a my-declaration with a loop modifier: "
    . $stmt->content . "\n" if $stmt->find_first('PPI::Token::HereDoc');
  my $mod  = $ch[$mi]->content;
  my $kw   = $mod eq 'while' || $mod eq 'until' ? $mod : 'foreach';
  my $decl = join '', map { $_->content } @ch[0 .. $mi - 1];
  my $cond = join '', map { $_->content } @ch[$mi + 1 .. $#ch];
  my $line = $stmt->line_number || 1;
  my $doc  = Pl::Parser::fragment_doc(("\n" x ($line - 1)) . "$kw ($cond) { $decl; }")
    or die "Parser2 TODO: my-declaration loop modifier did not re-parse: "
         . $stmt->content . "\n";
  my @st = grep { $_->isa('PPI::Statement') } $doc->schildren;
  die "Parser2 TODO: my-declaration loop modifier re-parsed as "
    . scalar(@st) . " statements: " . $stmt->content . "\n"
    unless @st == 1 && $st[0]->isa('PPI::Statement::Compound');
  return $self->_lower_block(\@st, $vi, undef);
}

# THE VALUE OF AN UNTAKEN `if`/`unless` STATEMENT MODIFIER IS THE CONDITION'S
# OWN VALUE, never undef (task #920, probed 5.40.3 across every spelling):
#
#     sub f { my $n = shift; return $n + 1 if $n > 0 }   f(-1) is ""  and DEFINED
#     sub g {                       5 if 0 }             is 0
#     sub h {                       5 unless 1 }         is 1 — the CONDITION,
#                                                        not its negation
#     sub i { my $n = shift; my $x = 5 if $n }           i(0) is 0
#
# so a sub that falls off the end through an untaken modifier returns a DEFINED
# false value, and `my @l = f(-1)` is ONE element, not none.
#
# It matters only where the statement's value IS the block's — tail position —
# and the transform is the ret-var one the BLOCK spelling `if (C) { … }` has
# always used, which is exactly why `sub m { if ($n>0) { return $n+1 } }` was
# already right while every modifier spelling that carried a `return`, a `my`
# or an `our` was not.
#
# $RET IS ALLOCATED BY THE CALLER so each site keeps its own lowering ORDER:
# the plain-expression tail lowers the CONDITION first, the `return` family
# lowers its EXPRESSION first (its `p-return` form is built before the modifier
# is applied).  The RULE lives here, once.
sub _modifier_ret_form {
  my ($mod, $ret, $condform, $bodyform) = @_;
  my $test = ['setf', $ret, $condform];
  $test = ['p-!', $test] if $mod eq 'unless';
  return ['let', ['list', ['list', $ret, 'nil']],
          ['p-if', $test, ['setf', $ret, $bodyform], 'nil'],
          $ret];
}

sub _apply_modifier {
  my ($form, $mod, $cond, $self, $stmt, $tail_ctx) = @_;
  return $form unless $mod;
  my $condform = $self->_lower_expr($cond, $stmt, undef, 1);
  # TAIL position: the statement's value is the block's, so an untaken
  # modifier must yield the CONDITION (see _modifier_ret_form).  Anywhere else
  # the value is discarded and the plain `p-if` is what it has always been —
  # which is why passing $tail_ctx is per-caller and not a blanket change.
  return _modifier_ret_form($mod,
                            '--pcl-if-ret--' . $self->{_if_ret_counter}++,
                            $condform, $form)
    if defined $tail_ctx && ($mod eq 'if' || $mod eq 'unless');
  return ['p-if', $condform, $form]          if $mod eq 'if';
  return ['p-if', ['p-!', $condform], $form] if $mod eq 'unless';
  die "Parser2 TODO: statement modifier '$mod'";   # unreachable (callers gate)
}

# `our $x` / `our @a` / `our (LIST)` [= INIT] → arrayref of runtime forms
# (possibly empty), or undef when the statement is not an `our` declaration.
# `our` names PACKAGE vars: no let — a defvar is hoisted to the section top
# (`_captured_decls`, read under the section's in-package), and the
# assignment lowers as a plain package-var assignment through the ordinary
# expression machinery (p-scalar-= / p-array-= / p-hash-= / p-list-=).
# NB: like v1, the `our` alias's lexical VISIBILITY is not modelled — the
# name simply resolves per-package (an `our $x` followed by `package Foo;
# print $x;` reads Foo::$x in both pipelines; Perl reads the alias).
sub _lower_our_decl {
  # $TAIL_CTX is the enclosing block's tail context, passed ONLY when this
  # declaration is the block's last statement (#721) — the assignment is then
  # the block's value and must answer the caller's context, not the scalar
  # default.  undef everywhere else, which keeps statement-position emission
  # byte-identical.
  my ($self, $stmt, $tail_ctx) = @_;
  my @k = _strip_semi($stmt->schildren);
  return undef unless @k >= 2
    && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'our';
  # `our \$T = \$::TODO;` (declared_refs) — the `\` belongs to the ASSIGNMENT,
  # not to the declaration: the statement declares the package cell for $T and
  # then aliases it, so the names are read past the cast and the cast stays in
  # the expression tail, where p-setf's \-cast place turns it into an alias.
  # Same DECLARE-then-lower-the-tail shape as `our $count++` (family F-B).
  my $ni = 1;
  $ni = 2 if @k > 2 && $k[1]->isa('PPI::Token::Cast') && $k[1]->content eq '\\';
  my @names;
  if ($k[$ni]->isa('PPI::Token::Symbol')) {
    @names = ($k[$ni]->content);
  } elsif ($k[$ni]->isa('PPI::Structure::List')) {
    @names = map  { $_->content }
             grep { $_->isa('PPI::Token::Symbol') } map { $_->tokens } $k[$ni];
  }
  # A trailing statement modifier belongs to the STATEMENT, not to the
  # declaration: perl declares the package cell unconditionally (it is a
  # compile-time act) and makes only the TAIL conditional — `our $ok++,
  # return if $depth == 2` (op/sub.t's [perl #122845] closure recursion)
  # increments and returns only at depth 2, but $ok exists either way.  The
  # whole run used to go to _lower_expr with the modifier still attached,
  # which PExpr answered with "Fell through. Missing case: []" — i.e. the
  # statement was DROPPED (#138 family, silent-wrong: the assignment simply
  # never happened), and the no-tail spelling `our $z if C;` died outright
  # on the $bad check below.  Split it with the same helper the `my` path
  # uses and re-apply it to the lowered tail.  The split is only accepted
  # PAST the declared names, so a word that merely looks like a modifier in
  # declarator position (`our sub if() {…}`, op/lexsub.t) still reaches the
  # $bad check unchanged.  while/until/for/foreach are left attached, so
  # they keep today's announced drop (task #380; zero occurrences in
  # perl-tests + perl's own t/ + lib) rather than gaining a half-modelled
  # loop here.
  my ($mod, $cond);
  {
    my ($head, $m, $c) = _split_modifier(\@k);
    if ($m && !_modifier_needs_fallback($m) && @$head > $ni) {
      ($mod, $cond) = ($m, $c);
      @k = @$head;
    }
  }
  # The tail may be ANY operator, not only an assignment: perl's
  # `our $Verbose ||= 0;` (Exporter.pm) declares the package cell and then
  # runs a compound assignment on it, and `our $count++;` (op/inccode.t's
  # tied FETCH, op/repeat.t) declares it and then evaluates `$count++` as an
  # ordinary expression.  Both are the same statement shape — DECLARE, then
  # lower `NAMES <tail>` through the expression machinery — and both are the
  # `our` twin of `my VAR <non-'=' tail>` (_lead_decl_with_expr_tail).  The
  # only thing that must be rejected here is a tail that is not an operator
  # at all (an unrecognised declaration shape), so ask that and nothing more.
  # NB the operator-vs-assignment distinction still matters to ONE consumer,
  # _tail_decl_convertible: in eval-tail position the value of `our $x = 1`
  # is the assignment's, of `our $x++` the post-increment's — both are simply
  # this function's last form, so it accepts both.
  my $bad = !@names
    || (grep { !/^[\$\@\%]\w+$/ } @names)
    || (@k > $ni + 1 && !$k[$ni + 1]->isa('PPI::Token::Operator'));
  die "Parser2 TODO: unsupported our declaration: " . $stmt->content if $bad;
  for my $n (@names) {
    # A defvar of a let-bound name would proclaim it special and poison the
    # lexical lets (see _forward_global_decls) — shadowing our/my → v1.
    die "Parser2 TODO: our '$n' shadows a my-lexical\n"
      if $self->{_let_bound_vars}{$n};
    # Inside a nested-`package X;` region (D1/E1.5) the declared cell belongs
    # to X, but this defvar is read in the SECTION's package — qualify it, and
    # register the our-variable so the fallback expression path qualifies
    # unqualified USES identically (v1's mechanism: ExprToCL "Qualify `our`
    # variables", keyed on the Environment's current package, which pops back
    # at the block end).  Segment-level `our` stays bare — the section's
    # in-package already reads it into the right package — so emission
    # everywhere else is byte-identical.
    my $cur = $self->environment->current_package // 'main';
    my $prefix = '';
    if ($cur ne ($self->cur_pkg // 'main')) {
      $self->environment->add_our_variable($cur, $n);
      $prefix = cl_pkg($cur) . '::';
    }
    push @{ $self->{_captured_decls} },
      _decl_cell($prefix . cl_sym($n), _fresh_container($n));
  }
  # Declaration only.  With a modifier (`our $z if C;`) the condition still
  # RUNS — perl evaluates it at runtime for its side effects, exactly as the
  # `my` path's @declmod_eval does — it just has nothing to guard.
  return [ $mod ? ($self->_lower_expr($cond, $stmt, ':void')) : () ]
    if @k == $ni + 1;
  # `NAMES = RHS` minus the `our` keyword is a plain (list) assignment.
  # NOTE (D20 reverted, D23): a single-scalar init MUST go through p-scalar-=
  # (box-set invalidates the box's sv/nv caches), NOT `(setf (p-box-value …))`.
  # The raw setf bypasses cache invalidation, so a value a BEGIN block set at
  # compile time was still read back from the stale string cache
  # (begin-end-01 t13/14: `our $c = "default"; BEGIN { $c = "x" }` printed "x";
  # real perl prints "default" — the runtime our-init runs in source order and
  # clobbers the BEGIN value).  v1 emits the raw setf and has this stale-cache
  # divergence; v2 deliberately matches perl here, not v1.
  my $form = $self->_lower_expr([@k[1 .. $#k]], $stmt,
                                (defined $tail_ctx ? 'inherit' : undef));
  $form = _apply_modifier($form, $mod, $cond, $self, $stmt, $tail_ctx) if $mod;
  $form = ($self->_restore_caller_wa($tail_ctx, $form))[0] if defined $tail_ctx;
  return [ $form ];
}

# (Pl::Stmt::multi_decl -- moved there with its notes, s533a)

# ── THE ONE DECLARATION PRINTER (task #1035, step 0) ──────────────────────────
# Every perl `my` NAME that binds a fresh CL variable is spelled HERE, and only
# here.  Before s466 the `(let ((NAME INIT)) …)` node was built at sixteen
# separate sites of this file, which is the rule-11 shape that made a binding's
# CLASS invisible in the IR: each site knew which initform it chose — a box, a
# raw numeric slot, a str-buffer, a fresh container, a copy — and none of them
# said so.  Step 0 (s466) routes every site through `_decl_entry`/`_decl_let`
# and emits today's spelling byte for byte; step 1 flips `_decl_let` to the
# class-carrying `p-let` — `(p-let ((NAME CLASS INIT …facts)) body)`, the USER
# design of 2026-09-03 (task #1035; docs/ir-spec.md §2.2 when it lands).
#
# The CLASS set is CLOSED (rule 12: an unknown class dies at the printer):
#   :box         a p-box cell — the general scalar `(make-p-box …)`, including
#                the self-referential `(p-box-init …)` shape
#   :scalar      a raw UNBOXED slot holding the scalar VALUE itself (the plain
#                `unboxable` verdict: never aliased, no fixed value family)
#   :num         a raw numeric slot (the B-regime `coerce => 'num'` verdict)
#   :str         a raw simple-string slot (`coerce => 'str'`)
#   :str-buffer  an adjustable fill-pointer string (the S1 `strbuf` verdict)
#   :array       a fresh or copied perl array
#   :hash        a fresh or copied perl hash
# THE RENAME MANIFEST (task #1035, step 2; docs/ir-spec.md 2b.2a + 2b.3).
# A `my` the compiler RENAMED reaches emission as an ordinary variable with an
# unusual name, and the only way back to the perl source was to strip the
# `__family__N` suffix by hand -- a consumer parsing names, which is exactly
# the shape rule 11 forbids.  The compiler KNOWS what it renamed and why, so it
# records the pair AT THE MINT SITE and the declaration printer reads it back.
#
# The REASON set is CLOSED (rule 12): a family that mints a name without saying
# why dies here rather than emitting an unexplained one.  Each is one of the
# ir-spec 2b.3 families:
#   :spanning          a file lexical used from a LATER package segment
#                      (_rename_spanning_lexicals, `$x__file__N`)
#   :captured          a file lexical a NAMED sub or scheduled block closes
#                      over, promoted to a package cell (_promote_captured,
#                      `$x__file__N`)
#   :state-cell        a `state` variable promoted to a per-sub package cell
#                      (_rename_state_vars / _state_rewrite_routes,
#                      `$x__state__N`)
#   :exception-global  a `my` of an EXCEPTION-SET name ($a/$b/$_/...), which CL
#                      cannot lexically bind while the symbol is proclaimed
#                      special (_rename_exception_mys, `$a__excl__N`)
#   :qualified-global  a `my` of a name the file ALSO spells package-qualified
#                      (`$Foo::x`, `$main::a[0]`, `$#Foo::a`, interpolated too):
#                      in package Foo `$x` and `Foo::$x` are ONE CL symbol, so
#                      the lexical's `let` would shadow the qualified read (task
#                      #3080; the same pass, the same `$x__excl__N` spelling)
#   :seam-shadow       a `my` inside a block that lowers through the v1
#                      expression seam while an outer lexical of the same name
#                      is live (_gate_seam_my_shadow, `$x__shadow__N`)
#   :reread-shadow     an expression-embedded `my` whose own statement mentions
#                      the name again (the OUTER variable), so its let cannot
#                      be the name (_rename_rereading_embedded_mys, #4642,
#                      `$x__shadow__N`)
my %RENAME_WHY = map { $_ => 1 }
  qw(:spanning :captured :state-cell :exception-global :qualified-global
     :seam-shadow :reread-shadow);

# original perl spelling + reason, keyed by the NEW name.  File-scoped and
# reset per parse: one Pl::Parser2 object parses one source, `parse` is not
# re-entrant (the v1 seam it calls never parses a file), and every mint site
# is inside that one call.
my %RENAME_MANIFEST;

sub _reset_rename_manifest { %RENAME_MANIFEST = () }

# A NAME CAN BE RENAMED TWICE, and the second link must not overwrite the
# first's answer to "what did the programmer call this".  perl-tests/aassign.t
# is the shape: `my $a` becomes `$a__excl__6` because `$a` is exception-set,
# and then `$a__excl__6__file__2` because a named sub captures it.  Recording
# the second link alone made `:perl` name `"$a__excl__6"` -- a spelling that is
# nowhere in the perl program, which is worse than saying nothing.  So the
# chain is FOLLOWED: `:perl` is the source spelling at its root, and `:why`
# records every reason in the order they applied, because "why is this not
# called $a" has two answers here and dropping either is a lie.
sub _reg_rename {
  my ($old, $new, $why) = @_;
  die "PCL: internal -- unknown rename reason '$why' ($old -> $new); the set is: "
    . join(' ', sort keys %RENAME_WHY) . "\n"
    unless $RENAME_WHY{$why};
  my $src  = $old;
  my @whys = ($why);
  if (my $prev = $RENAME_MANIFEST{$old}) {
    $src  = $prev->[0];
    @whys = ((ref $prev->[1] ? @{ $prev->[1] } : $prev->[1]), $why);
    # The intermediate spelling is SUPERSEDED: the second rename rewrote every
    # token the first one wrote, so no declaration will carry that name.  The
    # entry is MARKED rather than deleted -- if a rewrite ever left a use
    # behind, that name still deserves its own (correct) facts, and the mark is
    # what lets an audit tell "nothing declares this" from "a hole".
    $RENAME_MANIFEST{$old}[2] = 1;
  }
  $RENAME_MANIFEST{$new} = [$src, (@whys > 1 ? \@whys : $whys[0])];
  return $new;
}

my %DECL_CLASS = map { $_ => 1 } qw(:box :scalar :num :str :str-buffer :array :hash);

# One `(NAME CLASS INIT)` binding entry.  $name is the perl spelling; cl_sym is
# applied here (every site used to apply it itself).
#
# PCL_IR_PLAIN=1 prints the pre-s466 spelling — `(let ((NAME INIT)) …)` with no
# class — and exists for ONE purpose: to prove that a step-1 tree differs from
# its step-0 base by EXACTLY the declaration syntax (`PCL_IR_PLAIN=1
# tools/corpus-diff.pl <step-0-sha>` must read IDENTICAL while the plain run
# differs in every file).  It is a verification switch, not an optimization:
# it is not in Pl/Passes.pm's registry and changes no runtime behaviour.
sub _decl_entry {
  my ($name, $class, $init, $vi) = @_;
  die "PCL: internal — unknown declaration class '$class' for $name"
    unless $DECL_CLASS{$class};
  return ['list', cl_sym($name), $init] if Pl::CLForm::ir_plain();
  return ['list', cl_sym($name), $class, $init, _decl_facts($name, $vi)];
}

# The FACTS tail of one entry: `:perl "$x" :why :FAMILY` for a renamed name
# (from the manifest above -- the compiler's own record, never the suffix text)
# and `:captured t` when a nested anonymous sub closes over the name.  A fact
# the compiler does not know is OMITTED, never defaulted: `:captured` is absent
# both when the name is provably not captured and when no VarAnnotator verdict
# reached this site, and a consumer must read the absence as "not stated".
# $vi is the whole per-region verdict hash (the one `_slot_class` reads an entry
# of), so a call site passes what it already has and the per-name lookup lives
# in ONE place.
sub _decl_facts {
  my ($name, $vi) = @_;
  my @f;
  if (my $r = $RENAME_MANIFEST{$name}) {
    # `:why` is ONE keyword for a single rename and a LIST for a chained one
    # (the reasons in the order they applied, outermost last) -- self-describing
    # shapes, so a consumer that wants a single value takes the last.
    my $why = ref $r->[1] ? '(' . join(' ', @{ $r->[1] }) . ')' : $r->[1];
    push @f, ':perl', Pl::ExprToCL::cl_string_datum($r->[0]), ':why', $why;
  }
  push @f, ':captured', 't' if $vi && $vi->{$name} && $vi->{$name}{captured};
  return @f;
}

# The entry for a plain `my $x` / `my @a` / `my %h`: the fresh container of
# the name's sigil, and the class that container IS.
sub _decl_fresh {
  my ($name, $vi) = @_;
  return _decl_entry($name, _sigil_class($name), _fresh_container($name), $vi);
}

# THE CELL DECLARATION and its facts (task #1035 step 2, review fix s469bg).
# A PROMOTED lexical does not bind a `let` -- it publishes a package CELL -- so
# the two `__file__` families (`:captured`, `:spanning`) and the `state` cells
# would reach emission with nothing but the mangled name, and a consumer would
# be back to parsing `__file__0` off the symbol: exactly the rule-11 shape this
# step exists to remove.  The facts come from the SAME `_decl_facts` the `p-let`
# entry and the `p-raw-params` entry read, so the three spellings cannot
# disagree about what a rename was.
#
# EXCEPTION-SET names keep plain CL `defvar`, whose lambda list is
# (name &optional value doc) -- a facts tail there would be read as a docstring
# plus junk.  They are never renamed anyway (a rename's whole point is to leave
# the partition), so the guard is belt, not a case.
#
# $perl_name is the manifest key when the CL spelling differs (a non-ASCII name
# is pipe-quoted, #418); `cl_sym` is the identity on ASCII, so almost every
# caller passes one name and means both.  The SPELLING is cl_sym's here, for a
# caller that passes the perl name of an unqualified cell (the promoted file
# lexicals: a bare non-ASCII `$é` reads as another symbol under :invert than
# the `|$é|` every read and write of it is, #5514); a name already spelled, or
# carrying its own package half, is the caller's spelling and stays.
# THE CELL DECLARATIONS of a promoted `my` (every lowering branch of one: the
# single scalar, the single container, the multi-name list), pushed to the
# section head.  #2644: a 'unit' cell (_fresh_cell_kind) WITHOUT an
# initialiser is followed there by a bodiless `p-my-cell` -- the unit's LOAD
# creates the variable, before the unit's BEGIN blocks run in source order, as
# perl's compile creates the pad; an initialiser stores at the run position
# already.
sub _push_promoted_cells {
  my ($self, $names, $has_init) = @_;
  for my $n (@$names) {
    push @{ $self->{_captured_decls} }, _promoted_decl_cell($n);
    next if $has_init || ($self->{_fresh_cell}{$n} // '') ne 'unit';
    push @{ $self->{_captured_decls} },
      Pl::CLForm::to_string(['p-my-cell', ['list', ['list', cl_sym($n), _fresh_container($n)]]], 0);
  }
  return;
}

# THE ONE cell declaration of a promoted `my` (three publishing sites:
# _push_promoted_cells, _emb_promoted_cells, the multi-declarator's own arm).
# A promoted lexical is a package CELL but no glob perl makes, so it says
# `:lexical t` -- the identity promotion (`p-defcell $x`, no rename, hence no
# `:why`) included: `my $n = 0; sub inc { $n++ }` lists no `n` in `keys
# %main::` (#3695; ir-spec 2b.2a).
sub _promoted_decl_cell {
  my ($n) = @_;
  return _decl_cell($n, _fresh_container($n), undef, ':lexical', 't');
}

# #2644: the run position of a promoted declaration whose cell the promoter
# marked 'block' (_fresh_cell_kind): BODY -- the declaration's own assignment
# and the rest of its block -- inside ONE `p-my-cell` that installs a fresh
# container in each such cell for this execution.  With an initialiser too:
# without the fresh cell a recursion's inner execution overwrites the outer
# one's variable.  No 'block' cell: BODY unchanged.
sub _fresh_cell_wrap {
  my ($self, $names, @body) = @_;
  my @fresh = $self->_fresh_block_cells($names);
  return @body if !@fresh;
  return (['p-my-cell', ['list', map { ['list', cl_sym($_), _fresh_container($_)] } @fresh],
           @body]);
}
sub _fresh_block_cells {
  my ($self, $names) = @_;
  return grep { ($self->{_fresh_cell}{$_} // '') eq 'block' } @$names;
}

# The rest of the block as the LAST of _fresh_cell_wrap's BODY: lowered inside
# the `p-my-cell`, or -- no 'block' cell, nothing is wrapped -- $BLK_REST.
sub _rest_in_cells {
  no warnings q{recursion};   # an arm of _lower_block_1: it recurses through _lower_block
  my ($self, $names, $rest, $vi, $tail_ctx) = @_;
  return $BLK_REST if !$self->_fresh_block_cells($names);
  return $self->_lower_block(_rest_list($rest), $vi, $tail_ctx);
}

sub _decl_cell {
  my ($cl_name, $init, $perl_name, @extra) = @_;
  my $key = $perl_name // $cl_name;
  $cl_name = cl_sym($cl_name) if $cl_name !~ /::/;
  my $form = global_decl_form($cl_name, $init);
  return $form if Pl::CLForm::ir_plain();
  return $form if Pl::GlobalPartition::is_exception_global($cl_name);
  # @extra: facts only the CALLER knows -- `:lexical t` (#3695), from the
  # forward declarations' binder question and for a `state` init flag.  A
  # RENAMED cell says it already: p-defcell reads `:why` as the same mark, so
  # `:lexical t` is printed only where no `:why` is (ir-spec 2b.2a).
  my @own = _decl_facts($key);
  if (grep { $_ eq ':why' } @own) {
    my %x = @extra; delete $x{':lexical'}; @extra = %x;
  }
  my @f = (@own, @extra);
  return $form unless @f;
  $form =~ s/\)\z/ @f)/;
  return $form;
}

# A versioned `package Foo 1.5;`: the $VERSION cell and its assignment, as the
# lines that go at the HEAD of the section's compile phase.  perl sets $VERSION
# as it COMPILES the `package NAME VERSION` statement, i.e. before any sub,
# `use` or BEGIN of the section: `package Foo 1.5; BEGIN { print $Foo::VERSION }`
# prints 1.5 (probed s437).  It used to ride at the end of the compile phase
# (s436) and, before the phase model, at the front of the run phase (v1's
# _emit_package_version) — both read undef from a BEGIN in the same section.
# Guard: Pl/t/decl-ordering-02.t.
#
# ONE reading, TWO assemblers (task #1587): file mode emits these into the
# section body, eval mode into the eval's head — the same phase position in
# each, and a second copy of the rule would be a second chance to disagree
# about the phase, which is the one thing s437 had to fix.
#
# `versions` is the eval collapse's: it folds a `package X VERSION;` /
# `package X VERSION { … }` into a region segment whose own package is the
# eval's ROOT, so the cell must be spelled for X, not for the section -- and
# #6306's region holds every versioned switch of the text, each spelled for
# its own package, all at the head (perl sets each as its statement compiles;
# a BEGIN placed BEFORE a later `package Y VERSION;` that reads $Y::VERSION
# sees it early -- not measured anywhere).
sub _pkg_version_forms {
  my ($self, $sec, $pkg) = @_;
  my @v = $sec->{versions} ? map { [ $_->[0], $_->[1] ] } @{ $sec->{versions} }
        : defined $sec->{version} ? ([ $sec->{version}, $pkg ])
        : ();
  my @out;
  for my $v (@v) {
    my ($version, $vpkg) = @$v;
    (my $prefix = $self->fallback_parser->_cl_pkg_designator($vpkg)) =~ s/^://;
    my $sym    = "$prefix\::\$VERSION";
    my $ver_cl = ($version =~ /^\d+(?:\.\d+)?$/) ? $version : "\"$version\"";
    push @out, "(eval-when (:compile-toplevel :load-toplevel :execute)",
               "  " . _decl_cell($sym, '(make-p-box nil)') . ")",
               "(p-scalar-= $sym $ver_cl)", '';
  }
  return @out;
}

# The version records [VERSION, PACKAGE, STATEMENT] of the segments' versioned
# `package NAME VERSION` statements, in source order -- what a collapsed eval
# region carries as `versions` (#1587; every one of them for #6306's region).
sub _seg_versions {
  return map { [ $_->{version}, $_->{pkg}, $_->{pkg_stmt} ] }
         grep { defined $_->{version} && $_->{pkg_stmt} } @_;
}

# One `p-raw-params` entry `(NAME CLASS . FACTS)` (task #1035, step 3).  A parameter of
# the signature fast path IS a declaration -- the sub's own binding of the
# caller's value -- so it carries the same class a `my` of the same verdict
# carries, from the SAME `_slot_class`: ONE source for the class, or the two
# spellings drift.  PCL_IR_PLAIN prints the bare name the form had before.
sub _param_entry {
  my ($name, $vi) = @_;
  return cl_sym($name) if Pl::CLForm::ir_plain();
  return ['list', cl_sym($name), _slot_class($vi->{$name} // {}),
          _decl_facts($name, $vi)];
}

# The class of the container a sigil declares.
sub _sigil_class {
  my ($sigil) = _sigil_of($_[0]);
  return $sigil eq '@' ? ':array' : $sigil eq '%' ? ':hash' : ':box';
}

# The class of an UNBOXED scalar slot, from its VarAnnotator verdict entry —
# the same keys `_wrap_freeze` reads to build the slot's initform.
sub _slot_class {
  my ($vi_entry) = @_;
  return ':str-buffer' if $vi_entry->{strbuf};
  my $c = $vi_entry->{coerce} // '';
  return $c eq 'num' ? ':num' : $c eq 'str' ? ':str' : ':scalar';
}

# The binding FORM around the entries: `(p-let (ENTRIES…) BODY…)` — the
# runtime macro expands to exactly the `let` this printed before s466, so the
# class is free at run time (cl/pcl-runtime.lisp `p-let`; ir-spec §2b.2a).
sub _decl_let {
  my ($entries, @body) = @_;
  return [(Pl::CLForm::ir_plain() ? 'let' : 'p-let'), ['list', @$entries], @body];
}

# A name's SIGIL.  The name may arrive in its CL spelling — pipe-quoted when
# it carries a non-ASCII character (#418) — so look past the quote, or every
# such container is initialised (and classed) as a scalar box.
sub _sigil_of {
  my ($var) = @_;
  $var = Pl::CLForm::cl_unquote($var) if $var =~ /\A\|.*\|\z/s;
  return substr($var, 0, 1);
}

sub _fresh_container {
  my ($var) = @_;
  my $sigil = _sigil_of($var);
  return '(make-array 0 :adjustable t :fill-pointer 0)' if $sigil eq '@';
  return "(make-hash-table :test 'equal)"               if $sigil eq '%';
  return '(make-p-box nil)';
}

# Textual "does this code read NAME" scan.  For a SCALAR the match must not
# fire on `$name[…]` / `$name{…}` — those are elements of @name/%name, not
# the scalar.  The list-decl self-ref path binds a flagged name to
# `(p-box-init $name)` — a direct READ of the outer variable — so a false
# positive there is not the harmless single-scalar kind: with no outer
# scalar in existence it emits an unbound package-var read (measured:
# Text::Balanced's `my ($class, $func) = ($class[$i], $func[$i]);` crashed
# `|Text::Balanced|::$class is unbound` the moment v2 lowered the module).
sub _reads_name_rx {
  my ($n) = @_;
  return substr($n, 0, 1) eq '$' ? qr/\Q$n\E\b(?![\[\{])/ : qr/\Q$n\E\b/;
}

# Whole-statement fallback: run one statement through the ORIGINAL parser's
# _process_element into a scratch section, then split the buckets — preamble/
# declarations/definitions lines are hoisted to the file top (they carry
# defvar/defconstant/eval-when forms that need top-level-ness), runtime lines
# embed at the statement's position as a raw form.  This is the statement-level
# twin of the _lower_expr fallback seam.
#
# Statements whose v1 lowering opens a scope spanning to block end (`local`,
# `delete local` — counted in _local_let_depth) leave the runtime text with
# open parens; _fallback_stmt_capture reports that surplus so _lower_block can
# nest the block remainder inside (raw_wrap).  _fallback_stmt itself is for
# self-contained statements only and treats a surplus as an unsupported shape.
# A `my` INSIDE a fallback expression/statement that re-declares a name
# already live in v2's scope must NOT reach the seam under that name: v1's
# seam machinery consults _let_bound_vars (which v2 pre-populated with the
# outer name), so the inner `my $x` emits a plain (p-my-= $x …) ASSIGNMENT
# instead of a fresh binding — the "shadow" writes through the OUTER lexical.
# Observed: `my $x = "outer"; my @r = map { my $x = $_ * 2; $x } (1,2,3);`
# left $x == 6; same for `do { my $x = …; }` and anon-sub bodies.
# W8.5: RENAME the shadow to a fresh `$x__shadow__N` within its Block (its
# whole Perl scope) when safe.  When a declaration cannot be renamed safely
# (a re-shadow, a `${x}` code brace -- see _shadow_rename_blocker -- or a
# `state`) NOTHING is renamed and the refusal is returned: the caller drops
# the STATEMENT (_seam_shadow_drop: announced, a perl-shaped run-time die at
# the site), never the whole file (#6643, s552b).  undef = every shadow
# renamed.  A same-level `my` in a fallback statement stays untouched: that
# is the sanctioned seam contract (v2 registered the name; v1 assigns into
# the existing binding).
sub _gate_seam_my_shadow {
  my ($self, @parts) = @_;
  my $live = $self->{_live_lex};
  return undef unless $live && %$live;
  my @rename;
  for my $part (@parts) {
    next unless ref $part && $part->isa('PPI::Node');
    # nested => 1 and the triple's own $block: a `my` directly under a
    # NON-block $part has no block and is skipped — that is the sanctioned
    # same-level seam contract; the fallback root itself counts as a Block.
    for my $d (_decl_syms_under($part, nested => 1)) {
      my ($w, $s, $block) = @$d;
      next unless $block;
      next unless $live->{$s->content};
      # `state` has per-instance semantics driven by state_var_renames —
      # renaming the token would bypass that machinery; always gate.  An
      # array or hash takes the container blocker, the split the exception
      # rename makes (#6643, s552b: `my @a` in an anonymous sub or a map
      # block under a live `@a` was refused "non-scalar"); _rename_binding
      # renames one binding's uses whatever the sigil.
      my $why = $w->content eq 'state' ? 'state'
              : $s->content =~ /^\$/
                ? $self->_shadow_rename_blocker($block, $s, 'eval_ok')
                : $self->_state_container_blocker($block, $s, 'eval_ok');
      return "a `my` of the live lexical " . $s->content
           . " inside a block lowered through the seam cannot be renamed ($why)" if $why;
      push @rename, $s;
    }
  }
  for my $s (@rename) {
    $self->_rename_binding($s,
      _reg_rename($s->content,
                  $s->content . q(__shadow__) . $self->{_shadow_rename_counter}++,
                  q(:seam-shadow)));
  }
  return undef;
}

# The statement a seam-shadow refusal drops (_gate_seam_my_shadow): announced
# once, and a perl-shaped, trappable run-time die at the site in its place
# (Pl::Parser::_dropped_statement_cl) -- the rest of the file compiles.
sub _seam_shadow_drop {
  my ($self, $parts, $stmt, $why) = @_;
  my $fb = $self->fallback_parser;
  my $key = refaddr(ref $stmt ? $stmt : $parts->[0]);
  $fb->_announce_dropped_statement($parts, $stmt, $why)
    if !$self->{_drop_announced}{$key}++;
  return raw($fb->_dropped_statement_cl($parts, $stmt, $why));
}

sub _fallback_stmt {
  my ($self, $stmt, %opt) = @_;
  if (my $why = $self->_gate_seam_my_shadow($stmt)) {
    return $self->_seam_shadow_drop([$stmt], $stmt, $why);
  }
  my ($text, $opens) = $self->_fallback_stmt_capture($stmt, %opt);
  die "Parser2 TODO: statement fallback left $opens open scope(s): " . $stmt->content
    if $opens;
  return () unless defined $text;
  # A COMMENT-ONLY raw — pragma markers like ";; use integer (pragma)" /
  # ";; no strict (no-op)" — carries no code; the pragma's compile-side
  # effect happened during the capture above.  Drop it entirely: the
  # comment is v1 cosmetics, and a comment-tail raw is embed-unsafe, so
  # these markers declined 27 embedded blocks on the corpus (s308b).
  {
    (my $code = $text) =~ s/^\s*;;[^\n]*$//mg;
    return () if $code !~ /\S/;
  }
  return raw($text);
}

# (Pl::Stmt::is_local_stmt -- moved there with its notes, s533a)

# ---------------------------------------------------------------------------
# THE `local` STATEMENT, STRUCTURED (s533c; parser program step 1d / C2 kind 1,
# task #3694; design docs/codegen-review-s526.md §12 row C2).
#
# A `local` scopes to the end of the enclosing block, so its lowering is a
# list of OPEN forms -- each a complete runtime call (`p-local-cell`,
# `p-local-hash-elem`, a `let` of temporaries, …) whose &body is everything
# after it -- plus INNER forms that run first inside the innermost open (the
# list assignment, a comma tail).  _local_plan builds that list from the
# statement's Pl::Stmt record (`local_shape`'s sub-kind lk); _local_nest
# puts the lowered block remainder inside.  The forms are the ones v1's text
# machinery (Pl::Parser's _process_local_declaration, deleted with this)
# printed, built as trees: same heads, same argument order, the same
# temporaries in the same order (the counter is the seam parser's, which
# its other users -- `my (…) = delete local` -- still share).  What still
# goes through the v1 seam is named: record lk `seam` and the plans that
# return undef below.  docs/ir-spec.md "local" is the semantics.
sub _lower_local {
  my ($self, $stmt, $rest, $vi, $tail_ctx, $rec) = @_;
  $rec //= Pl::Stmt::classify($stmt);
  # The plan is told when the statement ENDS a valued block (nothing but
  # empty statements after it): a MODIFIED `local` then has a value in both
  # arms (#5334, _local_valued_cond); everywhere else its emission is fixed.
  local $self->{_local_valued} = (defined $tail_ctx
    && !grep { !(ref $_ && $_->isa('PPI::Statement::Null')) } @$rest) ? 1 : 0;
  my $plan = $self->_local_plan($stmt, $rec);
  if (!$plan) {
    my ($text, $opens) = $self->_fallback_stmt_capture($stmt);
    my @rest_forms = $self->_lower_block($rest, $vi, $tail_ctx);
    return ((defined $text ? (raw($text)) : ()), @rest_forms) unless $opens;
    return raw_wrap($text, $opens, @rest_forms);
  }
  $self->_seam_note_local($stmt, $rec) if _seam_census();
  my @rest_forms = $self->_lower_block($rest, $vi, $tail_ctx);
  my $valued = !@rest_forms && defined $tail_ctx;
  if ($rec->{tail}) {
    # `local TERM, TAIL` (#5005, Pl::Stmt::local_shape): TAIL runs inside the
    # new scope, after the localization.  As a valued block's last statement
    # the value is the comma operator's, by the block's context: in LIST
    # context `TERM, TAIL` (TERM = the localized target, its initializer
    # already run -- `my @r = do { local $/, <$fh> }` is (undef, TEXT)), in
    # scalar (and void) context TAIL in SCALAR context (`my $s = do { local
    # $/, <$fh> }` is the whole file).  The two are lowered apart, not as one inherit
    # comma list: that lowering reads its last element in LIST context in
    # both branches (#5125).
    my @tail = @{ $rec->{tail} };
    my $form;
    if ($valued) {
      my @head = @{ $rec->{parts} }[1 .. $#{ $rec->{parts} }];
      my ($eq) = grep { ref($head[$_]) eq 'PPI::Token::Operator' && $head[$_]->content eq '=' } 0 .. $#head;
      splice(@head, $eq) if defined $eq;
      # A SUB's tail under the body's :void regime reads the CALLER's
      # context, as every implicit-return leaf does (_restore_caller_wa).
      ($form) = $self->_restore_caller_wa($tail_ctx,
               ['if', ['eq', '*wantarray*', 't'],
                $self->_lower_expr([@head, $rec->{tail_op}, @tail], $stmt, 1),
                $self->_lower_expr(\@tail, $stmt)]);
    } else {
      $form = $self->_lower_expr(\@tail, $stmt);
    }
    push @{ $plan->{inner} }, $form;
  } elsif ($valued && defined $plan->{value}) {
    # The LAST statement of a block whose value is used: its value is the
    # localized target's (perl: `sub f { local $x = 5 }` returns 5; task #4443).
    # A value by context (_local_ctx_value) reads a SUB's caller context under
    # the body's :void regime, as every implicit-return leaf does.
    my $v = $plan->{value};
    ($v) = $self->_restore_caller_wa($tail_ctx, $v) if _is_local_ctx_value($v);
    # under an if / unless modifier: the target's value when the condition
    # held, the condition's own value when it did not (#5334)
    $v = ['if', @{ $plan->{value_if} }[0], $v, $plan->{value_if}[1]] if $plan->{value_if};
    push @rest_forms, $v;
  }
  return _local_nest($plan, \@rest_forms);
}

# THE v1 BRIDGE: a `local` statement inside a block the v1 statement layer
# still compiles itself -- a BEGIN / END / CHECK / INIT body
# (`_process_scheduled_block`), a declined embedded block -- is lowered by the
# SAME plan and handed back as v1 TEXT: each open printed without its closing
# paren (v1 closes it at the block's end, counted in its _local_let_depth),
# then the inner forms.  Returns (\@lines, $opens).  The expressions take no
# facts (_lower_expr_plain: v1's expression entry never had them).  Rule 12:
# a statement the plan does not lower here DIES naming itself.
sub local_stmt_text_for_v1 {
  my ($self, $stmt) = @_;
  my $rec = Pl::Stmt::classify($stmt);
  local $self->{_lower_expr_plain} = 1;
  my $plan = ($rec->{kind} eq 'local') ? $self->_local_plan($stmt, $rec) : undef;
  $self->{_seam_local}{"v1-bridge:$rec->{lk}"}++ if _seam_census();
  die "PCL internal: no structured lowering for this `local` statement in a v1-compiled block: "
    . $stmt->content . "\n" unless $plan;
  my @lines = map { my $t = Pl::CLForm::to_flat($_); $t =~ s/\)\z// or die
                      "PCL internal: a `local` open is not a list form: $t\n"; $t }
              @{ $plan->{opens} };
  push @lines, map { Pl::CLForm::to_flat($_) } @{ $plan->{inner} };
  # `local TERM, TAIL` (#5005): the tail runs inside the new scope here too.
  push @lines, Pl::CLForm::to_flat($self->_lower_expr($rec->{tail}, $stmt)) if $rec->{tail};
  return (\@lines, scalar @{ $plan->{opens} });
}

# The plan's opens, innermost last, each wrapping the next; the inner forms
# and then the block remainder are the innermost body.
sub _local_nest {
  my ($plan, $rest) = @_;
  my @body = (@{ $plan->{inner} }, @$rest);
  @body = ([@$_, @body]) for reverse @{ $plan->{opens} };
  return @body;
}

my %LOCAL_PLAN = (
  delete  => '_local_plan_delete',  glob   => '_local_plan_glob',
  arylen  => '_local_plan_arylen',  elem   => '_local_plan_elem',
  globdyn => '_local_plan_globdyn', deref  => '_local_plan_deref',
  items   => '_local_plan_items',
  seam    => undef,                 # `my (…) = delete local …` + the odd delete
  loopmod => '_local_plan_loopmod',
);

# { opens => [FORM…], inner => [FORM…] }, or undef = this statement stays on
# the v1 seam (by its record kind, never by default).  Rule 12: a kind with
# no entry DIES.
sub _local_plan {
  my ($self, $stmt, $rec) = @_;
  my $lk = $rec->{lk} // '';
  die "Parser2: no `local` lowering for statement kind '$lk': " . $stmt->content . "\n"
    unless exists $LOCAL_PLAN{$lk};
  my $m = $LOCAL_PLAN{$lk} or return undef;
  return $self->$m($stmt, $rec);
}

# A statement the structured lowering also drops: the announced, perl-shaped
# drop form (v1's _drop_this_statement printed the same; deleted s533c).
sub _local_drop {
  my ($self, $parts, $stmt, $reason) = @_;
  my $p = $self->fallback_parser;
  $p->_announce_dropped_statement($parts, $stmt, $reason);
  return { opens => [], inner => [raw($p->_dropped_statement_cl($parts, $stmt, $reason))] };
}

# A temporary of the `local` lowering: pcl-local-KIND-N / pcl-del-N, numbered
# by the seam parser's counter (one sequence for every `local` site).
sub _local_tmp {
  my ($self, $prefix) = @_;
  my $p = $self->fallback_parser;
  $p->{_local_counter} //= 0;
  return $prefix . $p->{_local_counter}++;
}

sub _local_list_ctx { return ['let', ['list', ['list', '*wantarray*', 't']], $_[0]] }
sub _local_let1     { return ['let', ['list', ['list', $_[0], $_[1]]]] }

# One localizer, conditional or not: under an if/unless modifier it goes
# inside p-local-maybe, which saves and restores only when the test holds
# (task #541: perl does not run the statement at all when it is false).
sub _local_open {
  my ($localizer, $test) = @_;
  return defined $test ? ['p-local-maybe', $test, $localizer] : $localizer;
}

# The CL boolean of the trailing if/unless modifier (one reading, rule 11).
sub _local_cond_form {
  my ($self, $mod, $cond, $stmt) = @_;
  my $t = ['p-true-p', $self->_lower_expr($cond, $stmt)];
  return $mod eq 'unless' ? ['not', $t] : $t;
}

# A variable's storage name, as v1's _transform_pkg_var spells it.
sub _local_var_cl { return $_[0]->fallback_parser->_transform_pkg_var($_[1]) }

# The sigil of a storage name (`Pkg::@x` carries it after the `::`).
sub _local_sigil {
  my ($cl) = @_;
  return ($cl =~ /::([%\@\$])/) ? $1 : substr($cl, 0, 1);
}

sub _local_is_stash { my ($cl) = @_; return (!ref($cl) && $cl =~ /^\(p-stash /) ? 1 : 0 }

# The container a named element target lives in: a foreign-qualified runtime
# global's resolver form (task #700), else the storage name.
sub _local_container {
  my ($self, $name) = @_;
  return Pl::ExprToCL::_foreign_runtime_global_form($name) // $self->_local_var_cl($name);
}

# One subscript key group, compiled: a non-keyword bareword in `{…}` is its
# string; a hash ELEMENT's whole subscript takes the emitter's key rule
# (#3865 / #4062); else the expression in CTX.
sub _local_key_form {
  my ($self, $group, $open, $stmt, $ctx, $elem) = @_;
  if ($open eq '{' && @$group == 1 && ref($group->[0]) eq 'PPI::Token::Word') {
    my $w = $group->[0]->content;
    return "\"$w\""
      if $w !~ /^(?:if|unless|while|until|for|foreach|sub|my|our|local|state|undef|defined|not|and|or)$/;
  }
  return $self->_lower_expr($group, $stmt, undef, undef, as_key => 1) if $elem && $open eq '{';
  return $self->_lower_expr($group, $stmt, $ctx);
}

sub _local_elem_place {
  my ($open, $cl, $keys) = @_;
  return @$keys == 1 ? [($open eq '{' ? 'p-gethash' : 'p-aref'), $cl, $keys->[0]]
                     : [($open eq '{' ? 'p-hslice' : 'p-aslice'), $cl, @$keys];
}

# The VALUE a deref target dereferences: `$$x` the scalar's, `${EXPR}` the
# expression's, `${name}` (a bareword) the package variable's NAME.
sub _local_deref_ref_form {
  my ($self, $node, $stmt) = @_;
  return $self->_lower_expr([$node], $stmt) if ref($node) eq 'PPI::Token::Symbol';
  my @inner = Pl::Stmt::flat_children($node);
  return '"' . $inner[0]->content . '"' if @inner == 1 && ref($inner[0]) eq 'PPI::Token::Word';
  return $self->_lower_expr(\@inner, $stmt);
}

# Seam-census row for a structured `local` (PCL_V2_SEAM_CENSUS): counted
# under `local-structured:LK` so the census still says how many there were.
sub _seam_note_local {
  my ($self, $stmt, $rec) = @_;
  $self->{_seam_local}{ $rec->{lk} }++;
}

# Is this statement inside a block, or in an eval region's `package X;` --
# the seam's block-depth fact (several v1 decisions key on it; a `local`
# outside every block wraps the rest of the FILE).
sub _stmt_in_block_depth {
  my ($self, $stmt) = @_;
  for (my $a = $stmt->parent; $a; $a = $a->parent) {
    return 1 if $a->isa('PPI::Structure::Block');
  }
  return ($self->environment->current_package // 'main') ne ($self->cur_pkg // 'main') ? 1 : 0;
}

# The fast-path operators a top-level `local`'s body must not inline: such a
# `local` wraps the REST OF THE FILE in one form, and inlining into a form
# that large blew SBCL's constraint propagation up (R1, s268).
sub _local_notinline_decl {
  return ['declare', ['notinline', Pl::Parser::notinline_ops()]];
}

# ---- the families ------------------------------------------------------------

# `delete local $h{k}` / `$a[i]` / `$r->{k}` / `$r->[i]` (standalone): one
# save/restore open per key whose first body form deletes the slot.
sub _local_plan_delete {
  my ($self, $stmt, $rec) = @_;
  my $open = $rec->{sub}->start->content;
  my ($cl, @pre);
  # `delete local ELEM if COND` (#5250): the condition FIRST and once, then
  # each key's save / delete / restore only when it held (p-local-maybe, #541)
  # (a temporary: a slice or an expression container reads it more than once)
  my $test;
  if (($rec->{mod} // '') ne '') {
    $test = $self->_local_tmp('pcl-local-cond-');
    push @pre, _local_let1($test, $self->_local_cond_form($rec->{mod}, $rec->{cond}, $stmt));
  }
  if ($rec->{expr}) {
    # an expression container (#540), evaluated once
    $cl = $self->_local_tmp('pcl-local-base-');
    my $cont = $self->_local_expr_container($rec->{expr}, $open, $stmt);
    push @pre, _local_let1($cl, defined $test ? ['if', $test, $cont, 'nil'] : $cont);
  } elsif ($rec->{arrow}) {
    $cl = ['unbox', $self->_lower_expr([$rec->{sym}], $stmt)];
  } else {
    my $base = substr($rec->{sym}->content, 1);
    $cl = $self->_local_var_cl(($open eq '{' ? '%' : '@') . $base);
    return { opens => [], inner => [] } if _local_is_stash($cl);   # not supported, skipped
  }
  my @keys = $self->_local_key_list($rec->{sub}, $open, $stmt);
  my ($macro, $del) = $open eq '{' ? ('p-local-hash-elem', 'p-delete')
                                   : ('p-local-array-elem', 'p-delete-array');
  return { opens => [@pre, map { _local_open([$macro, $cl, $_, [$del, $cl, $_]], $test) } @keys],
           inner => [] };
}

# The keys of a subscript, one form each; a lone qw// expands into its words.
sub _local_key_list {
  my ($self, $sub, $open, $stmt) = @_;
  my @t = Pl::Stmt::flat_children($sub);
  if (@t == 1 && ref($t[0]) =~ /QuoteLike::Words/) {
    (my $raw = $t[0]->content) =~ s/^qw\s*\S//;
    $raw =~ s/\S$//;
    return map { "\"$_\"" } grep { $_ ne '' } split /\s+/, $raw;
  }
  return map { $self->_local_key_form($_, $open, $stmt) } Pl::Stmt::subscript_key_groups($sub);
}

# `local *NAME [= RHS] [if COND]`: the static glob, every slot saved; the RHS
# replaces only the slot it names (#2080) and is evaluated before the
# localization (it may read @_).
sub _local_plan_glob {
  my ($self, $stmt, $rec) = @_;
  my $g = $self->_local_static_glob($rec->{sym}->content);
  my $rhs = defined $rec->{rhs} ? $self->_lower_expr($rec->{rhs}, $stmt) : ':none';
  my $test = $rec->{mod} ne '' ? $self->_local_cond_form($rec->{mod}, $rec->{cond}, $stmt) : undef;
  return { opens => [_local_glob_open($g, $test, $rhs)], inner => [] };
}

# A static glob name `*NAME` / `*Pkg::NAME` as [static => PKG, NAME]: an
# unqualified one lives in the current package, except the standard handles,
# which perl resolves in main:: from every package (#3411).  A STASH glob
# `*Pkg::` / `*A::B::` is the glob named `Pkg::` in main (`B::` in A):
# `local *Fooo:: = \%Baro::` (t/mro/package_aliases.t).  Rule 12: a name
# none of these reads is refused, never localized under a guessed name.
sub _local_static_glob {
  my ($self, $gc) = @_;
  return [static => ($1 || 'main'), $2] if $gc =~ /^\*(.*)::([^:]+)$/;
  return [static => ($1 || 'main'), $2] if $gc =~ /^\*(?:(.*)::)?([^:]+::)$/;
  my ($name) = $gc =~ /^\*(\w+)$/;
  die "Parser2 TODO: unsupported `local` target: the glob name $gc\n" unless defined $name;
  my $pkg = ($self->environment ? $self->environment->current_package : undef) // 'main';
  $pkg = 'main' if Pl::Environment::fh_forced_main_name($name);
  return [static => $pkg, $name];
}

# The localizer of one glob: p-local-glob(-if) for a static name,
# p-local-glob-dynamic for one named at run time (#564); VAL is the value
# that replaces the slot it names (#2080), or :none (the whole glob cleared).
sub _local_glob_open {
  my ($g, $test, $val) = @_;
  my ($how, @name) = @$g;
  return ['p-local-glob-dynamic', $name[0], $test // 't', $val] if $how eq 'dynamic';
  my @at = ("\"$name[0]\"", "\"$name[1]\"", $val);
  return defined $test ? ['p-local-glob-if', $test, @at] : ['p-local-glob', @at];
}

# `local $#a = N`: perl changes the length and never restores it (RT #7411),
# so it is the plain assignment -- under an if/unless modifier, gated (the
# p-if / p-unless an expression statement's modifier takes).
sub _local_plan_arylen {
  my ($self, $stmt, $rec) = @_;
  my $form = $self->_lower_expr($rec->{nonws}, $stmt);
  if ($rec->{mod} ne '') {
    my @c = @{ $rec->{cond} };
    @c = Pl::Stmt::flat_children($c[0]) if @c == 1 && ref($c[0]) eq 'PPI::Structure::Condition';
    $form = ['p-' . $rec->{mod}, $self->_lower_expr(\@c, $stmt), $form];
  }
  return { opens => [], inner => [$form] };
}

# `local $x for LIST` / `while COND` never reaches the `local` lowering: the
# statement-modifier desugar (#3375) has already made it a loop whose BODY is
# the `local` statement (the localization restores per iteration, as perl's
# does).  Rule 12: arriving here is a compiler self-inconsistency.
sub _local_plan_loopmod {
  my ($self, $stmt, $rec) = @_;
  die "PCL internal: a loop-modified `local` statement reached the local lowering "
    . "(the statement-modifier desugar owns it): " . $stmt->content . "\n";
}

# `local *{EXPR}` / `local *$x` / a punctuation glob: the glob named at run
# time (#564), through the runtime's one dynamic-glob resolver.
sub _local_plan_globdyn {
  my ($self, $stmt, $rec) = @_;
  my $nw = $rec->{nonws};
  my $name = defined $rec->{punct} ? Pl::ExprToCL::cl_string_literal($rec->{punct})
           : ref($nw->[1]) eq 'PPI::Token::Symbol' ? $self->_lower_expr([$nw->[1]], $stmt)
           : $self->_lower_expr([Pl::Stmt::flat_children($nw->[1])], $stmt);
  my $rhs = Pl::Stmt::local_rhs_after($nw, defined $rec->{punct} ? 1 : 2);
  my $test = $rec->{mod} ne '' ? $self->_local_cond_form($rec->{mod}, $rec->{cond}, $stmt) : undef;
  my $val = $rhs ? $self->_lower_expr($rhs, $stmt) : ':none';
  return { opens => [_local_glob_open([dynamic => $name], $test, $val)], inner => [] };
}

# An element / slice target -- `$h{k}`, `@h{…}`, `$a[i]`, `$r->{k}`,
# `${$r}{k}`, `@{EXPR}{…}`, `@$r[…]`: one save/restore open per key.  A
# single element with an initializer takes the -init macro (the value is
# computed BEFORE the fresh box is installed: `local $a[2] = $a[2]`); a slice
# with one computes the right side first into a temporary, opens, then
# assigns the slice.  A condition read more than once, and an expression
# base, are bound once (#3366).
sub _local_plan_elem {
  my ($self, $stmt, $rec) = @_;
  my ($nw, $mod, $sub, $slice) = @$rec{qw(nonws mod sub slice)};
  my $open = $sub->start->content;
  my $cl = $self->_local_elem_container($stmt, $rec, $open);
  return { opens => [], inner => [] } if _local_is_stash($cl);   # stash element: body only
  my @kg = Pl::Stmt::subscript_key_groups($sub);
  my $rhs = Pl::Stmt::local_rhs_after($nw, $rec->{sub_idx} + 1);
  # `local($h{k}) = RHS` is a LIST assignment (#1339): the right side runs in
  # list context and its FIRST value is stored.  When RHS is provably ONE
  # scalar the two readings coincide, so it keeps the scalar -init form (the
  # fast path every `local($SIG{__WARN__}) = sub {…}` takes); otherwise it
  # takes the slice branch's list assignment.
  my $listy = $rec->{paren} && $rhs && !$slice && @kg == 1 && !$self->_rhs_one_scalar($rhs);
  my $init = $rhs ? $self->_lower_expr($rhs, $stmt, (@kg > 1 || $slice || $listy) ? 1 : undef) : undef;
  my $kctx = ($open eq '[' || $slice) ? 1 : undef;
  my @keys = map { $self->_local_key_form($_, $open, $stmt, $kctx, (!$slice && @kg == 1)) } @kg;
  my $macro = $open eq '{' ? 'p-local-hash-elem' : 'p-local-array-slice';
  # A hash SLICE's key group that is not one literal key may name many keys
  # at run time (`@h{@k}`): p-local-hash-slice localizes each.
  my @macros = map { ($slice && $open eq '{' && !_local_literal_key($_)) ? 'p-local-hash-slice' : $macro } @kg;
  # An EXPRESSION container (a chain, a call: Pl::Stmt::local_expr_elem_base)
  # is evaluated ONCE, after the right side and before the localization --
  # perl's order -- into a temporary (the element macros read their container
  # more than once); a condition is then read more than once too.
  my $expr = $rec->{ebase} eq 'expr';
  my (@opens, @inner, $test, $value, $craw);
  if ($mod ne '' && $self->{_local_valued}) {
    # a valued tail (#5334): the raw condition, then the test over it
    my $ct = $self->_local_tmp('pcl-local-cond-');
    my ($raw, $raw_form, $ctest) = $self->_local_valued_cond($mod, $rec->{cond}, $stmt, $ct)
      or die "PCL internal: no valued condition for a modified `local` element: " . $stmt->content . "\n";
    push @opens, _local_let1($raw, $raw_form), _local_let1($ct, $ctest);
    ($test, $craw) = ($ct, $raw);
  } elsif ($mod ne '') {
    $test = $self->_local_cond_form($mod, $rec->{cond}, $stmt);
    if (@keys > 1 || $slice || $expr) {
      my $ct = $self->_local_tmp('pcl-local-cond-');
      push @opens, _local_let1($ct, $test);
      $test = $ct;
    }
  }
  my $valued_mod = ($mod eq '' || defined $craw);
  my $bind_base = sub {
    return unless $rec->{base_expr} || $expr;
    my $bt = $self->_local_tmp('pcl-local-base-');
    push @opens, _local_let1($bt, defined $test ? ['if', $test, $cl, 'nil'] : $cl);
    $cl = $bt;
  };
  if (defined $init && @keys == 1 && !$slice && !$listy) {
    my $mi = $open eq '{' ? 'p-local-hash-elem-init' : 'p-local-array-elem-init';
    if ($expr) {
      my $it = $self->_local_tmp('pcl-local-init-');
      push @opens, _local_let1($it, defined $test ? ['if', $test, $init, 'nil'] : $init);
      $init = $it;
      $bind_base->();
    }
    push @opens, _local_open([$mi, $cl, $keys[0], $init], $test);
    $value = _local_elem_place($open, $cl, \@keys) if $valued_mod;
    # a PARENTHESISED element's assignment is a list assignment (#1339): as a
    # valued tail in scalar context its value is the right side's count, 1 (#5253)
    $value = _local_ctx_value($value, 1) if defined $value && $rec->{paren};
  } elsif (defined $init) {
    my $tmp = $self->_local_tmp('pcl-local-init-');
    my $ti = _local_list_ctx($init);
    push @opens, _local_let1($tmp, defined $test ? ['if', $test, $ti, 'nil'] : $ti);
    $bind_base->();
    push @opens, _local_open([$macros[$_], $cl, $keys[$_]], $test) for 0 .. $#keys;
    if ($listy) {
      # the list `local` items' assignment: its value is perl's by context
      # (the element in list context, the right side's count in scalar)
      push @inner, _local_list_assign([{ place => _local_elem_place($open, $cl, \@keys) }],
                                      $tmp, $test, $craw);
    } else {
      my $sl = [($open eq '{' ? 'p-hslice' : 'p-aslice'), $cl, @keys];
      my $assign = _local_list_ctx(['p-setf', $sl, $tmp]);
      push @inner, defined $test ? ['when', $test, $assign] : $assign;
      # As a VALUED tail (only there: every other site keeps its emission, and
      # the slice's fast assignment) the statement is the list assignment's
      # value -- the slice's elements in list context, the right side's count
      # in scalar (#5253: it was the right side itself, `(5,6,7)` / ARRAY(0x1)).
      $value = _local_ctx_value($sl, ['make-p-box', ['length', ['p-flatten-args', ['list', 'list', $tmp]]]])
        if $valued_mod;
    }
  } else {
    $bind_base->() if @keys > 1 || $expr;
    push @opens, _local_open([$macros[$_], $cl, $keys[$_]], $test) for 0 .. $#keys;
    # A bare `local ELEM` / `local SLICE` ending a valued block is the fresh
    # element(s) (#5331 with #2742's element value, s543l): one undef, a
    # slice's undefs by context (the list, else the last).  Under a modifier
    # only at a valued tail (#5334); not over a cast BLOCK the plan left
    # unbound (`local ${ f() }{k}`: the value form would evaluate it again).
    if ($valued_mod && !($rec->{base_expr} && !$expr && @keys == 1)) {
      if (!$slice && @keys == 1) {
        $value = _local_elem_place($open, $cl, \@keys);
      } else {
        my $sl = [($open eq '{' ? 'p-hslice' : 'p-aslice'), $cl, @keys];
        $value = _local_ctx_value($sl, ['p-list-scalar', $sl]);
      }
    }
  }
  # (a valued tail's untaken modifier: the condition's own value, #5334)
  return { opens => \@opens, inner => \@inner, value => $value,
           (defined $craw && defined $value ? (value_if => [$test, $craw]) : ()) };
}

# A valued tail's value by the block's context: LIST in list context, else
# SCALAR (a plan's `value` that reads *wantarray*; _lower_local reads it
# through the caller's context, _restore_caller_wa).
sub _local_ctx_value {
  my ($list, $scalar) = @_;
  return ['if', ['eq', '*wantarray*', 't'], $list, $scalar];
}

sub _is_local_ctx_value {
  my ($v) = @_;
  return (ref $v eq 'ARRAY' && $v->[0] eq 'if' && ref $v->[1] eq 'ARRAY'
          && ($v->[1][0] // '') eq 'eq' && ($v->[1][1] // '') eq '*wantarray*') ? 1 : 0;
}

# Is the expression PARTS provably ONE scalar -- the same value in list and
# scalar context?  ExprToCL's own answer to that question
# (_push_item_is_scalar: a literal, a `$` variable or element, a string, an
# anonymous constructor, a scalar operator), asked of an analysis parse; a
# call, an array, a list, a ternary answer no (they decline, never guess).
sub _rhs_one_scalar {
  my ($self, $parts) = @_;
  my $p = $self->fallback_parser;
  return $self->_with_analysis_parse($parts, sub {
    my ($expr_o, $id) = @_;
    return $p->_expr_generator($expr_o)->_push_item_is_scalar($id) ? 1 : 0;
  }) ? 1 : 0;
}

# The container of an element target: a named one's storage (a stash's is
# the `(p-stash …)` text, which the caller skips), an arrow's referent, a
# cast's through the cast form a plain read uses (#1341), an expression's
# through _local_expr_container.
sub _local_elem_container {
  my ($self, $stmt, $rec, $open) = @_;
  my $nw = $rec->{nonws};
  return $self->_local_expr_container($rec, $open, $stmt) if $rec->{ebase} eq 'expr';
  if ($rec->{ebase} eq 'sym') {
    my $base = substr($nw->[0]->content, 1);
    return $self->_local_container(($open eq '{' ? '%' : '@') . $base);
  }
  return ['unbox', $self->_lower_expr([$nw->[0]], $stmt)] if $rec->{ebase} eq 'arrow';
  my $base = ref($nw->[1]) eq 'PPI::Token::Symbol'
    ? $self->_lower_expr([$nw->[1]], $stmt)
    : $self->_lower_expr([Pl::Stmt::flat_children($nw->[1])], $stmt);
  return Pl::ExprToCL::_cast_form($open eq '{' ? 'p-cast-%' : 'p-cast-@', $base);
}

# The container of an EXPRESSION element target (#540 #1190 #3415; the
# record of Pl::Stmt::local_expr_elem_base): the container's tokens lowered
# as the ordinary expression they are.  An ELEMENT container is used as an
# aggregate, so it takes the mark a plain read of the chain gives it
# (`p-viv-container` / `p-viv-array-container`, #1241: `local $y[0][0]`
# vivifies `$y[0]` as `$y[0][0] = 5` does); any other container is a
# reference value, dereferenced through the cast form a plain `${EXPR}{k}`
# reads (`f()->{k}`, `$o->meth->{k}`, the postfix slice `$r->@{…}`).
sub _local_expr_container {
  my ($self, $rec, $open, $stmt) = @_;
  my $form = $self->_lower_expr($rec->{cont}, $stmt);
  return [($open eq '{' ? 'p-viv-container' : 'p-viv-array-container'), $form]
    if $rec->{cont_elem};
  return Pl::ExprToCL::_cast_form($open eq '{' ? 'p-cast-%' : 'p-cast-@', $form);
}

# A key group that is one literal key (a string, a number, a bareword, one
# scalar): it names exactly one key.
sub _local_literal_key {
  my ($g) = @_;
  return 0 unless @$g == 1;
  my $t = $g->[0];
  return ($t->isa('PPI::Token::Quote') || $t->isa('PPI::Token::Number')
          || $t->isa('PPI::Token::Word')
          || ($t->isa('PPI::Token::Symbol') && $t->content =~ /^\$/)) ? 1 : 0;
}

# `local ${EXPR}` / `$$x` / `@{EXPR}` / `%$x` [= INIT]: localization through
# a symbolic name (a hard reference dies at run time, as in perl), in the
# p-local-deref-* macros.  An initializer is evaluated BEFORE the localization
# (`local ${'g'} = ${'g'} + 1` reads the old value) and assigned through the
# place a plain `${'g'} = …` writes (#1260); a computed name is evaluated once.
sub _local_plan_deref {
  my ($self, $stmt, $rec) = @_;
  my ($nw, $mod, $sigil) = @$rec{qw(nonws mod sigil)};
  my $ref = $self->_local_deref_ref_form($nw->[1], $stmt);
  my $macro = $sigil eq '@' ? 'p-local-deref-array'
            : $sigil eq '%' ? 'p-local-deref-hash' : 'p-local-deref-scalar';
  my $test = $mod ne '' ? $self->_local_cond_form($mod, $rec->{cond}, $stmt) : undef;
  return { opens => [_local_open([$macro, $ref], $test)], inner => [] }
    unless @$nw >= 4 && ref($nw->[2]) eq 'PPI::Token::Operator' && $nw->[2]->content eq '=';
  my $rctx = ($sigil eq '$' && !$rec->{deref_paren}) ? undef : 1;
  my $init = $self->_lower_expr([@$nw[3 .. $#$nw]], $stmt, $rctx);
  $init = _local_list_ctx($init) if $rctx;
  my ($name_tmp, $operand) = (undef, $ref);
  if (Pl::CLForm::to_flat($ref) !~ /\A"[^"\\\x00-\x1f]*"\z/) {
    $name_tmp = $self->_local_tmp('pcl-local-name-');
    $operand = $name_tmp;
  }
  my %cast = ('$' => 'p-cast-$', '@' => 'p-cast-@', '%' => 'p-cast-%');
  my $place = Pl::ExprToCL::_cast_form($cast{$sigil}, $operand);
  my $ctmp = defined $test ? $self->_local_tmp('pcl-local-cond-') : undef;
  my $tmp = $self->_local_tmp('pcl-local-init-');
  my @opens;
  if (defined $ctmp) { push @opens, _local_let1($ctmp, $test); $test = $ctmp }
  my $ti = defined $test ? ['if', $test, $init, 'nil'] : $init;
  if (defined $name_tmp) { push @opens, _local_let1($name_tmp, $ref); $ref = $name_tmp }
  push @opens, _local_let1($tmp, $ti), _local_open([$macro, $ref], $test);
  my $fn = $sigil eq '@' ? 'p-array-deref-=' : $sigil eq '%' ? 'p-hash-deref-=' : 'p-setf';
  my $assign = ($sigil eq '$' && $rec->{deref_paren})
             ? ['p-list-=', ['vector', $place], $tmp]          # local($$r) = LIST
             : [$fn, $place, $tmp];
  return { opens => \@opens, inner => [defined $test ? ['when', $test, $assign] : $assign] };
}

# Variables and lists -- `local $x`, `local $x = V`, `local @a = L`,
# `local ($a, $h{k}, undef, $$r) = LIST`, `local our $x`, `local $_` -- each
# target a STRUCTURED item (task #509): a variable is a binding (an ORDINARY
# package global a `p-local-cell` open, task #289 -- its storage is a global
# cell, and a `let` would be a lexical shadow no called sub sees; a runtime
# special or a temporary a dynamic `let`), an element or a deref its own
# save/restore open.  A list (or a parenthesised scalar: `local($x) = @_`
# stores the FIRST element, #1243 (a)) assigns through the targets' PLACES
# after every open, the right side computed first into a temporary.  An
# if/unless modifier makes the SAVE AND RESTORE conditional, never the value
# (#541), its condition evaluated once, first.
sub _local_plan_items {
  my ($self, $stmt, $rec) = @_;
  my ($parts, $mod) = @$rec{qw(parts mod)};
  $self->_local_our_decls($rec->{nonws}) if $rec->{our};
  my @items;
  my ($init_idx, $paren_lhs) = (-1, 0);
  my $ok = eval {
    for my $i (0 .. $#$parts) {
      my $t = $parts->[$i];
      my $r = ref $t;
      if ($r eq 'PPI::Token::Symbol' || $r eq 'PPI::Token::Magic') {
        push @items, $self->_local_target_item([$t], $stmt);
      } elsif ($r eq 'PPI::Structure::List') {
        $paren_lhs = 1;
        push @items, map { $self->_local_target_item($_, $stmt) } Pl::Stmt::local_list_groups($t);
      } elsif ($r eq 'PPI::Token::Operator' && $t->content eq '=') {
        $init_idx = $i;
        last;
      } elsif ($r eq 'PPI::Token::Operator' && $t->content eq '->'
               && !grep { ref($_) eq 'PPI::Token::Operator' } @$parts[0 .. $i - 1]) {
        # `local $o->m = V`: a call (an element chain is the `elem` plan's).
        # Reading on localized $o ITSELF, to V (#6979).
        die "PCL: Can't modify non-lvalue subroutine call in local\n";
      }
    }
    1;
  };
  return $self->_local_drop($parts, $stmt, $self->fallback_parser->_shape_expr_error($@)) unless $ok;
  return $self->_local_drop($parts, $stmt, "unsupported `local` target shape") unless @items;
  # Whole-stash local (`local %Pkg::`) is not supported (not-supported.md
  # "Live symbol-table hashes"): such a target is skipped.
  if (grep { _local_is_stash($_->{cl}) } @items) {
    @items = grep { !_local_is_stash($_->{cl}) } @items;
    return { opens => [], inner => [] } unless @items;
  }
  return $self->_local_drop($parts, $stmt, $self->fallback_parser->_shape_expr_error($@))
    unless eval { _local_glob_opens(\@items, $init_idx >= 0 ? 'rhs' : undef); 1 };
  my $solo = $self->_local_solo(\@items, $paren_lhs);
  my $v0 = $items[0]{cl};
  # `local $.` / `local $|` (no value): the magic's own save/restore.
  if (@items == 1 && !ref($v0) && $init_idx < 0
      && ($v0 eq '$.' || $v0 eq '|$.|' || $v0 eq '$|' || $v0 eq '|$\\||')) {
    my $test = $mod ne '' ? $self->_local_cond_form($mod, $rec->{cond}, $stmt) : undef;
    my $m = ($v0 eq '$.' || $v0 eq '|$.|') ? 'p-local-dot' : 'p-local-pipe';
    return { opens => [_local_open([$m], $test)], inner => [] };
  }
  my %st = (bindings => [], let_star => 0,
            ctmp => ($mod ne '' ? $self->_local_tmp('pcl-local-cond-') : undef));
  # A modified `local` ending a valued block (#5334): the raw condition.
  my ($craw, $craw_form, $ctest) = $self->_local_valued_cond($mod, $rec->{cond}, $stmt, $st{ctmp});
  if ($init_idx >= 0 && $solo) {
    $self->_local_solo_binding(\%st, $items[0], [@$parts[$init_idx + 1 .. $#$parts]], $mod, $stmt);
  } else {
    _local_fresh_bindings(\%st, \@items);
  }
  my $rhs_tmp;
  if ($init_idx >= 0 && !$solo) {
    my $rhs = _local_list_ctx($self->_lower_expr([@$parts[$init_idx + 1 .. $#$parts]], $stmt, 1));
    $rhs = ['if', $st{ctmp}, $rhs, 'nil'] if $mod ne '';
    $rhs_tmp = $self->_local_tmp('pcl-local-rhs-');
    unshift @{ $st{bindings} }, [$rhs_tmp, $rhs, 1];
  }
  # An expression element's container (#540), after the right side and
  # before any target is localized -- gated on the condition like the RHS.
  if (my @pre = map { $_->{pre} ? $_->{pre} : () } @items) {
    splice(@{ $st{bindings} }, ($rhs_tmp ? 1 : 0), 0,
           map { [$_->[0], ($mod ne '' ? ['if', $st{ctmp}, $_->[1], 'nil'] : $_->[1]), 1] } @pre);
    $st{let_star} = 1;
  }
  if (defined $st{ctmp}) {
    unshift @{ $st{bindings} }, [$st{ctmp}, $ctest // $self->_local_cond_form($mod, $rec->{cond}, $stmt), 1];
    unshift @{ $st{bindings} }, [$craw, $craw_form, 1] if defined $craw;
    $st{let_star} = 1;
  }
  my @opens = $self->_local_binding_opens(\%st, $stmt, $mod, ($rhs_tmp || $st{let_star}) ? 'let*' : 'let');
  for my $it (grep { $_->{kind} eq 'elem' } @items) {
    push @opens, _local_open([$it->{macro}, $it->{cl}, $_], $st{ctmp}) for @{ $it->{keys} };
  }
  push @opens, _local_open([$_->{macro}, $_->{cl}], $st{ctmp}) for grep { $_->{kind} eq 'deref' } @items;
  push @opens, _local_glob_opens(\@items, $rhs_tmp, $st{ctmp});
  my @inner;
  if ($rhs_tmp) {
    push @inner, _local_list_assign(\@items, $rhs_tmp, $mod ne '' ? $st{ctmp} : undef, $craw)
      if grep { $_->{kind} ne 'glob' } @items;
  } elsif ($init_idx >= 0 && $solo && _local_sigil($v0) =~ /^[\@%]$/) {
    # `local @a = L` as a sub's last statement returns the list
    push @inner, defined $craw ? ['if', $st{ctmp}, $v0, $craw] : $v0;
  }
  # `local $x = V` as a block's last statement: its value is $x (#4443).
  # Under a modifier only at a valued tail (#5334): there the untaken arm is
  # the CONDITION's value (_local_valued_cond).
  my $value = ($init_idx >= 0 && $solo && ($mod eq '' || defined $craw)
               && ($items[0]{kind} // '') eq 'var'
               && _local_sigil($v0) eq '$') ? $items[0]{place} : undef;
  # A bare `local $x` / `local ($x)` / `local @a` (no assignment) is the
  # localized variable too (#2742: `sub f { local $g }` returned NO element in
  # list context, perl one undef); a list `local ($x, $y)` its targets by
  # context -- the list, or the last one in scalar context (the comma's rule).
  $value //= $self->_local_bare_value(\@items, $rec, $stmt) if $init_idx < 0 && ($mod eq '' || defined $craw);
  return { opens => \@opens, inner => \@inner, value => $value,
           (defined $craw && defined $value ? (value_if => [$st{ctmp}, $craw]) : ()) };
}

# A modified `local` that ENDS A VALUED BLOCK (#5334): an untaken if / unless
# modifier makes the statement's value the CONDITION's own value -- the
# expression statement's rule (_modifier_ret_form, #920) -- so there, and
# only there, the condition is evaluated ONCE into a temporary of its own
# (named after the plan's condition temporary CTMP: no other temporary is
# renumbered) and the test reads it.  Returns (RAW-TMP, RAW-FORM,
# TEST-OVER-RAW), or () -- every other modified `local` keeps its emission
# byte for byte.  $self->{_local_valued} is _lower_local's fact.
sub _local_valued_cond {
  my ($self, $mod, $cond, $stmt, $ctmp) = @_;
  return () unless $self->{_local_valued} && defined $ctmp && $mod =~ /^(?:if|unless)$/;
  (my $raw = $ctmp) =~ s/-cond-/-cval-/ or die "PCL internal: a `local` condition temporary $ctmp\n";
  my $t = ['p-true-p', $raw];
  return ($raw, $self->_lower_expr($cond, $stmt, undef, 1), $mod eq 'unless' ? ['not', $t] : $t);
}

# The VALUE of a bare `local TARGETS` (no assignment, no modifier) that ends a
# valued block (#2742): the localized targets read after the localization --
# one variable's place (an array / hash place is its count in scalar context,
# as `local @a = L`'s), or a list's places by the caller's context: the list,
# else the LAST one (the comma's rule).  A glob or a skip slot in the list:
# undef (no value form; as before).
sub _local_bare_value {
  my ($self, $items, $rec, $stmt) = @_;
  return undef if grep { ($_->{kind} // '') =~ /^(?:glob|skip)$/ || !defined $_->{place} } @$items;
  return $items->[0]{place} if @$items == 1;
  my @p = map { $_->{place} } @$items;
  return _local_ctx_value(['p-flatten-args', ['list', 'list', @p]], $p[-1]);
}

# Is this the SOLO-binding shape -- one variable (or element) target whose
# value is its own initializer?  A parenthesised SCALAR makes it a list
# assignment (#1243 (a)); an array or hash imposes list context on its own,
# so `local(@a) = X` stays solo (and keeps perl-tests/min_local.t:18's
# `local (@bim) = local(@bee) = LIST` reading below).  A deref target never is.
sub _local_solo {
  my ($self, $items, $paren_lhs) = @_;
  return 0 unless @$items == 1;
  my $k = $items->[0]{kind} // '';
  return 0 if $k eq 'deref' || $k eq 'glob';
  my $agg = $k eq 'var' && _local_sigil($items->[0]{cl}) =~ /^[\@%]$/;
  return ($paren_lhs && !$agg) ? 0 : 1;
}

# `local our $x …`: each named variable is declared (a package cell) before
# the localization binds it.
sub _local_our_decls {
  my ($self, $nonws) = @_;
  my $p = $self->fallback_parser;
  my $pkg = ($self->environment ? $self->environment->current_package : undef) // 'main';
  for my $t (@$nonws[1 .. $#$nonws]) {
    next if ref($t) ne 'PPI::Token::Symbol';
    my ($vp, $vn) = ($pkg, $t->content);
    # The block-package requalifier spells a `local our` declarator in a
    # region in its DECLARING package (`local our $S::v`, #4422): that
    # package is the cell's, and the name its bare spelling.
    ($vp, $vn) = ($2, "$1$3") if $vn =~ /^([\$\@\%])(\w+(?:::\w+)*)::(\w+)\z/;
    push @{ $self->{_captured_decls} }, $p->_our_cell_decl($vp, $vn);
    $self->environment->add_our_variable($vp, $vn) if $self->environment;
  }
}

# `local $x = V` (one target, its own value): the binding's INIT is the value
# -- a fresh box, a copied array / hash (the right side evaluated with the
# OLD contents) -- and `local $x = A, B` runs B as the first statement inside
# the scope (#138: `=` binds tighter than `,`).
sub _local_solo_binding {
  my ($self, $st, $item, $rhs, $mod, $stmt) = @_;
  # (A comma TAIL after the initializer -- `local $x = 1, $y = 2` -- was split
  # off by Pl::Stmt::local_shape for every `local` kind, #5005.)
  my @rhs = @$rhs;
  my $var = $item->{cl};
  my $sigil = _local_sigil($var);
  my $init = $self->_lower_expr(\@rhs, $stmt, ($sigil eq '@' || $sigil eq '%') ? 1 : undef);
  my $b = $st->{bindings};
  if ($var eq '$!' || $var eq '|$!|') {
    push @$b, ['pcl::*p-stored-errno*', ['pcl::%pcl-local-errno-init', $init]];
  } elsif ($sigil eq '%') {
    push @$b, [$var, ['p-copy-hash', _local_list_ctx($init)]];
  } elsif ($sigil ne '@') {
    push @$b, [$var, ['p-box-for-local', $init]];
  } elsif (ref($init) eq 'ARRAY' && @$init == 3 && $init->[0] eq 'p-array-='
           && !ref($init->[1]) && $init->[1] !~ /\s/) {
    # `local @bee = local(@bee) = R` / `local @bim = local(@bee) = R`: the
    # inner assignment would mutate the vector the outer `let` saves --
    # bypass it (same name) or give the inner name its own binding.
    my ($mutated, $inner) = @$init[1, 2];
    if ($mutated eq $var) {
      push @$b, [$var, ['p-copy-array', _local_list_ctx($inner)]];
    } else {
      my $tmp = $self->_local_tmp('pcl-local-inner-');
      unshift @$b, [$tmp, _local_list_ctx($inner), 1];
      push @$b, [$mutated, ['p-copy-array', $tmp]], [$var, ['p-copy-array', $tmp]];
      $st->{let_star} = 1;
    }
  } else {
    push @$b, [$var, ['p-copy-array', _local_list_ctx($init)]];
  }
}

# Bare `local $x` / a list: every VARIABLE target starts out empty (the
# value is unconditional even under a modifier, #541 -- the modifier gates
# the save and restore).  `undef` slots, elements and derefs bind nothing.
sub _local_fresh_bindings {
  my ($st, $items) = @_;
  for my $it (@$items) {
    next if $it->{kind} =~ /^(?:skip|elem|deref|glob)$/;
    my $var = $it->{cl};
    my $sigil = _local_sigil($var);
    push @{ $st->{bindings} },
        ($var eq '$!' || $var eq '|$!|') ? ['pcl::*p-stored-errno*', '0']
      : $sigil eq '@' ? [$var, ['make-array', '0', ':adjustable', 't', ':fill-pointer', '0']]
      : $sigil eq '%' ? [$var, ['make-hash-table', ':test', "'equal"]]
      :                 [$var, ['make-p-box', 'nil']];
  }
}

# The binding opens, split by Pl::GlobalPartition (task #289): the dynamic
# `let`/`let*` FIRST (its temporaries hold values read while every slot is
# still the old one), then one `p-local-cell` per ordinary global.  Under a
# modifier the localized NAMES move into p-local-maybe / p-local-cell-if,
# the temporaries (the third field) stay outside.  A `local` outside every
# sub and block wraps the rest of the FILE: its body must not inline the
# fast-path operators (the notinline declaration; `locally` when no `let`).
# The core hashes whose `local` keeps their magic, by storage name, and the
# store each one's p-local-store saves / fills / restores (the runtime's
# %p-local-store-* dispatch; rule 12: an unknown store dies there).
our %LOCAL_STORE = ('%ENV' => ':env', '%INC' => ':inc', '%SIG' => ':sig');
sub _local_binding_opens {
  my ($self, $st, $stmt, $mod, $let) = @_;
  # `local %ENV` / `local %INC` / `local %SIG` keep their MAGIC (#5210 #5332
  # #5333): not a `let` of a plain table (a child saw the OUTER environment, a
  # `require` recorded nothing in %INC, a stored handler never installed) but
  # p-local-store, which saves the store, fills it through its own writer and
  # restores it on every exit.  Core variables (rule 9a: the names are the
  # language's), read off the storage name (`%main::ENV` is `main::%ENV`).
  my $store = sub { my $n = $_[0]; return undef if ref $n; $n =~ s/^main:://; $LOCAL_STORE{$n} };
  my @env_b = grep { defined $store->($_->[0]) } @{ $st->{bindings} };
  local $st->{bindings} = [grep { !defined $store->($_->[0]) } @{ $st->{bindings} }] if @env_b;
  my @let_b  = grep {  Pl::GlobalPartition::is_exception_global($_->[0]) } @{ $st->{bindings} };
  my @cell_b = grep { !Pl::GlobalPartition::is_exception_global($_->[0]) } @{ $st->{bindings} };
  my @outer = $mod ne '' ? (grep { $_->[2] } @let_b) : @let_b;
  my @cond  = $mod ne '' ? (grep { !$_->[2] } @let_b) : ();
  my $top = $self->environment->in_subroutine == 0 && !$self->_stmt_in_block_depth($stmt);
  my $pairs = sub { return ['list', map { ['list', $_->[0], $_->[1]] } @_] };
  my @opens;
  push @opens, [$let, $pairs->(@outer)] if @outer;
  push @opens, ['locally'] if !@outer && $top;
  push @{ $opens[-1] }, _local_notinline_decl() if $top;
  push @opens, ['p-local-maybe', $st->{ctmp}, ['let', $pairs->(@cond)]] if @cond;
  push @opens, map { $mod ne '' ? ['p-local-cell-if', $st->{ctmp}, @$_[0, 1]]
                                : ['p-local-cell', @$_[0, 1]] } @cell_b;
  push @opens, map { _local_open(['p-local-store', $store->($_->[0]), _local_store_init($_->[1])],
                                 $mod ne '' ? $st->{ctmp} : undef) } @env_b;
  return @opens;
}

# The LIST a core hash binding's init form fills the store from: the solo
# binding's `(p-copy-hash LIST)`; a fresh (bare) binding's empty table is
# `nil` (p-local-store: an empty list).  Rule 12: any other form dies.
sub _local_store_init {
  my ($init) = @_;
  return $init->[1] if ref $init eq 'ARRAY' && $init->[0] eq 'p-copy-hash';
  return 'nil' if ref $init eq 'ARRAY' && $init->[0] eq 'make-hash-table';
  die "PCL internal: an unexpected `local` initializer of a core hash: " . Pl::CLForm::to_flat($init) . "\n";
}

# The list assignment of a `local (…) = LIST`: an ordinary list assignment
# over the targets' PLACES (tasks #509 / #510), gated on the condition.  A
# solo deref target takes its symbolic assignment (p-list-= reads its LHS
# syntactically and cannot take a resolver CALL, task #700).
sub _local_list_assign {
  my ($items, $rhs_tmp, $ctmp, $craw) = @_;
  my $assign = ['p-list-=', ['vector', map { $_->{place} } @$items], $rhs_tmp];
  if (@$items == 1 && ($items->[0]{kind} // '') eq 'deref') {
    my $sig = substr($items->[0]{macro}, length('p-local-deref-'), 1);
    my $fn = $sig eq 'h' ? 'p-hash-deref-=' : $sig eq 'a' ? 'p-array-deref-=' : 'p-setf';
    $assign = [$fn, $items->[0]{place}, $rhs_tmp];
  }
  # a valued tail's untaken modifier: the condition's own value (#5334)
  return ['if', $ctmp, $assign, $craw] if defined $craw;
  return defined $ctmp ? ['when', $ctmp, $assign] : $assign;
}

# ONE target of a variable / list `local`, as { kind, cl, place, … }:
#   skip   an `undef` placeholder: no storage, one right-side slot
#   var    a variable; cl = its storage name, place = its setf place (they
#          differ for a magic name: `$!` is stored in *p-stored-errno* and
#          written through (p-errno-string), task #510)
#   elem   a subscripted slot; cl = the CONTAINER, keys / macro = how to save
#          and restore it, place = its setf place
#   deref  a foreign-qualified runtime global (#700) or `$$r` / `${EXPR}`
#          (#3470): cl = the NAME / reference the p-local-deref-* macro reads
# Rule 12: any other shape DIES here (the caller turns it into the
# statement's announced drop) -- never a phantom `local` of whatever Symbol
# the group contains.
sub _local_target_item {
  my ($self, $g, $stmt) = @_;
  my ($t0, $t1) = @$g;
  if (@$g == 1 && ref($t0) eq 'PPI::Token::Word' && $t0->content eq 'undef') {
    return { kind => 'skip', cl => '(p-undef)', place => ['p-undef'] };
  }
  # A GLOB in the list (#4185) -- `*{"P::a"}`, `*$name`, `*a`, `*Pkg::a`, a
  # punctuation glob: localized by the glob family's own open, its value the
  # list's element at its position (place = a skip slot for the assignment).
  my $glob = $self->_local_glob_item($g, $stmt);
  return { kind => 'glob', cl => '(glob)', place => ['p-undef'], glob => $glob } if $glob;
  if (@$g == 1 && (ref($t0) eq 'PPI::Token::Symbol' || ref($t0) eq 'PPI::Token::Magic')) {
    my $c = $t0->content;
    if (my $place = Pl::ExprToCL::_foreign_runtime_global_form($c)) {
      my $sigil = substr($c, 0, 1);
      (my $name = $c) =~ s/^[\$\@\%]//;
      return { kind => 'deref', cl => "\"$name\"", place => $place,
               macro => $sigil eq '@' ? 'p-local-deref-array'
                      : $sigil eq '%' ? 'p-local-deref-hash' : 'p-local-deref-scalar' };
    }
    my $cl = $self->_local_var_cl($c);
    my $place = ref($t0) eq 'PPI::Token::Magic' ? $self->_lower_expr([$t0], $stmt) : $cl;
    return { kind => 'var', cl => $cl, place => $place };
  }
  if (@$g == 2 && (ref($t0) eq 'PPI::Token::Symbol' || ref($t0) eq 'PPI::Token::Magic')
      && ref($t1) eq 'PPI::Structure::Subscript') {
    my $open = $t1->start->content;
    my $cl = $self->_local_container(($open eq '{' ? '%' : '@') . substr($t0->content, 1));
    my @kg = Pl::Stmt::subscript_key_groups($t1);
    die "Parser2 TODO: empty subscript in a `local` target\n" unless @kg;
    my $elem = ($t0->content =~ /\A\$/ && @kg == 1);
    my @keys = map { $self->_local_key_form($_, $open, $stmt, ($open eq '[' ? 1 : undef), $elem) } @kg;
    return { kind => 'elem', cl => $cl, keys => \@keys, scalar => $elem ? 1 : 0,
             macro => $open eq '{' ? 'p-local-hash-elem' : 'p-local-array-slice',
             place => _local_elem_place($open, $cl, \@keys) };
  }
  if (@$g == 2 && ref($t0) eq 'PPI::Token::Cast' && $t0->content eq '$'
      && (ref($t1) eq 'PPI::Token::Symbol' || ref($t1) eq 'PPI::Structure::Block')) {
    my $place = $self->_lower_expr([@$g], $stmt);
    return { kind => 'deref', place => $place, macro => 'p-local-deref-scalar',
             cl => $self->_local_deref_ref_form($t1, $stmt) };
  }
  # An EXPRESSION container (a chain `$h{a}{b}`, a call, a postfix slice):
  # the single statement's reading and container (#540), the container
  # evaluated once into a temporary bound before the opens (`pre`).
  if (my $e = Pl::Stmt::local_expr_elem_base($g)) {
    my $open = $e->{sub}->start->content;
    my @kg = Pl::Stmt::subscript_key_groups($e->{sub});
    die "Parser2 TODO: empty subscript in a `local` target\n" unless @kg;
    my $elem = !$e->{slice} && @kg == 1;
    my $kctx = ($open eq '[' || $e->{slice}) ? 1 : undef;
    my @keys = map { $self->_local_key_form($_, $open, $stmt, $kctx, $elem) } @kg;
    my $bt = $self->_local_tmp('pcl-local-base-');
    return { kind => 'elem', cl => $bt, keys => \@keys, scalar => $elem ? 1 : 0,
             pre => [$bt, $self->_local_expr_container($e, $open, $stmt)],
             macro => $open eq '[' ? 'p-local-array-slice'
                    : $e->{slice} ? 'p-local-hash-slice' : 'p-local-hash-elem',
             place => _local_elem_place($open, $bt, \@keys) };
  }
  die "Parser2 TODO: unsupported `local` target: "
    . join('', map { $_->content // '' } @$g) . "\n";
}

# A glob target group as [static => PKG, NAME] / [dynamic => NAME-FORM], or
# undef.  The same three spellings the single-target statement takes (the
# glob, globdyn records): a Symbol `*NAME`, a punctuation glob, `*{EXPR}` /
# `*$x`.
sub _local_glob_item {
  my ($self, $g, $stmt) = @_;
  my ($t0, $t1) = @$g;
  if (@$g == 1 && ref($t0) eq 'PPI::Token::Symbol' && $t0->content =~ /^\*/) {
    my $punct = Pl::Environment::punct_glob_name($t0->content);
    return [dynamic => Pl::ExprToCL::cl_string_literal($punct)] if defined $punct;
    return $self->_local_static_glob($t0->content);
  }
  return undef unless @$g == 2 && ref($t0) eq 'PPI::Token::Cast' && $t0->content eq '*';
  return [dynamic => $self->_lower_expr([$t1], $stmt)] if ref($t1) eq 'PPI::Token::Symbol';
  return [dynamic => $self->_lower_expr([Pl::Stmt::flat_children($t1)], $stmt)]
    if ref($t1) eq 'PPI::Structure::Block';
  return undef;
}

# The glob targets of a list `local`, one open each (#4185), after every
# other open: under an initializer each takes the right side's element at its
# own position -- static, so every target before it must take exactly ONE
# slot (a scalar, an element, `undef`, a glob); after an array, a hash or a
# slice the position is not static and the statement is refused (rule 12).
sub _local_glob_opens {
  my ($items, $rhs_tmp, $test) = @_;
  my (@opens, $slot);
  $slot = 0;
  for my $it (@$items) {
    if ($it->{kind} eq 'glob') {
      die "Parser2 TODO: unsupported `local` target: a glob after a list-valued target\n"
        if $rhs_tmp && !defined $slot;
      push @opens, _local_glob_open($it->{glob}, $test,
                                    $rhs_tmp ? ['p-aref-deref', $rhs_tmp, $slot] : ':none');
    }
    $slot = undef if defined $slot && !_local_one_slot($it);
    $slot++ if defined $slot;
  }
  return @opens;
}

# Does a list target take exactly one element of the right side?
sub _local_one_slot {
  my ($it) = @_;
  my $k = $it->{kind};
  return 1 if $k eq 'skip' || $k eq 'glob';
  return _local_sigil($it->{cl}) eq '$' ? 1 : 0 if $k eq 'var';
  return ($it->{macro} eq 'p-local-deref-scalar') ? 1 : 0 if $k eq 'deref';
  return $it->{scalar} ? 1 : 0 if $k eq 'elem';
  die "Parser2: no slot count for a `local` target of kind '$k'\n";
}

sub _fallback_stmt_capture {
  my ($self, $stmt, %opt) = @_;
  $self->_seam_note_stmt($stmt) if _seam_census();
  my $p = $self->fallback_parser;
  # A Compound statement (for/foreach/while/if/bare block) confines every
  # `my` inside it — Perl scopes even a loop-head decl (`for (my $i = …;…)`)
  # to the statement.  v1's _process_element registers such decls in its
  # never-shrinking _let_bound_vars accumulator; without a restore the name
  # leaks into later seam lowerings at this level, and the string-eval
  # capture alist would reference a `let` variable whose binding has closed
  # (unbound-variable abort at load — bop.t's %res section).  Non-Compound
  # statements (`my $x = …;` at this level) must keep their registrations.
  my $confines = $stmt->isa('PPI::Statement::Compound');
  my %saved_lb;
  %saved_lb = %{ $self->{_let_bound_vars} // {} } if $confines;
  # Reflect the statement's REAL block-nesting into the isolated capture: v1's
  # _process_element keys several bucket decisions on `_block_depth > 0` — most
  # importantly a bareword `require Module` nested in a block/sub stays INLINE
  # (runtime `(p-require …)`) instead of being hoisted to the definitions bucket
  # as `(p-eval-always (p-require …))`.  Hoisting is fatal for a `require` guarded
  # by an enclosing `SKIP:`/`if` block (scalar.t's `require B` / `require threads`)
  # — the module then loads unconditionally at top level and dies (XS).  A fresh
  # capture context would reset _block_depth to 0, so the nesting is passed in.
  my $in_block = 0;
  for (my $a = $stmt->parent; $a; $a = $a->parent) {
    ($in_block = 1), last if $a->isa('PPI::Structure::Block');
  }
  # #226: inside an eval region's `package X;` the READER package is still the
  # section's (an eval body is read in `:pcl` — the thunk lambda cannot switch
  # it), so a `use` must name its import target EXPLICITLY or Role::Tiny's
  # import records `main` (Role-Tiny create-hook.t).  v1 already emits that
  # `:into` — _process_include_statement's branch keyed on _block_depth plus
  # _seam_outer_pkg, written for the same reader-vs-Perl package split inside a
  # do{}/eval{} block — so SUPPLY THOSE TWO FACTS rather than adding a second
  # predicate.  The condition is the one every other qualification site uses:
  # the Environment's package differs from the section's.
  my $seam_pkg_region =
    ($self->environment->current_package // 'main') ne ($self->cur_pkg // 'main');
  local $p->{_seam_outer_pkg} = $seam_pkg_region ? ($self->cur_pkg // 'main')
                                                 : $p->{_seam_outer_pkg};
  # THE seam call: v1 lowers the statement on the fallback parser inside
  # Pl::Parser::capture_v1 (its emission state isolated, the embedded-block
  # hook installed so blocks inside the statement go structural), and the
  # capture hands back the drained buckets by name.
  my $cap = $p->capture_v1(sub { $p->_process_element($stmt) },
                           bucket      => 'runtime',
                           block_depth => ($in_block || $seam_pkg_region) ? 1 : 0,
                           hook        => $self->_embed_hook);
  my $opens = $cap->{opens};
  # A BEGIN/END/… block's p-BEGIN lands in v1's `definitions` bucket, alongside
  # sub definitions.  v2 emits native sub defs to @defs and this fallback's
  # `definitions` to _captured_decls, which is assembled BEFORE @defs — so a
  # plain route would run the BEGIN before the subs it calls exist.  For a
  # scheduled block, route its definitions to _sched_defs (assembled AFTER defs,
  # before runtime), so every sub is defined before any BEGIN runs and every
  # BEGIN runs before the runtime code (matching v1/Perl).  preamble/
  # declarations (defvars from an inner `our`, etc.) still go to _captured_decls.
  # A sub definition v1 owns (`def_pos`) joins the same interleave at its
  # definition's position (_def_pos), as ONE entry: its lines, the forms
  # hoisted ahead of it first.
  my $pos = $opt{sched} ? _src_pos($stmt) : $opt{def_pos};
  my $defs_target = defined $pos ? $self->{_sched_defs} : $self->{_captured_decls};
  my @defs = @{ $cap->{defs} };
  @defs = (join "\n", @defs) if defined $opt{def_pos} && @defs;
  push @{ $self->{_captured_decls} }, @{ $cap->{decls} };
  push @$defs_target, @defs;
  push @{ $self->{_sched_lines} }, ($pos) x @defs if defined $pos;
  my @runtime = @{ $cap->{runtime} };
  $self->{_let_bound_vars} = \%saved_lb if $confines;
  return (@runtime ? join("\n", @runtime) : undef, $opens);
}

# `my $x` / `my $x = INIT` → ($name, \@init_parts | undef); else ().
# Does the initialiser of `my $x = …` actually READ $x -- the variable its
# declaration shadows, an outer lexical or the package variable?  The BINDER's
# answer (1c port 4, s539b; Binder::reads_outside): a use of $x inside the
# initializer whose binding is declared OUTSIDE it.  Exact by construction
# where the text scan and the nested-block walk it replaced approximated: an
# ELEMENT of the same-named container (`$attrs{$_}` is %attrs, `$a[0]` is @a
# -- the ExtUtils::MM_Unix whole-file gate, audit family F5, task #229), a
# non-interpolating literal (sprintf2.t's `sprintf '%*2$s', …`), an INNER
# `my $x` shadow inside an anon sub or a map block (Moo's
# Method::Generate::Constructor, E4.1 M2), a comment, are no reads; a closure
# use of the outer $x and an interpolated one are.  A false positive costs a
# re-route or a refusal, a false negative reads the new binding.  RULE 12: an
# initializer the table does not hold dies.
sub _init_reads_scalar {
  my ($self, $init, $name) = @_;
  my @el = grep { ref $_ } @$init;
  return 0 unless @el;
  my $bd = Pl::Binder::for_captures($self, $el[0]);
  my $rg = $bd ? $bd->ord_range($el[0], $el[-1]) : undef;
  die sprintf("PCL internal: the binder holds no record of the initializer of %s at line %s\n",
    $name, $el[0]->line_number // q(?)) unless $rg;
  return $bd->reads_outside(@$rg, $name, $el[0]) ? 1 : 0;
}

# The forward-goto DECL-HOIST selection (#126, shared by the #252 general
# wrap since #2287): the top-level declarations among $stmts that a
# forward-goto catch-wrap may pre-bind as fresh containers in ONE let opened
# around the whole wrap.  Returns the names in source order, or undef when
# any declaration is outside the subset — a `local`, anything but `my`, a
# modified decl, a re-declaration, a promoted file lexical (a DEFVAR: a let
# would rebind the special), a self-reading init, or a name that an EARLIER
# statement of $stmts reads (perl resolves that read to the OUTER variable,
# which the hoisted binding would shadow).  Since #2013 the subset holds
# every `my` NAME LIST and container too (`my ($s) = @_`, `my @l = (1, 2)`,
# `my %h;`): a scalar-only subset made the wrap decline at the level of the
# first goto and open one level down, past the container, where the first
# goto was no longer inside it (ir-spec 6.4 "decided once").
sub _goto_hoist_decls {
  my ($self, $stmts) = @_;
  my (%seen, @hoist);
  for my $i (0 .. $#$stmts) {
    my $st = $stmts->[$i];
    next unless $st->isa('PPI::Statement::Variable')
             || $self->_is_local_stmt($st);
    return undef if $self->_is_local_stmt($st);
    my $kw = $st->schild(0);
    return undef if !$kw || $kw->content ne 'my';
    my $names = $self->_goto_hoist_names($st) or return undef;
    for my $nm (@$names) {
      return undef if $seen{$nm}++ || $self->{_file_lex_renamed}{$nm};
      my $rx = _hoist_reads_rx($nm);
      return undef if grep { $_->content =~ $rx } @$stmts[0 .. $i - 1];
    }
    push @hoist, @$names;
  }
  return \@hoist;
}

# The names ONE `my` declaration statement hoists, or undef when it is
# outside the subset (see _goto_hoist_decls).  A single scalar keeps its
# #126 reading; a name list or a container (Pl::Stmt::multi_decl) is
# hoisted when it carries no modifier, no declarator in its initializer and
# no initializer that reads one of its own names (perl reads the OUTER one
# there: _lower_decl_list's copy dance, which needs its own let).
sub _goto_hoist_names {
  my ($self, $st) = @_;
  my ($nm, $init, $dmc) = $self->_single_scalar_decl($st);
  if ($nm) {
    return undef if $dmc;
    if (defined $init) {
      my (undef, $imod) = _split_modifier($init);
      return undef if defined $imod;
      return undef if join('', map { $_->content } @$init) =~ _reads_name_rx($nm);
    }
    return [$nm];
  }
  my @k = Pl::Stmt::strip_semi($st->schildren);
  my (undef, $kmod) = _split_modifier(\@k);
  return undef if defined $kmod;
  my ($vars, $has_init) = $self->_multi_decl($st, \@k);
  return undef if !$vars || !@$vars;
  if ($has_init) {
    my $eq  = Pl::Stmt::decl_list_view(\@k)->{eq};
    my @rhs = @k[$eq + 1 .. $#k];
    return undef if _elems_declare_at_level(@rhs);
    my $t = Pl::Stmt::joined_text(\@rhs);
    return undef if grep { $t =~ _hoist_reads_rx($_) } @$vars;
  }
  return $vars;
}

# Textual "does this code read the variable NAME" for the hoist's scans: a
# scalar as _reads_name_rx; a container also through its element, slice and
# last-index spellings (`$l[0]`, `@l{…}`, `$#l`, `$h{k}`).  Over-firing only
# declines the hoist (the label's gate then answers), never a wrong binding.
sub _hoist_reads_rx {
  my ($n) = @_;
  my ($sigil, $w) = (substr($n, 0, 1), substr($n, 1));
  return _reads_name_rx($n) if $sigil eq '$';
  my $sub = $sigil eq '@' ? qr/\$\Q$w\E\s*\[|\$#\{?\Q$w\E\b/ : qr/\$\Q$w\E\s*\{/;
  return qr/[\@\%]\Q$w\E\b|$sub/;
}


sub _cond_parts {
  my ($cond) = @_;
  return map { $_->schildren } grep { $_->isa('PPI::Statement') } $cond->children;
}

# Remove the two DECORATIONS a declaration statement may carry between the
# declarator and the rest of the statement, so that every downstream
# decl-shape matcher (_single_scalar_decl / _multi_decl /
# _lead_decl_with_expr_tail / the span and capture scans) sees a plain
# declaration.  One walk, two independent halves:
#
#   (a) the typed-lexical CLASS word — `my Foo $f` → `my $f`, `our Foo $g = …`.
#       In a Variable statement `<my|our|state> <Word> <Symbol>` is
#       unambiguously a typed lexical (the bare Word can only be the class),
#       and it is runtime-inert (v1 discards it too).
#
#   (b) the ATTRIBUTE list — `my $x : shared = 1`, `my ($c,@g,%b) : teapots =
#       …`, `my $x : switch(10,foo(7,3)) : expensive`.  PPI does NOT spell
#       these as Token::Attribute inside a Statement::Variable (it does for
#       subs): they arrive as Operator(':') followed by a run of Words and
#       parenthesised argument Lists, terminated by `=`, `;` or end.
#
# Why (b) must happen HERE and not in a decl matcher: without it the ':' is
# just "some operator after the name", so `my $x : shared = 1;` matched
# _lead_decl_with_expr_tail — the `my VAR <non-'=' tail>` shape — and lowered
# as a bare `my $x` plus the void expression `$x : shared = 1`.  That printed
# an EMPTY $x where perl prints 1: a silent wrong, live in the tree since the
# scalar branch shipped and inherited by the container spelling at s393d.
# One pre-pass fixes every path instead of each matcher growing a ':' case
# (CLAUDE.md 11), and it is also the whole of #314 family F-A2 (op/attrs.t,
# uni/attrs.t — both TRANSPILE-FAIL on `my (…) : teapots = …`).
#
# The DROP is announced, not silent: an attribute on a lexical is never inert
# in perl — it calls MODIFY_<TYPE>_ATTRIBUTES in the declaring package, and
# perl makes it a compile error when nothing handles it.  Ignoring it is
# rule 12's effect-only ANNOUNCE case (the declaration still binds the right
# variable; only the hook does not run), so it says so once per distinct
# attribute per file.  See docs/not-supported.md §"Attributes on variable
# declarations".
sub _strip_decl_decorations {
  my ($self, $doc) = @_;
  for my $v (@{ $doc->find('PPI::Statement::Variable') || [] }) {
    my @k = $v->schildren;
    next unless @k >= 2
      && $k[0]->isa('PPI::Token::Word') && $k[0]->content =~ /^(?:my|our|state)$/;
    # (a) typed-lexical class word
    if (@k >= 3 && $k[1]->isa('PPI::Token::Word') && $k[2]->isa('PPI::Token::Symbol')) {
      $k[1]->remove;
      @k = $v->schildren;
    }
    # (b) attribute list: from the ':' up to (not including) the first token
    # that is neither an attribute nor another ':'.  PCL's PPI hands each
    # attribute over as ONE Attribute token, its argument list inside
    # (`:shared`, `:Foo(bar)`; vendor/PPI, docs/ppi-upstream-bugs.md §8).
    next unless @k >= 3
      && ($k[1]->isa('PPI::Token::Symbol') || $k[1]->isa('PPI::Structure::List'))
      && $k[2]->isa('PPI::Token::Operator') && $k[2]->content eq ':';
    my (@drop, @named);
    for my $t (@k[2 .. $#k]) {
      if ($t->isa('PPI::Token::Operator') && $t->content eq ':') { push @drop, $t; next }
      if ($t->isa('PPI::Token::Attribute')) { push @drop, $t; push @named, $t->content; next }
      last;
    }
    $_->delete for @drop;
    for my $a (@named) {
      next if $self->{_attr_announced}{$a}++;
      warn "PCL: attribute `:$a` on a variable declaration is dropped "
         . "(MODIFY_*_ATTRIBUTES is not called; see docs/not-supported.md)\n";
    }
  }
  return;
}

# The condition `my`s of a while/until that need perl's fresh variable per
# iteration (#3374, #6970): ALL of them but the ones proven to need none, since
# a new container per round costs a tight loop half its time.  Two facts prove
# it: the condition's FIRST act is to assign the name (else a round could see
# the last one's value), and the region's verdict says nothing keeps it --
# VarAnnotator's `kept' for a scalar, `escapes' for an array.  A name with no
# verdict (a hash, a renamed name) is fresh.
sub _cond_mys_fresh {
  my ($cond_s, $names, $vi) = @_;
  my %set = map { $_ => 1 } _cond_leading_my_assign($cond_s);
  return grep {
    my $v = $vi && $vi->{$_};
    !($set{$_} && $v && ($v->{array} ? !$v->{escapes} : defined $v->{kept} && !$v->{kept}));
  } @$names;
}

# The names a condition assigns before it does anything else:
# `(my $x = …)`, `(my ($k, @v) = …)`, `(defined(my $l = …))`, `(!(my $x = …))`.
sub _cond_leading_my_assign {
  my ($e) = @_;
  while ($e) {
    if ($e->isa('PPI::Structure') || $e->isa('PPI::Statement')) { $e = $e->schild(0); next }
    if (($e->isa('PPI::Token::Word') && $e->content eq 'defined')
        || ($e->isa('PPI::Token::Operator') && $e->content =~ /^(?:!|not)$/)) {
      $e = $e->snext_sibling;
      next;
    }
    last;
  }
  return () if !($e && $e->isa('PPI::Token::Word') && $e->content eq 'my');
  my $target = $e->snext_sibling or return ();
  my $op = $target->snext_sibling;
  return () if !($op && $op->isa('PPI::Token::Operator') && $op->content eq '=');
  return $target->content if $target->isa('PPI::Token::Symbol');
  return () if !$target->isa('PPI::Structure::List');
  return map { $_->content } @{ $target->find('PPI::Token::Symbol') || [] };
}

# Scalar names declared by `my` in a condition head (`if (my $x = …)`,
# `while (my $i = …)`, chained `my $x = my $y`, list `my ($p,$q) = …`).  Perl
# scopes such a declaration to the whole construct (condition + branches/body),
# NOT to the enclosing block — so we wrap the lowered construct in a fresh
# `(let ((name (make-p-box nil)) …) …)` that lexically shadows any outer
# same-named var (v2 uses real lexical lets, so shadowing needs no renaming).
# Returns a deduped list of $names.  A `my` nested inside a block/anon-sub in the
# condition is NOT hoisted.  Dies (→ v1) on an array/hash my (needs a container
# init, not a boxed scalar cell).
sub _cond_my_names {
  my ($self, @conds) = @_;
  my (@names, %seen);
  for my $cond (grep { defined } @conds) {
    # a `my` inside a nested block/anon-sub within the condition is skipped
    # (nested => 0).  Scalar ($x) or container (@a / %h) — both scope to the
    # whole construct and are wrapped in a fresh let by _wrap_cond_mys
    # (_fresh_container picks the box/vector/table by sigil).
    for my $d (_decl_syms_under($cond, words => 'my', plain => 1)) {
      next if $seen{$d->[1]->content}++;
      push @names, $d->[1]->content;
    }
  }
  return @names;
}

# THE SCOPE-EXIT CLOSE of a lexical handle (task #2006 (b); ir-spec §6.5;
# Kind-A `fh-scope-close', which `PCL_OPT=none' keeps: it changes WHEN bytes
# reach a file and how many descriptors are open, so it is not an
# optimisation).  @BODY is everything the `p-let' binding @$names covers — the
# declaring statement and the rest of its block — and the names VarAnnotator
# licensed (`fh_close': every use a handle slot or a test, see %FH_SLOT_FN
# there) are closed when that code is left, however it is left:
#   (p-scope-close ($fh) BODY…) = (unwind-protect (progn BODY…) (%p-scope-close $fh))
# The binding's symbol is cl_sym(name), the same one `_decl_fresh' binds.  A
# FILE-level handle is not wrapped: its scope ends at program exit, where every
# handle is flushed already.
sub _fh_scope_close {
  my ($self, $stmt, $vi, $names, @body) = @_;
  my $at = refaddr($stmt);
  my @h = grep { $vi && $vi->{$_} && $vi->{$_}{fh_close_at}{$at} } @$names;
  return @body if !@h;
  my $up = $stmt->parent;
  return @body if !$up || $up->isa('PPI::Document');
  if (!Pl::Passes::enabled('fh-scope-close')) {   # the A/B switch: general form
    return @body if !Pl::Passes::facts_enabled();
    return Pl::Passes::fact('fh-scope-close', 1, ['progn', @body]);
  }
  return Pl::Passes::fact('fh-scope-close', 1,
           ['p-scope-close', ['list', map { cl_sym($_) } @h], @body]);
}

# The statement `undef $fh;' / `undef($fh);' / `$fh = undef;' on a handle the
# licence closes at scope exit: returns its name (the close is emitted ahead of
# the statement), else undef.  VarAnnotator accepts exactly these shapes as
# the licence's `fh-drop' use, and only as a whole statement.
sub _fh_drop_name {
  my ($self, $stmt, $vi) = @_;
  my $name = _fh_drop_stmt_name($stmt, $vi) // return undef;
  return undef if !($vi->{$name}{fh_drop_at}{ refaddr($stmt) });
  return undef if !Pl::Passes::enabled('fh-scope-close');
  my $up = $stmt->parent;
  return undef if !$up || $up->isa('PPI::Document');
  return $name;
}

# The flush FORM emitted ahead of a dropping statement (_blk_tail), else
# undef: the named variable's (_fh_drop_flush_var) or, for a container
# cleared through a reference, its referent's (_fh_drop_deref_flush).
sub _fh_drop_flush_form {
  my ($self, $stmt, $vi) = @_;
  if (my $sym = _fh_drop_stmt_sym($stmt)) {
    my $cl = $self->_fh_drop_flush_var($sym, $stmt, $vi) // return undef;
    return ['p-flush-dropped-handle', $cl];
  }
  return $self->_fh_drop_deref_flush($stmt, $vi);
}

# A container cleared THROUGH A REFERENCE (#5407): `%$r = ();` `@$r = ();`
# `undef %$r;` `undef @$r;` and the block spellings `%{$r} = ();` `@{
# $self->{l} } = ();` `@{ $h{l} } = ();`.  What is dropped is the REFERENT's
# contents, so the flush reads the reference and never dereferences it: the
# scalar holding it is peeked (p-flush-dropped-handle on that variable -- a
# hash / array is walked one level; nothing vivified, no strict-refs death,
# no FETCH), or the ONE element holding it (p-flush-dropped-slot: the slot as
# stored, %p-flush-dropped-elem).  The statement's own store then evaluates
# its operand as before, so an element's KEY is read twice and only an atom
# key (a literal, a variable) is taken.  Any other operand -- a call (`%{ f()
# } = ()`: still called once), a chain, a glob -- flushes nothing
# (docs/not-supported.md ns-escaping-filehandle).
sub _fh_drop_deref_flush {
  my ($self, $stmt, $vi) = @_;
  my (undef, $opnd) = _fh_drop_stmt_deref($stmt) or return undef;
  my @in = ($opnd);
  if ($opnd->isa('PPI::Structure::Block')) {
    my @st = $opnd->schildren;
    return undef unless @st == 1 && $st[0]->isa('PPI::Statement');
    @in = _strip_semi($st[0]->schildren);
  }
  if (@in == 1 && $in[0]->isa('PPI::Token::Symbol') && $in[0]->content =~ /^\$/) {
    my $cl = $self->_fh_drop_flush_var($in[0], $stmt, $vi) // return undef;
    return ['p-flush-dropped-handle', $cl];
  }
  return undef unless Pl::Stmt::one_level_elem(\@in)
    && $vi && Pl::Passes::enabled('fh-scope-close');
  my $place = $self->_lower_expr(\@in, $stmt);
  return undef unless _drop_place_p($place) && !ref($place->[2]);
  return ['p-flush-dropped-slot', $place];
}

# The same three statement shapes on a LEXICAL SCALAR the licence does not
# cover (task #4794): the CL form of the variable SYM, for the flush of an
# escaped output handle the old value may be (ir-spec §6.5b) -- at file level
# too, where the licence closes nothing.  Gated with the licence:
# `fh-scope-close' is the family that decides WHEN bytes reach a file (kept
# under PCL_OPT=none).
sub _fh_drop_flush_var {
  my ($self, $sym, $stmt, $vi) = @_;
  my $name = $sym->content;
  # A scalar, or (#5354) a whole HASH / ARRAY dropped by `undef` / `= ()`:
  # the flush walks its direct elements (%p-flush-dropped-value).
  return undef if $name !~ /^[\$\@%]/ || $name eq '@_';
  return undef if !($vi && Pl::Passes::enabled('fh-scope-close'));
  return cl_sym($name) if $vi->{$name};
  # A lexical this unit does not declare -- a file-level (or enclosing sub's)
  # `my` / `state` a sub or closure CAPTURES (#5128): the BINDER's answer for
  # the name at the statement, wherever it was declared.  Its form is the one
  # an ordinary read of the token lowers to (a promoted file lexical may be
  # spelled `$main::x` by the block-package requalifier, which is
  # `main::$x`); a form that is not a plain variable is no flush.
  my $kind = $self->_scalar_binding_kind($sym) // return undef;
  if ($kind eq 'lexical') {
    my $form = $self->_lower_expr([$sym], $stmt);
    return ref($form) ? undef : $form;
  }
  # A PACKAGE variable (#5254): an `our` alias, a qualified `$Foo::fh`, a
  # `use vars` / undeclared global, a `local`ized one -- its STORAGE form, the
  # one the `local` plan reads (_local_var_cl); a foreign runtime global's
  # resolver form is no plain variable, so no flush.  The core's special
  # variables (`$@` `$_` `$/` `$!` `$0`, the sort pair: the partition's
  # exception set) are no user's handle holder and keep their emission.  In a
  # STRING EVAL an unqualified free name may be the caller's lexical (a thunk
  # parameter): that is the eval's edge (#5255), no flush here.
  return undef if $self->eval_mode && $name !~ /::/;
  my $cl = $self->_local_var_cl($name);
  return undef if !_drop_holder_cl_p($cl)
               || defined Pl::ExprToCL::_foreign_runtime_global_form($name);
  return $cl;
}

# How the binder resolves the scalar token $sym at that point: 'lexical' -- a
# PAD variable: a `my` / `state` binding wherever declared, a signature
# parameter, or (in eval text) the eval SITE's lexical (#5255, s543k: kind
# `outer`, the capture alist's key -- the thunk parameter bound to the
# caller's own container); 'package' -- an `our` alias or no binding at all
# (a package global, #5254); undef -- no binder, a special or a lexical sub
# (no flush).  The kind set is closed: an unknown one dies naming it (rule 12).
my %FLUSH_BINDING_KIND = (my => 'lexical', state => 'lexical', param => 'lexical',
                          outer => 'lexical', our => 'package', global => 'package',
                          special => undef, lexsub => undef);
sub _scalar_binding_kind {
  my ($self, $sym) = @_;
  my $bd = Pl::Binder::for_captures($self, $sym) or return undef;
  my $b  = $bd->binding_of($sym) or return 'package';
  my $k  = $b->{kind} // '(none)';
  die "PCL internal: the drop flush met binding kind `$k` for "
    . $sym->content . " (no answer for it)\n" if !exists $FLUSH_BINDING_KIND{$k};
  return $FLUSH_BINDING_KIND{$k};
}

# `undef $x;' / `undef($x);' / `$x = undef;' as a whole statement, $x a
# lexical VarAnnotator tracks: its name, else undef.  ONE reading of the
# shape (_fh_drop_stmt_sym) for the close (_fh_drop_name) and the flush
# (_fh_drop_flush_var).
sub _fh_drop_stmt_name {
  my ($stmt, $vi) = @_;
  return undef if !$vi;
  my $sym = _fh_drop_stmt_sym($stmt) // return undef;
  return $vi->{ $sym->content } ? $sym->content : undef;
}

# Is the lowered element store FORM one p-flush-dropped-store knows (#5405):
# (setf|p-setf (p-gethash|p-aref|p-gethash-deref|p-aref-deref C K ...) V),
# the container C a plain variable (an atom: read again by the store, never
# re-evaluated as an expression)?  The STORE OPERATOR says nothing about the
# holder (a let-bound hash takes `setf', a promoted file lexical, an `our' or
# a qualified global `p-setf': the s543m review's F1), so both are taken; the
# holder question is _drop_holder_cl_p's, the one the clear's flush asks.
my %DROP_STORE_ACC = ('p-gethash' => 'agg', 'p-aref' => 'agg',
                      'p-gethash-deref' => 'deref', 'p-aref-deref' => 'deref');
sub _drop_store_form_p {
  my ($form) = @_;
  return 0 unless ref($form) eq 'ARRAY' && @$form == 3 && !ref($form->[0])
    && ($form->[0] eq 'setf' || $form->[0] eq 'p-setf');
  return _drop_place_p($form->[1]);
}

# Is $place an element place the drop flush reads -- (ACC C K ...), ACC one of
# the four accessors above, C a plain variable and a holder (below)?  ONE
# answer for the store's flush (_drop_store_form_p) and the dereferenced
# clear's (_fh_drop_deref_flush, #5407).
sub _drop_place_p {
  my ($place) = @_;
  return 0 unless ref($place) eq 'ARRAY' && @$place >= 3 && !ref($place->[0]);
  my $kind = $DROP_STORE_ACC{ $place->[0] } or return 0;
  my $c = $place->[1];
  return 0 unless !ref($c) && $c =~ /^(?:[\w|]+::)?\|?[\$\@%]/;
  # An aggregate's own element: the aggregate is the holder.  A -deref store's
  # container is the SCALAR holding the reference (`$_->{fh} = undef' in a
  # loop is ordinary): only the aggregate kinds ask the holder question.
  return ($kind eq 'deref' || _drop_holder_cl_p($c)) ? 1 : 0;
}

# Is the variable CL form $cl a holder the drop flush reads (#5254 #5354
# #5405)?  A plain variable that is no core special (`%ENV' `%SIG' `%INC'
# `@ARGV' `@_' `$_' ...: the partition's exception set, no user's handle
# holder, keep their emission).  ONE answer for the clear's flush
# (_fh_drop_flush_var) and the element store's (_drop_store_form_p).
sub _drop_holder_cl_p {
  my ($cl) = @_;
  return (!ref($cl) && $cl !~ /[\s()]/ && !Pl::GlobalPartition::is_exception_global($cl)) ? 1 : 0;
}

# The variable token of the statement shapes above, else undef.
sub _fh_drop_stmt_sym {
  my @op = _fh_drop_stmt_operand(@_);
  return (@op == 1 && $op[0]->isa('PPI::Token::Symbol')) ? $op[0] : undef;
}

# A DEREFERENCED container's operand of the same shapes (#5407): the Cast
# (`%` / `@`) and the Symbol or Block after it -- `undef %$r;`, `@{$r->{l}}
# = ();` -- else ().
sub _fh_drop_stmt_deref {
  my @op = _fh_drop_stmt_operand(@_);
  return () unless @op == 2 && $op[0]->isa('PPI::Token::Cast')
    && $op[0]->content =~ /\A[\@%]\z/
    && ($op[1]->isa('PPI::Token::Symbol') || $op[1]->isa('PPI::Structure::Block'));
  return @op;
}

# The OPERAND tokens of a dropping statement, else () -- ONE reading of the
# shapes for the named variable (_fh_drop_stmt_sym) and the dereferenced
# container (_fh_drop_stmt_deref):
#   `undef X;' / `undef(X);'  -- X a variable, a cast container;
#   `X = undef;'              -- X one variable token;
#   `X = ();'                 -- a container CLEARED (#5354, #5407): X a `%' /
#     `@' variable or a `%' / `@' cast; the flush reads the old contents (one
#     level, +p-flush-walk-limit+ elements) before the store.
sub _fh_drop_stmt_operand {
  my ($stmt) = @_;
  return () if ref($stmt) ne 'PPI::Statement';
  my @k = _strip_semi($stmt->schildren);
  if (@k >= 2 && $k[0]->isa('PPI::Token::Word') && $k[0]->content eq 'undef') {
    my @arg = @k[1 .. $#k];
    @arg = map { $_->isa('PPI::Statement') ? $_->schildren : $_ } $arg[0]->schildren
      if @arg == 1 && $arg[0]->isa('PPI::Structure::List');
    return @arg;
  }
  return () unless @k >= 3 && $k[-2]->isa('PPI::Token::Operator') && $k[-2]->content eq '=';
  my @lhs = @k[0 .. $#k - 2];
  return @lhs if @lhs == 1 && $k[-1]->isa('PPI::Token::Word') && $k[-1]->content eq 'undef';
  return () unless $k[-1]->isa('PPI::Structure::List') && !$k[-1]->schildren;
  return @lhs if @lhs == 1 && $lhs[0]->isa('PPI::Token::Symbol') && $lhs[0]->content =~ /^[\@%]/;
  return @lhs if @lhs == 2 && $lhs[0]->isa('PPI::Token::Cast');
  return ();
}

# The CONDITION-my half of the same licence: which handles declared in the
# condition(s) of if/unless/while/until compound $stmt are licensed?  Returns
# one [name, hidden-cell symbol, key] per handle; the key is what
# _fh_late_store looks up when the construct's own `let' is built, so a
# nested construct declaring the same name never takes the outer's cell.
sub _fh_cond_late {
  my ($self, $stmt, $vi) = @_;
  return () if !($vi && $stmt->isa('PPI::Statement::Compound'));
  my $up = $stmt->parent;
  return () if !$up || $up->isa('PPI::Document');
  my ($kw) = grep { $_->isa('PPI::Token::Word') } $stmt->schildren;
  return () if !($kw && $kw->content =~ /^(?:if|unless|while|until)$/);
  my @conds = grep { $_->isa('PPI::Structure::Condition') } $stmt->schildren;
  my @at = map { refaddr($_) } grep { $_->isa(q{PPI::Statement}) } map { $_->schildren } @conds;
  my @h = grep { my $v = $vi->{$_}; $v && grep { $v->{fh_close_at}{$_} } @at }
           $self->_cond_my_names(@conds);
  return () if !@h || !Pl::Passes::enabled('fh-scope-close');
  return map { [$_, '--pcl-fh-late--' . $self->{_if_ret_counter}++,
                refaddr($stmt) . "\0" . $_] } @h;
}

# Inside the construct's condition-my `let': store each licensed handle box
# into the enclosing block's hidden cell (see _fh_cond_late), ahead of FORM.
sub _fh_late_store {
  my ($self, $stmt, $form, @names) = @_;
  my @set = map { ['setf', $_->[1], cl_sym($_->[0])] }
            grep { defined }
            map { $self->{_fh_late}{ refaddr($stmt) . "\0" . $_ } } @names;
  return @set ? ['progn', @set, $form] : $form;
}

# Wrap a lowered construct FORM in a fresh let binding boxed cells for the
# condition-declared @names (empty → FORM unchanged).
sub _wrap_cond_mys {
  my ($self, $form, @names) = @_;
  return $form unless @names;
  return _decl_let([map { _decl_fresh($_) } @names], $form);
}

# ============================================================ seam census
# (docs/v2-transfer-plan.md T0.2, retargeted s411/Phase A.)  Under
# PCL_V2_SEAM_CENSUS=1, count every expression the one generator lowers and
# every STATEMENT that still goes to v1's statement layer whole, keyed by
# construct, and dump a TSV block to STDERR at the end of parse().  The
# statement histogram is the E5.3 port worklist (docs/plan-one-compiler-s411.md
# §4.1); the raw-residue census that says which SUBTREES still print as v1
# text is PCL_E2_RAW_CENSUS (Pl::CLForm::_raw_census).  Zero cost when the
# env var is unset.  (The per-node "blame frontier" that ranked ExprToCL2's
# porting worklist went with ExprToCL2.)

sub _seam_census { $ENV{PCL_V2_SEAM_CENSUS} ? 1 : 0 }

sub _seam_note_stmt {
  my ($self, $stmt) = @_;
  (my $class = ref $stmt) =~ s/^PPI::Statement(?:::)?//;
  $class = 'Plain' if $class eq '';
  my @k = $stmt->schildren;
  my $head = (@k && $k[0]->isa('PPI::Token::Word')) ? ':' . $k[0]->content : '';
  $self->{_seam_stmt}{"$class$head"}++;
}

# One expression through the generator; keyed by its first significant
# token so the histogram still says what SHAPES the corpus is made of.
sub _seam_note_expr {
  my ($self, $parts) = @_;
  $self->{_seam_expr}++;
  my $t = $parts->[0];
  my $desc = !ref $t ? '(?)'
           : $t->isa('PPI::Token::Word')     ? 'word:' . $t->content
           : $t->isa('PPI::Token::Symbol')   ? 'sym:' . substr($t->content, 0, 1)
           : $t->isa('PPI::Token::Magic')    ? 'magic:' . $t->content
           : $t->isa('PPI::Token::Operator') ? 'op:' . $t->content
           : do { (my $s = lc ref $t) =~ s/^ppi::(?:token::|structure::)?//; $s =~ s/::/-/g; $s };
  $self->{_seam_expr_head}{$desc}++;
}

sub _seam_census_dump {
  my ($self) = @_;
  my $tag = $self->has_source_name ? $self->source_name
          : $self->has_filename    ? $self->filename : '-';
  print STDERR join("\t", 'pcl-seam', 'totals', $tag,
                    'expr='      . ($self->{_seam_expr} // 0),
                    'seam-stmt=' . _hist_total($self->{_seam_stmt})), "\n";
  # `local-structured`: the `local` statements lowered as trees (s533c), by
  # Pl::Stmt::local_shape sub-kind -- no longer seam statements.
  for my $cat (qw(stmt head local-structured)) {
    my $h = { stmt => $self->{_seam_stmt}, head => $self->{_seam_expr_head},
              'local-structured' => $self->{_seam_local} }->{$cat} or next;
    print STDERR join("\t", 'pcl-seam', $cat, $_, $h->{$_}), "\n"
      for sort { $h->{$b} <=> $h->{$a} || $a cmp $b } keys %$h;
  }
}

sub _hist_total { my ($h) = @_; my $n = 0; $n += $_ for values %{ $h // {} }; return $n }

1;
