# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::VarAnnotator;

# VarAnnotator — Gate-1 "may this my-scalar leave the box?" for the v2
# pipeline.  Conservative: any doubt → boxed (byte-identical semantics).
# Full design: docs/type-flow-and-codegen-plan.md §(s)/(e).
#
#   my $vi = Pl::VarAnnotator->analyze(\@stmts, $params, $known_subs, $host);
#   $vi->{'$sum'}{unboxable}   # 1 → emit raw let + setf; writes proven arith
#
# The tree annotator (_analyze_tree) is the ONLY annotator.  It became the
# default at W12 (s276); the s272 name-keyed TEXT-SCAN prototype
# (_analyze_text) survived behind two fallbacks — "the tree walk died" and
# "no $host" — until #303/s393 measured BOTH at ZERO over all three
# populations (111-file corpus, 138-file Pl/t gate, full perl-tests sweep)
# and deleted it; those two paths now die (see analyze).  What stayed is
# the reading of a statement no tree walk could parse: placed_names
# (TokenUtils) over its tokens.
# (PCL_W12_OLD=1 went in s277, PCL_W12_DIFF's dual-run in s393.)
#
#   _analyze_tree — the W12 annotator: per-statement parse_expr_to_tree
#     (the same OpcodeTree ExprToCL consumes) + a structural event walk.
#     Event vocabulary per name (docs/v2-completion-plan.md §W12):
#       write            statement-root `$x = RHS` — the ONE shape Parser2
#                        lowers natively (raw `setf` / let-init), so it is not
#                        a boxing event; only its RHS shape is checked
#       write-embedded   any deeper `=` (chained, in args, in conditions) or
#                        any write inside an expression-embedded block
#                        (do/map/grep/eval{}): these lower through the v1 seam
#                        as `(p-my-= …)` = box-set, which CANNOT store to a
#                        raw slot → the name must stay boxed.  The text scan
#                        missed this class entirely — three live v2
#                        miscompiles found while designing W12:
#                          $x = $y = 5;              ($y raw → box-set no-op)
#                          my $z = do { $x = 5 };
#                          map { $x = $y * 2 } @l;
#       write-cond       root write under a statement modifier (D12): the
#                        native setf path requires !$mod → seam → boxed
#       write-compound   ALL compound assigns incl. bitwise/string-bitwise (D24)
#       write-incdec     ++/-- either side (also covers ++($x=5) via subtree)
#       write-list       any `=` whose LHS is not a plain $scalar/element (D11)
#       write-deref-viv  the SCALAR ROOT of an element write through a deref
#                        chain ($r->{A}[0] = …): autovivification writes the
#                        new container back into $r's box.  Every write arm
#                        routes its lvalue through _tw_mark_lvalue, which is
#                        the ONE place that knows a subscript is a READ (#995)
#       ref-taken        \$x — marking the WHOLE `\` operand subtree also
#                        covers \substr($x…)/\vec/\pos, paren-less too (D15/D25)
#       regex-target     `$x =~ …` / `!~` (s///, tr///, m//g pos)
#       local            from parse_expr_to_tree's declarations list
#       pos-arg          pos($x)
#       mutating-builtin-arg   chomp/chop/undef/read/sysread/recv arg; also
#                              4-arg substr($x,…) (in-place replace — a hole
#                              the text scan never covered)
#       handle-viv-arg   open/opendir/sysopen/pipe/socket/socketpair/accept (D26)
#       foreach-alias    foreach loop variable (my and plain)
#       deref-of-unwritten  (a VERDICT reason, not a walk event — #2341) the
#                        name is the BASE of a dereference (`@$x`, `%$x`,
#                        `$$x`, `$#$x`, `$x->[`/`->{`, `@$x[…]`, "@$x") and
#                        is NEVER WRITTEN in the region.  Such a slot can
#                        hold nothing but undef at the deref, which is
#                        exactly a vivification TARGET — and a raw slot has
#                        no place to vivify into (`my $u; push @$u, 1`
#                        died).  Boxing it costs nothing: its first deref
#                        makes it a reference, i.e. a box, anyway.  The
#                        walk records the fact in `deref_base`; the verdict
#                        turns it into this reason only when _name_touched
#                        says there is no write of any kind (a WRITTEN
#                        scalar keeps its verdict — the s473b trap: boxing
#                        every chain root cost Text::CSV_PP +97 %).
#     Region facts (not per-event): string-eval reachability = an `eval` WORD
#     token (comments/string innards no longer false-fire — the flagship win);
#     nested-sub capture = $names inside anon-sub blocks, from Symbol tokens
#     plus interpolatable-quote innards, skipping comments.
#     Statements whose parse dies are read from their TOKENS instead
#     (TokenUtils::placed_names), a bare `$x =` included (the tree normally
#     owns write classification).
#
# Runtime switch (bring-up history: docs/v2-completion-plan.md §W12):
#   PCL_B_DEBUG=1      = one B-DEBUG line per name with its verdict, coerce
#                        class, strbuf flag and the reasons that boxed it
#                        (the reasons are only STORED in the verdict hash
#                        under this switch — nothing else reads them)
#
# Unboxable requires ALL of:
#   - declared exactly once in the region as a single `my $x` (shadowing → box)
#   - no boxing event (list above), not referenced in a nested sub block,
#     no string `eval` in the region (session-250 lexical capture)
#   - the decl init and EVERY statement-root `$x = RHS;` write are
#     RAW-VALUE-shaped: at least one top-level %ARITH_OP operator (every such
#     p-op coerces its operands — boxes, strings, sub results — and returns a
#     raw CL number or string), or a single bare number/string literal.
#     A bare `$y` or bare `f()` could alias/return a box.

use v5.30;
use strict;
use warnings;

use Scalar::Util qw(refaddr);

use Pl::PExpr ();
use Pl::Passes ();
use Pl::Place ();
use Pl::InterpScan ();
use Pl::Binder ();
use Pl::Stmt ();

# Operators whose p-functions return raw CL values (number / string / 1-or-"").
my %ARITH_OP = map { $_ => 1 } qw(+ - * / % ** < > <= >= == != <=>
                                  . eq ne lt gt le ge cmp !);

# Split of %ARITH_OP by the VALUE FAMILY of the op's result: a NUMERIC-valued
# write can never seed magical string increment, so a var whose every write is
# num-family may take root `$x++`/`$x--` statements raw (the A-num regime,
# task #62).  Comparisons and `!` return 1/"" — perl's `""++` is numeric (1),
# so they count as num.  String-family: `.` and the string comparisons.
my %NUM_OP = map { $_ => 1 } qw(+ - * / % ** < > <= >= == != <=> !);

# Coercing compound assigns by stored-value family (see %RAW_COMPOUND below).
# The bitwise trio &= |= ^= is 'str': perl dispatches & | ^ to STRING bitwise
# when both operands are strings, so their result is not provably numeric.
my %NUM_COMPOUND = map { $_ => 1 } qw(+= -= *= /= %= **= <<= >>=);

# The events that write a name's own slot and hand the variable to nobody (the
# `kept' verdict, #6970).  A reason missing here counts as a hold.
my %OWN_SLOT_EV = map { $_ => 1 }
  qw(write-embedded write-cond write-compound write-incdec write-list
     write-deref-viv regex-target mutating-builtin-arg handle-viv-arg pos-arg);

my %COMPOUND_ASSIGN = map { $_ => 1 }
  Pl::PExpr::TokenUtils::compound_assign_ops();   # #140: the one set

# Compound assigns whose macro COERCES the stored value (the new value is an
# operator result — a raw number or string, never a box), so a statement-root
# `$x OP= RHS;` may store to a RAW slot via the macro's -raw twin
# (docs/raw-numeric-verdict.md, task #62 step 1).  ||= &&= //= are absent:
# they store the RHS value unchanged, which may be/alias a box.  Values are
# the runtime raw-twin macro names; Parser2's native lowering consults this
# same table via raw_compound_macro() — one definition of "raw-storable
# compound op".
my %RAW_COMPOUND = (
  '+='  => 'p-incf-raw',         '-='  => 'p-decf-raw',
  '*='  => 'p-*=-raw',           '/='  => 'p-/=-raw',
  '%='  => 'p-%=-raw',           '**=' => 'p-**=-raw',
  '.='  => 'p-.=-raw',           'x='  => 'p-str-x=-raw',
  '&='  => 'p-bit-and=-raw',     '|='  => 'p-bit-or=-raw',
  '^='  => 'p-bit-xor=-raw',     '<<=' => 'p-<<=-raw',
  '>>=' => 'p->>=-raw',          '&.=' => 'p-str-bit-and=-raw',
  '|.=' => 'p-str-bit-or=-raw',  '^.=' => 'p-str-bit-xor=-raw',
);

sub raw_compound_macro { $RAW_COMPOUND{ $_[0] } }

# THE APPEND SPELLING `$s = $s . REST;` (s494p, task #2098 member 3).  perl
# compiles it to the same in-place concatenation as `$s .= REST`, so on a
# str-buffer slot it IS the append — without this, `for … { $s = $s . "ab" }`
# stayed quadratic (200k appends 24 s) while the `.=` spelling of the same
# loop is linear.  ONE predicate, asked by BOTH halves over the same
# statement tokens: this walk counts the write as a `.=` (the str-buffer
# licence input), Parser2 emits %pcl-str-append for it when — and only when —
# the verdict licensed the slot; an unlicensed slot keeps its ordinary
# assignment, so an object / tied / overloaded `$s` is never reached.
#
# REST must bind TIGHTER than `.` at depth 0, or the statement is not
# `$s . (REST)`: `$s = $s . $a + 1` is `($s . $a) + 1`, and `$s = $s . "a" .
# $obj` calls an overloaded `.` in a different order.  Only the ops above the
# additive level are accepted; anything else (another `.`, `+`, a comma, `?:`)
# declines, which is the safe direction.  Returns REST's tokens, or ().
#
# THE INTERPOLATED SPELLING `$s = "${s}REST";` (#6782) is the same append: a
# `"..."` / `qq{...}` whose FIRST part is exactly the scalar `$s` (`$s` or
# `${s}`; Pl::InterpScan decides, so never `$s[..]`, `$s{..}`, `$s->[..]`,
# `$s::x`) with something after it -- `"$s"` alone is a stringification.
# Returns the string token itself; Parser2::_append_form takes the first
# piece off its lowered form.
my %APPEND_REST_OK = map { $_ => 1 } qw(x * / % ** -> =~ !~);
sub append_rest {
  my ($parts) = @_;
  my @p = grep { $_->significant } @$parts;
  if (my $str = _append_interp(@p)) { return ($str) }
  return () if @p < 5;
  my ($l, $eq, $r, $dot, @rest) = @p;
  return () if !($l->isa('PPI::Token::Symbol') && $l->content =~ /^\$\w+$/
    && $eq->isa('PPI::Token::Operator') && $eq->content eq '='
    && $r->isa('PPI::Token::Symbol') && $r->content eq $l->content
    && $dot->isa('PPI::Token::Operator') && $dot->content eq '.');
  # `$s = $s . $x[0]` — a subscript after `$s` would make $r an element read
  # of `@s`, not the scalar; PPI hands that over as a Symbol + Subscript, so
  # $dot is then not the operator and the test above already declined.
  pop @rest if @rest && $rest[-1]->isa('PPI::Token::Structure')
            && $rest[-1]->content eq ';';
  return () if !@rest;
  for my $t (@rest) {
    return () if $t->isa('PPI::Token::Operator') && !$APPEND_REST_OK{ $t->content };
    return () if ($t->isa('PPI::Token::Word') && $t->content =~ /^(?:and|or|xor|not)$/)
              || Pl::PExpr::Config::is_statement_modifier_word($t);
  }
  return @rest;
}

# The string token of `$s = "${s}REST"` (append_rest), or undef.
sub _append_interp {
  my @p = @_;
  pop @p if @p && $p[-1]->isa('PPI::Token::Structure') && $p[-1]->content eq ';';
  return undef if @p != 3;
  my ($l, $eq, $str) = @p;
  return undef if !($l->isa('PPI::Token::Symbol') && $l->content =~ /^\$(\w+)$/);
  my $name = $1;
  return undef if !($eq->isa('PPI::Token::Operator') && $eq->content eq '='
    && ($str->isa('PPI::Token::Quote::Double') || $str->isa('PPI::Token::Quote::Interpolate')));
  my $text = $str->string;
  my $ev   = Pl::InterpScan::scan_one($text, 0) or return undef;
  return undef if $ev->{sigil} ne '$' || ($ev->{form} ne 'plain' && $ev->{form} ne 'braced')
    || $ev->{name} ne $name || @{ $ev->{chain} || [] } || $ev->{postderef}
    || $ev->{span}[1] >= length $text;
  return $str;
}

# The compound ops whose RAW twin HONOURS the `:numeric' marker — i.e. the
# ones whose runtime template threads `numericp` into %compound-arith-form
# (task #1183).  Kept here, beside %RAW_COMPOUND, because it is the same kind
# of fact and one table drifting from the other is how `$obj *= 3` lost its
# dispatch in the first place.  `/=` and `**=` delegate to p-/ / p-** (they
# have no guard of their own to drop); the string and bitwise ops are not
# numeric.
my %NUMERIC_MARKER_OP = map { $_ => 1 } qw(+= -= *= %=);
sub numeric_marker_op { $NUMERIC_MARKER_OP{ $_[0] } }

# --- B-regime use-classification tables (docs/raw-numeric-verdict.md, the
# scan-licensed freeze verdicts, task #62).  WHITELISTS: a read of a plain
# $scalar is classified by the operator/position that consumes it; any read
# not proven by a table is 'opaque' and disqualifies both verdicts.
# TYPE-SENSITIVE ops are deliberately absent — freezing would flip a runtime
# dispatch: `& | ^` (string bitwise when both operands are strings), range
# `..` endpoints (magical string range), unary minus ("-abc" string
# negation), `//` (a DEFINED-ness test — frozen undef becomes defined 0/"").
my %USE_NUM_OP = map { $_ => 1 } qw(+ - * / % ** == != < <= > >= <=> << >>);
my %USE_STR_OP = map { $_ => 1 } qw(. eq ne lt gt le ge cmp);
# Truthiness pass-through: operands of these are truth-TESTED when the whole
# expression sits in boolean context; outside bool context their value
# escapes to the consumer → opaque.
my %USE_BOOL_THROUGH_OP = map { $_ => 1 } qw(&& || and or);

# The element/slice access node types.  Every one of them has the shape
# [BASE, SUBSCRIPT...]: the base is the container (or the chain below it) and
# everything after it is a subscript expression.  The VALUE is the use class
# the subscript position licenses — a hash SUBSCRIPT is stringified into a
# key, an array SUBSCRIPT is numified into an index — because that is the
# same fact, and keeping it in two tables is how the two disagreed: until
# s469bh only h_acc/a_acc classified their subscripts and the other six fell
# through to the generic "opaque" tail, so `$r->{$k}` could not give `$k` the
# B-regime string freeze that `$h{$k}` gives it although both stringify the
# key identically (task #1056).  `%a[…]` and `%h{…}` (the kv slices) take
# their bracket's class like the plain slices do.
my %ACCESS_NODE = (h_acc          => 'strkey', a_acc          => 'num',
                   h_ref_acc      => 'strkey', a_ref_acc      => 'num',
                   slice_h_acc    => 'strkey', slice_a_acc    => 'num',
                   kv_slice_h_acc => 'strkey', kv_slice_a_acc => 'num');

# The four ELEMENT access types (no slices) — the shapes whose CONTAINER
# ExprToCL::_viv_container_form marks `p-viv-container` (task #1241), so that
# a READ through them vivifies exactly as a write does.  Kept beside
# %ACCESS_NODE, whose keys it is a subset of, so the two readings stay
# visibly in step: if the emitter ever widens to the slice spellings this
# table widens with it, or a raw slot is left holding a vivification.
my %VIV_CONTAINER_NODE = map { $_ => 1 } qw(h_acc a_acc h_ref_acc a_ref_acc);

# Builtin funcall arg licensing: name => 'str-all' (every non-filehandle arg
# is a stringify use: print/say/join) or [per-position class] (undef slots =
# opaque).  Args of every OTHER callee are opaque — the value escapes.
# substr appears rvalue-3-arg here; the mutating 4-arg form is already
# vetoed via mutating-builtin-arg.  sprintf/printf license only the FORMAT
# (arg values depend on the format string, which this pass does not read).
#
# `length` HAS ITS OWN CLASS, `strlen`, and it is the one string-position
# builtin that does (task #1847).  `str` says two things at once — the value
# is STRINGIFIED, and the use CANNOT OBSERVE UNDEF — and for `length` only the
# first is true: perl's `length(undef)` is UNDEF (since 5.12), so `defined
# length $x`, `length($x) // $d` and a list-context `(length $x)` all see the
# difference the B-regime freeze erases when it turns an undef initialiser
# into "".  `my $v = -d "/nope"; defined(length($v))` answered DEFINED here
# and undef in perl.  PROBED, the whole table at once: `length` is the ONLY
# member that answers undef for an undef argument — lc/uc/lcfirst/ucfirst/
# substr/sprintf give "", ord/hex/oct/index2/split give 0, index/rindex give
# -1.  A family of one.
#
# WHY A CLASS AND NOT SIMPLY ITS ABSENCE.  Two licences read these classes and
# they are not the same question.  The B-regime `:str` FREEZE stores a raw
# string in place of the box, so an undef initialiser is lost — `length` must
# not license it.  The `str-buffer` licence (_mark_strbuf) is given only when
# the variable's ONLY write op is `.=`, and `.=` on a defined string keeps it
# defined, so the buffer holds a real string from its first append on and
# `length` sees exactly what perl sees.  Making `length` opaque killed the
# second along with the first, and the cost is not marginal: MEASURED, 200,000
# appends in `my $s=""; $s .= "x"; length($s)` went from 0.19 s to 7.66 s
# (40x, and QUADRATIC — the bench's 20 M-append `strcat` row did not finish).
# The residue this left (a buffer whose `.=` never runs AND whose initialiser
# is undef answered `length` 0) is closed since #2880: an undef start is the
# zero-capacity buffer, and p-length answers undef for it.
my %USE_FN = (
  print   => 'str-all',  say => 'str-all',  join => 'str-all',
  length  => ['strlen'], lc  => ['str'],    uc   => ['str'],
  lcfirst => ['str'],    ucfirst => ['str'],
  ord     => ['str'],    hex => ['str'],    oct  => ['str'],
  index   => ['str', 'str', 'num'],
  rindex  => ['str', 'str', 'num'],
  substr  => ['str', 'num', 'num'],
  split   => [undef, 'str', 'num'],
  printf  => ['str'],    sprintf => ['str'],
);

# `utf8::encode`/`decode`/`upgrade`/`downgrade` are CORE perl functions that
# modify their argument IN PLACE (perlfunc/utf8), so they belong in this table
# for exactly the reason `chomp` does — not module behaviour (CLAUDE.md 9a):
# the qualified spelling IS the name perl gives them, and the Word token's
# content is what this table is keyed on.  Without the mark the argument stays
# a RAW SLOT and the runtime gets a value it cannot write back through, which
# is why the stubs could never have worked (#1221).
my %MUTATING_FN   = map { $_ => 1 } qw(chomp chop undef read sysread recv
                                       utf8::encode utf8::decode
                                       utf8::upgrade utf8::downgrade);

my %HANDLE_VIV_FN = map { $_ => 1 } qw(open opendir sysopen pipe socket
                                       socketpair accept);
# THE HANDLE LICENCE (task #2006 (b), Kind-A `fh-scope-close`; ir-spec §6.5).
# A `my $fh` declared inside `open(my $fh, …)` whose EVERY occurrence in the
# region is a use of the handle that cannot keep it alive is closed when its
# block exits, as perl closes it.  The walk classifies each occurrence with the
# same use-class mechanism the B-regimes read, in three classes of its own —
# none of which any other verdict accepts, so for them each is `opaque':
#   fh-open   the handle slot of `open' itself (the declaring site)
#   fh        the handle slot of a core I/O builtin: print/printf/say's
#             filehandle (both spellings), `<$fh>', and the FIRST argument of
#             %FH_SLOT_FN below
#   defined   the argument of `defined' (a test, like `bool')
# `bool' (a truth test) is the fourth accepted class.  EVERYTHING else is an
# escape — DEFAULT DENY: a `return $fh', an assignment from or to it, `\$fh',
# `*$fh', an argument of any other callee (a method call ON it included),
# `select($fh)' (it RETAINS the handle, probed), interpolation, a nested sub
# (named or anonymous) naming it or a string eval IN ITS SCOPE, a `goto &sub'
# anywhere in the region.  Unlike every other verdict here it is per
# DECLARATION, not per name (see _fh_open_decl): "every occurrence IN ITS SCOPE".
# `undef $fh;' / `$fh = undef;' as a whole statement is a fifth accepted use
# (`fh-drop'), which drops the only reference.
my %FH_SLOT_FN = map { $_ => 1 } qw(readline eof close binmode seek tell read
                                    sysread syswrite sysseek truncate flock
                                    fileno getc write stat lstat);
my %FH_USE_OK  = map { $_ => 1 } qw(fh fh-open fh-drop bool defined);

# Is node $id the bare word `undef' (no argument)?  The RHS of the one write
# the handle licence accepts, `$fh = undef;'.
sub _tw_is_bare_undef {
  my ($xo, $id) = @_;
  return 0 if !defined $id;
  my $n = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];
  if ($xo->is_internal_node_type($n)) {          # PExpr: funcall(undef)
    return 0 if !(($n->{type} // '') eq 'funcall' && @$kids == 1);
    $n    = $xo->get_a_node($kids->[0]);
    $kids = $xo->get_node_children($kids->[0]) || [];
  }
  return 0 if @$kids;
  return ref($n) eq 'PPI::Token::Word' && $n->content eq 'undef' ? 1 : 0;
}

# tie attaches magic to the BOX — a tied variable must stay boxed forever
# (a raw slot would bypass FETCH/STORE).  Found via case-invert-01.t during
# W12 bring-up; the text scan had no tie gate either (live bug on
# `my $x; tie $x, …` — the inline `tie my $x, …` form only worked by luck:
# text step 1 never counted the inline decl, so $x wasn't in vi at all).
my %TIE_FN        = map { $_ => 1 } qw(tie untie);

# ONE membership test for "this builtin WRITES the argument you hand it",
# shared with Parser2's #189 writes_args body scan so the two cannot drift.
# With IDX: does it write operand number IDX?  The openers and tie store into
# the first (`pipe' and `socketpair' into two), 4-argument select into three.
sub arg_writing_builtin {
  my ($fname, $nargs, $idx) = @_;
  return 0 unless defined $fname;
  return 1 if $MUTATING_FN{$fname};
  return !$idx || $idx == 1 && $fname =~ /^(?:pipe|socketpair)\z/ ? 1 : 0
    if $HANDLE_VIV_FN{$fname};
  return $idx ? 0 : 1 if $TIE_FN{$fname} || $fname eq 'pos';
  return $idx ? 0 : 1 if $fname eq 'substr' && defined $nargs && $nargs >= 4;
  return ($idx // 0) < 3 ? 1 : 0 if $fname eq 'select' && defined $nargs && $nargs == 4;
  return 0;
}

# ==========================================================================
# THE ARRAY FACTS (task #1140) — the SECOND name kind this walker classifies.
# ==========================================================================
#
# Until s470bj `Pl::VarAnnotator` was scalar-only by construction: the decl
# walk did `next unless $var =~ /^\$\w+$/`, so no `@name` ever got a verdict
# and three separate items were waiting on the same missing family (#1140).
# Two facts per `my @name` declared in the region, both computed by the ONE
# walk below — no second scanner (standing rule §8, docs/var-handling-review-s379):
#
#   escapes       — the container, or any of its elements, is reachable under
#                   a name other than this lexical: a reference is taken
#                   (`\@a`, `\$a[i]`), it is passed WHOLE to a call or handed
#                   to an aliasing builtin, a nested sub (anon OR named)
#                   names it, it is tied, a string eval sits in the region, it
#                   is redeclared, or it appears in a position this walk has
#                   NOT classified.  The default for an unclassified position
#                   is ESCAPE, so a spelling nobody thought of costs an
#                   optimization, never a value.
#   written_in(R) — a direct write to the array inside the PPI region R (the
#                   body block of a `for`/`foreach`), keyed by that block's
#                   refaddr: whole assignment, push/pop/shift/unshift/splice,
#                   element or slice assignment (compound and ++/-- included),
#                   `chomp @a`, `undef @a`, an `s///` on an element, `$#a =`.
#
# WHAT THEY LICENSE (the consumers; each is one conjunct on an existing
# verdict, never a second walk):
#   * Kind-A `local-push` (ExprToCL's push emission): `push @a, SCALAR` on a
#     non-escaping `my @a` is `(%p-push1 @a X)` — %p-array-store-scalar plus
#     the new length — instead of p-push-impl's &rest consing, array-shape
#     type test and four-way per-item cond.
#   * `foreach-raw` (Parser2's foreach lowering): the existing read-only
#     LOOP-VARIABLE verdict gains `!escapes && !written_in(body)` when the
#     list is a bare `my @a`.  That closes #1140's hole — `for my $x (@fa) {
#     $fa[0] = 99; print $x; last }` printed 1 where perl prints 99, because
#     the slot's VALUE was bound before the write.
#   * `classic-sort`'s foreach licence (Pl/ClassicSort.pm) consults the
#     `p-foreach-raw` head, so it inherits the fix by construction.
#
# THE LIST IS SHORT BY MEASUREMENT, NOT BY INTUITION.  `reverse @a`,
# `sort @a` with NO block, `values @a`, `map` and `grep` ALL hand the caller
# aliases of the elements — probed against perl 5.40.3
# (`$_++ for reverse @a` increments @a; scratch/s470bj/probe/sem1.pl).  What
# does copy: `join`/`print`/`sprintf`, `push @b, @a`, `return @a` and a sub's
# tail value (the call boundary copies — the same probe, and the finding
# Pl/ClassicSort.pm's licence B already rests on).
my %ARRAY_READ_FN = map { $_ => 1 } qw(print say printf sprintf join
                                       scalar defined warn die
                                       if unless while until);
# The last four are not calls at all: a statement MODIFIER with no expression
# in front of it (`last unless @seqs;`, `next if @a;`) does not meet
# Parser2::_split_modifier's shape, so PExpr parses the whole run and hands
# this walk a funcall node named `unless`.  Its argument is a CONDITION — a
# truth test, i.e. a read — and no user sub can be reached this way (they are
# keywords).  `for`/`foreach` are deliberately absent: that modifier ALIASES
# its list, and _arr_alias_list owns it.
# Builtins whose FIRST argument is the array they WRITE; every later argument
# is an ordinary read (push/unshift COPY what they store).
my %ARRAY_WRITE_FN = map { $_ => 1 } qw(push unshift pop shift splice);
# What such a builtin does with operand number IDX, 'write' (the array) or
# 'read'; undef for every other builtin.  Asked by the deref-site marker
# (ExprToCL::_deref_is_rvalue): perl vivifies `push @$o, 1` and dies under
# strict refs on `push @x, @$o`.
sub array_operand_way {
  my ($fname, $idx) = @_;
  return !$ARRAY_WRITE_FN{$fname} ? undef : $idx ? 'read' : 'write';
}
# Builtins that RETURN the caller's aliases unchanged, so they are neither a
# read nor an escape: they pass THEIR OWN position's licence through to their
# arguments.  `my @z = sort @a` copies (the assignment does), `f(sort @a)`
# escapes (the callee gets the aliases in @_), and `for my $x (sort @a)`
# aliases — which is the FOREACH's business, recorded by _arr_alias_list and
# answered by the loop-variable verdict, not by a second escape here.
#
# NOT map/grep, and not a `sort` WITH A BLOCK: there user code sees the
# aliases as `$_` / `$a` / `$b` and can take a reference to one —
# `my @r = map { \$_ } sort @c` really does hand out `\$c[i]` (probed, and
# the very shape scratch/a5/alias.pl checks).  A block argument therefore
# switches `sort` back to escaping.
my %ARRAY_THRU_FN = map { $_ => 1 } qw(sort reverse values);
my %ARRAY_BLOCK_NODE = (inline_lambda => 1, anon_sub => 1);
# The element/slice access node types that name an ARRAY directly (`$a[i]`,
# `@a[…]`, `%a[…]`).  The `_ref_acc` twins do NOT: `$r->[0]`'s base is the
# scalar $r, and the array it reaches has no name here.
my %ARRAY_ACCESS = map { $_ => 1 } qw(a_acc slice_a_acc kv_slice_a_acc);
# Internal node types the ARRAY licence travels through unchanged (a comma
# list is value-transparent) and types that COPY every operand into fresh
# storage (`[…]` / `{…}` constructors), so an array in one is a plain read.
# (`tree_val` = parens.  The single-child spelling has its own branch in the
# walk; a MULTI-child one — `my ($x, @c) = @_` — reaches the generic tail, and
# leaving it out was what made `@c` escape there for no reason.)
my %ARR_TRANSPARENT = (progn => 1, tree_val => 1);
my %ARR_COPYING     = (arr_init => 1, hash_init => 1);

# A SYMBOLIC REFERENCE CANNOT REACH A `my` ARRAY, so there is deliberately no
# blanket `@{"name"}` / `@$name` escape here (the #1140 design sketch called
# for one).  Probed: `no strict 'refs'; my @a=(1,2); push @{"a"}, 5` leaves
# @a at 2 elements and puts the 5 in @main::a.  The only way a symbolic name
# reaches a lexical array is a glob assignment `*a = \@a`, which takes a
# reference — already an escape.
sub _arr_esc {
  my ($ctx, $name, $why) = @_;
  return unless defined $name && $name =~ /^\@\w+$/;
  $ctx->{arr_esc}{$name}{$why}++;
}

# Record a direct write to @NAME against every loop region currently open.
sub _arr_write {
  my ($ctx, $name) = @_;
  return unless defined $name && $name =~ /^\@\w+$/;
  $ctx->{arr_write}{$name}{$_} = 1 for @{ $ctx->{region} };
}

# One @array LEAF met by the walk.  $aread is the POSITION's licence: true
# when the position provably only reads the array's values, false (the
# default) when this walk has not classified it — which escapes.
sub _arr_leaf {
  my ($ctx, $node, $aread) = @_;
  return if $aread;
  return unless ref($node) eq 'PPI::Token::Symbol';
  my $c = $node->content // '';
  _arr_esc($ctx, $c, 'unclassified-position') if $c =~ /^\@\w+$/;
}

# ARRAY-ONLY lvalue marking for a builtin that writes its first argument
# (push/pop/shift/unshift/splice).  Deliberately NOT routed through
# _tw_mark_lvalue: that marker records SCALAR boxing events, and `push @$r, X`
# would then box $r — a scalar verdict change this family must never make.
sub _arr_mark_target {
  my ($ctx, $xo, $id) = @_;
  return if !defined $id;
  my $n = $xo->get_a_node($id);
  return if $xo->is_internal_node_type($n);
  return unless ref($n) eq 'PPI::Token::Symbol';
  my $c = $n->content // '';
  _arr_write($ctx, $c) if $c =~ /^\@\w+$/;
}

# Record one escape REASON against every `@name` in a subtree (array-only,
# like _arr_mark_target: it must not touch the scalar events).
sub _arr_mark_subtree {
  my ($ctx, $xo, $id, $why) = @_;
  return if !defined $id;
  my $n = $xo->get_a_node($id);
  if (ref($n) && !$xo->is_internal_node_type($n)
      && $n->isa('PPI::Token::Symbol')) {
    _arr_esc($ctx, $n->content, $why);
  }
  _arr_mark_subtree($ctx, $xo, $_, $why)
    for @{ $xo->get_node_children($id) || [] };
}

# Is NAME (a plain `$scalar`) written, referenced or aliased ANYWHERE in this
# region?  The reason list is not the whole write story — the writes Parser2
# lowers natively leave FACTS and no event — so this asks both, exactly as
# the foreach_ro licence does.  Region-wide, therefore over-firing: the safe
# direction for the escape it relaxes.
sub _name_touched {
  my ($ctx, $name) = @_;
  return 1 if %{ $ctx->{ev}{$name} // {} };
  return 1 if $ctx->{write_fam}{$name} || $ctx->{incdec_root}{$name}
           || $ctx->{init_bad}{$name}  || $ctx->{write_obj}{$name};
  return 0;
}

# The ONE entry.  Both former fallbacks to the text annotator now DIE (#303,
# s393): the annotator decides whether a name may leave its box, so a
# fallback verdict is a VALUE the emitter consumes — a wrong one is a silent
# miscompile, which is rule 12's die case, not its announce case.  Both arms
# measured ZERO across all three populations (111-file corpus, 138-file Pl/t
# gate, full perl-tests sweep) before the text annotator was deleted.
sub analyze {
  my ($class, $stmts, $extra_params, $known_subs, $host) = @_;
  die "PCL internal: VarAnnotator->analyze called with no host (the text "
    . "annotator it used to fall back to was deleted as unreachable, #303)\n"
    if !$host;
  my $tree_vi = eval { _analyze_tree($stmts, $extra_params, $known_subs, $host) };
  die "PCL internal: VarAnnotator tree walk failed (#303 deleted the text "
    . "fallback as unreachable): " . ($@ || "returned no verdicts\n")
    if !$tree_vi;
  return $tree_vi;
}

# ==========================================================================
# Tree annotator (W12) — structural events from the PExpr OpcodeTree.
# ==========================================================================

sub _analyze_tree {
  my ($stmts, $extra_params, $known_subs, $host) = @_;
  my @stmts = grep { ref $_ } @$stmts;

  my $ctx = {
    ev             => {},   # $ev->{'$x'}{'write-incdec'}++  (boxing events only)
    decl_count     => {},
    init_bad       => {},   # a root write's RHS shape unproven → box
    write_obj      => {},   # a root write whose RHS is an OBJECT (qr//) → never
                            # freeze to text: see the B-regime gate below
    fallback_texts => [],   # statements whose parse died, as text ...
    fallback_elems => [],   # ... and as elements: placed_names reads them
    known_subs     => $known_subs // {},
    host           => $host,
    seam           => 0,    # inside an expression-embedded block (v1-compiled)
    cond           => 0,    # under an if/unless statement modifier
    has_eval       => 0,
    nested_sub     => {},
    use_class      => {},   # $x => {num|str|bool|opaque => count} (B-regimes)
    # --- the ARRAY facts (#1140); see "THE ARRAY FACTS" above
    arr_decl       => {},   # '@a' => count of `my @a` declarations here
    arr_esc        => {},   # '@a' => { why => count }
    arr_write      => {},   # '@a' => { loop-body refaddr => 1 }
    arr_alias_by   => {},   # '@a' => { '$v' => 1 } — foreach loop vars over it
    region         => [],   # open loop-body refaddrs, innermost last
    loop_depth     => 0,    # loops open around the statement being walked
  };
  for my $p (@{ $extra_params // [] }) {
    $ctx->{decl_count}{$p} = 1;
    # A sub parameter's initial value is CALLER-SUPPLIED — an unknown write
    # family.  Record a non-'num' family so the A-num root-incdec gate never
    # fires on a param: `sub b { my ($pack) = @_; …; $pack++ }` may hold a
    # package-name STRING that perl magically increments ('a' -> 'b'); the
    # numeric -raw twin would numify it (caught via sub.t, s302).
    $ctx->{write_fam}{$p}{caller}++;
    # …and for the same reason it can never be `numonly': the caller may hand
    # in an object.
    $ctx->{numlit_bad}{$p} = 1;
  }

  for my $stmt (@stmts) {
    _tw_region_facts($ctx, $stmt);
  }
  _tw_stmts($ctx, \@stmts);
  # #2341: text the tree walk never parsed still names deref bases
  _text_deref_bases($ctx, $_) for @{ $ctx->{fallback_texts} // [] };

  my %vi;
  my $fallback = Pl::PExpr::TokenUtils::placed_names($ctx->{fallback_elems});
  # Kind-A gates (Pl::Passes; PCL_OPT): 'raw-numeric' is the B-regime freeze
  # below (PCL_NO_RAW_VERDICT is its alias, resolved inside Pl::Passes);
  # 'raw-slot' is the whole unboxable verdict — off, every name is boxed,
  # which is the general form each name with a reason already takes.
  my $no_b = !Pl::Passes::enabled('raw-numeric')
          || ($host && $host->{_overload_in_file});
  my $no_raw_slot = !Pl::Passes::enabled('raw-slot');
  # #862 ARM A: a `for my $v (LIST)` variable is declared BY THE LOOP, so it
  # is NOT in decl_count — only the sole-RANGE arm registers a declaration
  # there, because that arm gives the name a real storage verdict.  ARM A's
  # question is about the CONTAINER's elements, not this name's slot, so the
  # name gets its region reasons computed here and nothing else: the walk runs
  # over both populations, and a foreach-only name is answered `unboxable => 0`
  # (byte-identical to the absent entry every consumer reads today) plus the
  # read-only key.  decl_count is deliberately NOT bumped: that would add a
  # 'multi-decl' reason to any OUTER `my $v` of the same name and silently
  # de-optimize it.
  my %fe_only = map  { $_ => 1 }
                grep { !$ctx->{decl_count}{$_} }
                keys %{ $ctx->{foreach_my_alias} // {} };
  for my $name (keys %{ $ctx->{decl_count} }, keys %fe_only) {
    my @reasons;
    push @reasons, 'multi-decl'
      if !$fe_only{$name} && $ctx->{decl_count}{$name} != 1;
    push @reasons, 'eval-in-region' if $ctx->{has_eval};
    # #760: the veto is capture PLUS a boxing event in the closure body; with
    # `raw-closure-capture` off, _tw_region_facts sets nested_sub_ev for every
    # captured name, so this reads as the pre-s456af categorical veto.
    push @reasons, 'nested-sub-ref'
      if $ctx->{nested_sub}{$name} && $ctx->{nested_sub_ev}{$name};
    push @reasons, 'write-shape'    if $ctx->{init_bad}{$name};
    push @reasons, 'write-object'   if $ctx->{write_obj}{$name};
    # Root `$x++;` statements are allowed on a raw slot ONLY when every
    # other write is numeric-valued (A-num): a str-family write could seed
    # a string, and perl's ++ on a non-numeric string is the MAGICAL
    # increment ("aa" -> "ab"), which the numeric -raw twin cannot do.
    push @reasons, 'write-incdec-root'
      if $ctx->{incdec_root}{$name}
      && ($ctx->{init_bad}{$name}
          || grep { $_ ne 'num' } keys %{ $ctx->{write_fam}{$name} // {} });
    push @reasons, sort keys %{ $ctx->{ev}{$name} // {} };
    push @reasons, map { "fallback:$_" } grep { defined } @$fallback{ $name, '' };
    # #2341: a NEVER-WRITTEN name that is dereferenced is a vivification
    # target and needs a place — see `deref-of-unwritten` in the legend.  A
    # loop variable is not a `my $x;` declaration (its slot is the loop's).
    push @reasons, 'deref-of-unwritten'
      if $ctx->{deref_base}{$name} && !$fe_only{$name}
      && !$ctx->{foreach_my_alias}{$name} && !$ctx->{foreach_var}{$name}
      && !_name_touched($ctx, $name);

    # B-regime (scan-licensed freeze verdicts, docs/raw-numeric-verdict.md):
    # when the ONLY thing keeping $name boxed is an unproven write shape
    # (write-shape, or its incdec corollary), and every USE licenses one
    # family, go raw anyway — Parser2 wraps each native write in the strict
    # freeze coercer (%pcl-to-number-strict / %pcl-to-string-strict), which
    # dies loudly on overload-capable refs and genuine dualvars.  Boolean
    # context licenses raw-string only (perl truthiness is defined on the
    # STRING form: "0.0"/"00"/" " are true but numify to false).  Sub params
    # are excluded (their initial value is caller-bound, not a wrappable
    # write).  A name inside any parse-failure fallback text has uses this
    # walk never classified → no freeze.
    # (a grep inside a && chain would slurp the rest of the chain into its
    # LIST argument — hoist each grep into its own boolean)
    # A str-buffer slot has the same premise (#7420): every use is in the
    # table, and a captured one is not seen.  Boxed, its `.=' stays linear.
    push @reasons, 'strbuf-captured'
      if !@reasons && $ctx->{nested_sub}{$name} && _strbuf_licensed($ctx, $name);
    # ... and so is the `.=' of one that leaves by VALUE (#8110).
    push @reasons, 'strbuf-escape' if _strbuf_wants_box($ctx, $name);
    my $only_liftable
      = !grep { $_ ne 'write-shape' && $_ ne 'write-incdec-root' } @reasons;
    my $in_fallback = grep { /\Q$name\E(?!\w)/ } @{ $ctx->{fallback_texts} };
    # #1622: a name CAPTURED by a nested anon sub has uses this walk never
    # classified — `_tw_expr_parse` skips `sub { … }` blocks ("the nested-sub
    # region fact owns those") and that fact records only boxing EVENTS, not
    # read classes.  #760's narrowing (capture alone is not a boxing event)
    # is sound for the A regime, where the raw slot holds the SAME value a
    # box would; the B regime COERCES what it stores, so an unclassified read
    # in the closure body is exactly the premise the freeze needs and does not
    # have.  `my $cr = sub {7}; my $s = "$cr"; my $f = sub { $cr->() };` froze
    # $cr to "CODE(0x1)" and `$f->()` died.
    my $captured = $ctx->{nested_sub}{$name};
    if (!$no_b && @reasons && $only_liftable && !$captured
        && !$ctx->{write_fam}{$name}{caller} && !$in_fallback) {
      my $uc = $ctx->{use_class}{$name};
      my @cls = $uc ? keys %$uc : ();
      my $coerce;
      if (@cls) {
        if    (!grep { $_ ne 'num' } @cls) { $coerce = 'num' }
        # strkey is freeze-safe unless the file ties a hash (task #155: a tied
        # hash's methods see the key AS GIVEN; Parser2 sets the flag)
        elsif (!grep { $_ ne 'str' && $_ ne 'bool'
                       && ($_ ne 'strkey' || ($host && $host->{_tie_hash_in_file})) }
                     @cls) {
          $coerce = 'str';    # strkey = stringify use; freeze-safe (simple string)
        }
      }
      if ($coerce) {
        $vi{$name} = { unboxable => 1, coerce => $coerce,
                       ($ENV{PCL_B_DEBUG} ? (reasons => ["b-$coerce"]) : ()) };
        _mark_strbuf($ctx, \%vi, $name);
        next;
      }
    }
    if ($fe_only{$name}) {
      # Declared by the loop itself — the binding is the loop macro's, so
      # there is no storage verdict to give and never a str-buffer.
      $vi{$name} = { unboxable => 0,
                     ($ENV{PCL_B_DEBUG} ? (reasons => \@reasons) : ()) };
    }
    else {
      $vi{$name} = { unboxable => (@reasons ? 0 : 1),
                     ($ENV{PCL_B_DEBUG} ? (reasons => \@reasons) : ()) };
      _mark_strbuf($ctx, \%vi, $name) unless @reasons;
    }

    # #862 ARM A — the READ-ONLY foreach-LIST loop variable (Kind-A
    # `foreach-raw`).  A SEPARATE verdict key, deliberately NOT `unboxable`:
    # the loop variable's own storage question is unchanged (every other
    # consumer keeps seeing unboxable => 0, so the BODY's emission is
    # byte-identical), and this key answers only "may p-foreach skip
    # promoting each element to a box".
    #
    # The licence STARTS from the reason list being exactly the alias event
    # (it does not end there — see the write FACTS below): any write
    # (root/embedded/cond/compound/incdec/list), `\$v`, a regex target,
    # `local`, pos/chomp/open, `arg-to-writer` (#189: a known sub that writes
    # through @_), a nested-sub capture WITH an event, a string eval in the
    # region, a redeclaration, or any parse-failure fallback text mentioning
    # the name — each pushes its own reason and revokes this.  What is left is
    # a variable every one of whose uses is a pure READ, and a read never
    # needs the element's identity.  (The B-regime `next` above cannot reach
    # here, and could not qualify anyway: its licence is a WRITE-shape reason.)
    #
    # THE REASON LIST IS NOT THE WHOLE WRITE STORY, and assuming it was cost
    # this arm its first probe battery: the writes Parser2 lowers NATIVELY —
    # a statement-root `$v = RHS`, a root coercing compound `$v *= 2`, a root
    # `$v++` — are deliberately NOT boxing events (a raw slot stores them
    # fine), so they leave no reason at all.  They are recorded as write
    # FACTS instead, and for a foreach ALIAS every one of them is a write that
    # must reach the container.  `for my $o (@a) { for my $i (@$o) { $i *= 2 } }`
    # was the catch: `$i`'s reasons were exactly [foreach-alias], the arm
    # fired, `(p-*= $i 2)` box-set a raw value and the doubling vanished
    # silently.  So the licence tests the facts too — no write of ANY kind.
    my $ro_ok = $ctx->{foreach_my_alias}{$name}
      && @reasons == 1 && $reasons[0] eq 'foreach-alias'
      && !$ctx->{write_fam}{$name}       # root `$v = …` / `$v OP= …`
      && !$ctx->{incdec_root}{$name}     # root `$v++` / `$v--`
      && !$ctx->{init_bad}{$name}        # root write of unproven shape
      && !$ctx->{write_obj}{$name}       # root write of an object
      && !$ctx->{elem_passed}{$name};    # an unseen callee's `$_[N]' (#7620)
    # #1140 reads this SEPARATELY from the gated verdict key: whether a
    # foreach alias can write its list's array is a fact about the program,
    # not about which optimizations are switched on, so `PCL_OPT=-foreach-raw`
    # must not change the ARRAY verdicts (and therefore `local-push`).
    $ctx->{foreach_ro_raw}{$name} = 1 if $ro_ok;
    # …and a THIRD reading, for `--facts` (task #1213): the ungated verdict on
    # the per-name record Parser2 already consults, so the licence can be
    # PRINTED on the general `p-foreach` form when PCL_OPT has the emission
    # off.  A key nothing else reads, so it moves no emission.
    $vi{$name}{foreach_ro_fact} = 1 if $ro_ok;
    $vi{$name}{foreach_ro} = 1 if $ro_ok && Pl::Passes::enabled('foreach-raw');

    # `numonly' — THE SLOT CAN ONLY EVER HOLD A PLAIN NUMBER (task #1183,
    # Kind-A `numeric-slot').  Four conjuncts, and each is load-bearing:
    #
    #  (1) `unboxable` with NO `coerce`, i.e. the A regime.  There, EVERY
    #      write to the name went through one of the two arms below that set
    #      `numlit_bad` — anything else (an embedded write, a conditional one,
    #      a list LHS, an element LHS, a `local`, a caller-supplied parameter,
    #      a closure boxing event, a string eval in the region) leaves a
    #      REASON and the name is not unboxable at all.  So "no numlit_bad"
    #      means "no write of any kind that this walk did not prove".
    #  (2) NOT the B regime.  There the writes are wrapped in
    #      %pcl-to-number-strict, which DECLINES the freeze and stores
    #      `(p-box-init V)` — a BOX — when the value is overload-capable.  A
    #      B-regime slot can therefore hold a blessed box, and the guard must
    #      stay.  (This is the correction to the premise task #1153 was filed
    #      on; the probe is in Pl/t/perf-levers-01.t.)
    #  (3) every write family is `num`.  A `.=`/`x=` write is str-family and
    #      stores a STRING, which the numeric-only claim does not cover.
    #
    #  (4) no dereference of the name: an undef such a slot holds is vivified
    #      to a reference (#8871).
    #
    # A root `$x++`/`$x--` needs no conjunct of its own: it is already gated
    # on every write family being num (the `write-incdec-root` reason), and
    # incrementing a number yields a number.
    $vi{$name}{numonly} = 1
      if $vi{$name}{unboxable} && !$vi{$name}{coerce}
      && !$ctx->{numlit_bad}{$name} && !$ctx->{deref_base}{$name}
      && !grep { $_ ne 'num' } keys %{ $ctx->{write_fam}{$name} // {} };
  }
  _array_verdicts($ctx, \%vi);
  # THE CAPTURE FACT (task #1035 step 2; docs/ir-spec.md 2b.2a `:captured`).
  # `nested_sub` is this walk's record of "a nested ANONYMOUS sub's body names
  # this scalar" -- the same reading that vetoes a raw slot when the closure
  # body also carries a boxing event.  Published as its own verdict key so the
  # declaration printer can state it: a consumer targeting a language without
  # native closures needs it to decide heap-vs-stack for the binding, and it is
  # the one fact the emitted shape does NOT already show.  Deliberately the
  # capture alone, not the capture-plus-event veto: a read-only capture still
  # makes the binding outlive its frame for an escaping closure, so UNDER-
  # reporting would be the unsafe direction.  The scan is text-shaped over the
  # closure body, therefore conservative in the OVER direction -- which is the
  # safe one for every consumer, and is stated as such in ir-spec.
  $vi{$_}{captured} = 1 for grep { $ctx->{nested_sub}{$_} } keys %vi;
  # `deref' -- the name is the BASE of a dereference somewhere in the region
  # (_deref_base).  A raw slot with it never holds a bare undef: perl vivifies
  # through the variable, and every door undef enters a raw slot by makes a box
  # of it: the bind of a parameter, the copy-back of a callee's write, a
  # lexical's declaration and stores (Parser2::_wrap_freeze), the element a
  # read-only foreach binds (ir-spec 3.2c, #8871).
  $vi{$_}{deref} = 1 for grep { $ctx->{deref_base}{$_} } keys %vi;
  # `kept' -- may something outlive a name's own scope with a hold on the
  # VARIABLE (a reference, a closure, an alias in a callee's @_)?  Read by the
  # while-condition `my' (#6970).  Default KEPT: only an event that merely
  # writes the name's own slot is exempt (%OWN_SLOT_EV).
  for my $name (grep { !$vi{$_}{array} } keys %vi) {
    $vi{$name}{kept} =
      ($ctx->{has_eval} || $ctx->{nested_sub}{$name} || $ctx->{arg_passed}{$name}
       || (grep { !$OWN_SLOT_EV{$_} } keys %{ $ctx->{ev}{$name} // {} })
       || (grep { /\Q$name\E(?!\w)/ } @{ $ctx->{fallback_texts} })) ? 1 : 0;
  }
  # THE HANDLE LICENCE (task #2006 (b)): a FACT, computed whatever PCL_OPT
  # says; Parser2's emission asks Pl::Passes::enabled('fh-scope-close').
  # Per DECLARATION: `fh_close_at' holds the refaddr of each licensed
  # `open(my $name, …)' statement, `fh_drop_at' of each drop statement.
  for my $d (values %{ $ctx->{fh_decl} // {} }) {
    next if !($vi{ $d->{name} } && _fh_decl_verdict($ctx, $d));
    $vi{ $d->{name} }{fh_close_at}{ refaddr($d->{stmt}) } = 1;
    $vi{ $d->{name} }{fh_drop_at}{$_} = 1 for keys %{ $d->{drops} // {} };
  }
  if ($no_raw_slot) {
    for my $v (values %vi) {
      next if $v->{array};               # #1140: not a storage verdict
      $v->{unboxable} = 0;
      delete @$v{qw(coerce strbuf)};
      push @{ $v->{reasons} }, 'opt-off:raw-slot' if $ENV{PCL_B_DEBUG};
    }
  }
  if ($ENV{PCL_B_DEBUG}) {
    for my $name (sort grep { $vi{$_}{array} } keys %vi) {   # #1140
      warn sprintf "A-DEBUG %s escapes=%d written_in=%d why=[%s]\n",
        $name, $vi{$name}{escapes}, scalar(keys %{ $vi{$name}{written_in} }),
        join(',', @{ $vi{$name}{reasons} // [] });
    }
    for my $name (sort grep { !$vi{$_}{array} } keys %vi) {
      warn sprintf "B-DEBUG %s unboxable=%d coerce=%s strbuf=%d fh_close=%d reasons=[%s] uses={%s}\n",
        $name, $vi{$name}{unboxable}, $vi{$name}{coerce} // '-',
        $vi{$name}{strbuf} // 0, scalar(keys %{ $vi{$name}{fh_close_at} // {} }),
        join(',', @{ $vi{$name}{reasons} // [] }),
        join(',', map { "$_=$ctx->{use_class}{$name}{$_}" }
                  sort keys %{ $ctx->{use_class}{$name} // {} });
      warn sprintf "B-DEBUG-STRBUF %s withheld=[%s]\n", $name,
        join(',', @{ $ctx->{strbuf_why}{$name} })
        if $ctx->{strbuf_why}{$name};
    }
  }
  return \%vi;
}

# An argument of a call this walk cannot see into (a user sub, a method, a code
# reference): the callee's @_ aliases it, so `\$_[0]' can keep it.  A fact for
# `kept' only, never a boxing event.
sub _arg_passed {
  my ($ctx, $xo, @ids) = @_;
  for my $id (@ids) {
    my $n = $xo->get_a_node($id);
    my $k = $xo->get_node_children($id) || [];
    if ($xo->is_internal_node_type($n)) {
      _arg_passed($ctx, $xo, @$k) if ($n->{type} // '') =~ /^(?:tree_val|progn|ternary)$/;
    }
    elsif (ref($n) eq 'PPI::Token::Symbol' && !@$k) { $ctx->{arg_passed}{ $n->content } = 1 }
    elsif (@$k)                                     { _arg_passed($ctx, $xo, @$k) }
  }
}

# THE ELEMENT-PASSED FACT (#7620): a name handed on as ITSELF (a bare operand, in
# parens, under `scalar', a ternary's arm -- _tw_alias_list_operands' one reading)
# to a callee this walk cannot see, which may write it through `$_[N]'.  A raw
# `my' needs nothing for that (the call site copies it back, #2636); a read-only
# foreach variable does, because the write belongs to the list's ELEMENT.  So only
# the foreach licence asks it.  @ARGS are the call's arguments without the callee
# and without a method's invocant (docs/not-supported.md "@_ argument aliasing").
sub _elem_passed {
  my ($ctx, $xo, @args) = @_;
  return if !%{ $ctx->{foreach_my_alias} // {} };
  my $seen = { ev => {} };
  _tw_alias_list_operands($seen, $xo, @args);
  $ctx->{elem_passed}{$_} = 1 for keys %{ $seen->{ev} };
}

# Is NAME, called as a function, a callee this walk cannot see?  Not a builtin,
# not one of perl's own namespaces, and no sub of this file (whose body answered
# already: writes_args is the `arg-to-writer' event).
sub _unseen_callee {
  my ($ctx, $name) = @_;
  return 1 if !length $name;
  return 0 if Pl::PExpr::Config::is_core_keyword($name) || ref $ctx->{known_subs}{$name};
  return Pl::ExprToCL::_core_namespace_callee($name) ? 0 : 1;
}

# THE ARRAY VERDICTS (#1140).  Runs AFTER the scalar loop because the
# foreach-alias rule reads the LOOP VARIABLE's own read-only answer, which
# that loop produced; there is no cycle back, because a loop variable's
# verdict never consults an array.  One entry per `my @name` DECLARED in this
# region — a package array, `@_`, and a lexical declared in an enclosing
# region get no entry at all, and every consumer reads "no entry" as "no
# licence" (the family's stated boundary; `for my $x (@pkg_array)` therefore
# keeps the pre-#1140 verdict).
sub _array_verdicts {
  my ($ctx, $vi) = @_;
  # A `sort { … } @a` escape is RELAXABLE (see _tw_walk_funcall_args): the
  # comparator's only channel to the array is the alias pair `$a`/`$b`, and
  # this walk records every write/reference/alias of those from the block
  # body, which _tw_expr_parse walks with the seam flag.  Region-wide and
  # therefore over-firing — one write to `$a` anywhere keeps every sort-block
  # escape in the region.  RESIDUE (task #1142): a comparator that CALLS a sub
  # which writes the package `$a`/`$b` is not visible here; the same residue
  # the #761 topic gate names, and the reason map/grep blocks are not relaxed
  # at all (their alias is `$_`, which callees write as an idiom).
  my $ab_clean = !_name_touched($ctx, '$a') && !_name_touched($ctx, '$b');
  for my $arr (keys %{ $ctx->{arr_decl} }) {
    my $body = substr $arr, 1;
    my @why;
    push @why, 'multi-decl'     if $ctx->{arr_decl}{$arr} != 1;
    # A string eval can name anything in its region's scope and write it.
    push @why, 'eval-in-region' if $ctx->{has_eval};
    push @why, grep { !($ab_clean && $_ eq 'sort-block') }
               sort keys %{ $ctx->{arr_esc}{$arr} // {} };
    # A foreach ALIAS is a write channel exactly when its loop variable is not
    # proven read-only — including every plain (non-`my`) loop variable and
    # `$_`, which arrive under the name '' and can never be cleared.
    for my $v (sort keys %{ $ctx->{arr_alias_by}{$arr} // {} }) {
      push @why, 'foreach-alias-rw'
        unless length($v) && $ctx->{foreach_ro_raw}{$v};
    }
    # Source this walk could not parse: its text is all this reader has.
    push @why, 'fallback-text'
      if grep { /\Q$arr\E(?!\w)/ || /\$\Q$body\E\s*\[/ }
         @{ $ctx->{fallback_texts} };
    $vi->{$arr} = {
      array      => 1,
      escapes    => (@why ? 1 : 0),
      written_in => ($ctx->{arr_write}{$arr} // {}),
      ($ENV{PCL_B_DEBUG} ? (reasons => \@why) : ()),
    };
  }
}

# S1 str-buffer verdict (task #62; the W15.8 append fix rides on the raw
# slot): an unboxable slot whose ONLY writes are plain roots and `.=`
# compounds, and whose every use is a TRANSIENT stringify/boolean read,
# holds an adjustable fill-pointer buffer — plain writes wrap in
# %pcl-str-buffer, `.=` becomes in-place %pcl-str-append (O(1) amortized
# instead of O(n) per append).  'strkey' (hash-key) uses are RETAINED by
# the table → excluded; foreach range vars are bound by the loop macro,
# not a buffer init → excluded.
# THE STR-BUFFER USE TABLE (#2880, s513c): the ONE list of use classes a
# str-buffer slot accepts; any other read withholds the verdict, named in
# PCL_B_DEBUG's `B-DEBUG-STRBUF ... withheld=[...]`.  Each class must read the
# buffer exactly as perl reads the scalar, INCLUDING while it is still undef:
# a bare `my $x;` (`undef-decl`) and an undef initialiser start the slot as the
# ZERO-CAPACITY buffer (%pcl-str-buffer), which every `str`/`bool` consumer
# reads as "" -- as perl reads undef (probed: print/join/interpolation, `.`,
# eq/ne/cmp, truth tests, lc/uc, ord/hex/oct, index/rindex, split, substr,
# sprintf "%s", `x`; the one difference is the uninitialized-value warning
# PCL does not emit, #221) -- and `length` (`strlen`) answers undef for
# (p-length).  `defined`, `//` and every escape of the value (a copy, a call
# argument, `return`, `\`) are not in the table: those consumers would see a
# string where perl has undef.
my %STRBUF_USE = map { $_ => 1 } qw(str bool strlen undef-decl);

sub _mark_strbuf {
  my ($ctx, $vi, $name) = @_;
  $vi->{$name}{strbuf} = 1 if _strbuf_licensed($ctx, $name);
}

sub _strbuf_licensed {
  my ($ctx, $name) = @_;
  return 0 unless Pl::Passes::enabled('str-buffer');   # Kind-A gate (PCL_OPT)
  return 0 unless $ctx->{write_ops}{$name}{'.='};
  return 0 if grep { $_ ne '.=' } keys %{ $ctx->{write_ops}{$name} };
  return 0 if $ctx->{foreach_var}{$name};
  my $uc = $ctx->{use_class}{$name};
  return 0 unless $uc && %$uc;
  # `strlen` (a `length` read, task #1847) IS accepted here and is NOT
  # accepted by the B-str freeze above, and the difference is the whole reason
  # it has a class of its own: the freeze loses an undef INITIALISER, while a
  # buffer's only write is `.=`, which leaves a defined string behind it, and
  # an undef start is the zero-capacity buffer p-length answers undef for — so
  # `length` on a buffer sees exactly what perl sees.  See %USE_FN's note for
  # the measurement that made this worth separating (40x on 200k appends).
  my @why = grep { !$STRBUF_USE{$_} } keys %$uc;
  if (@why) {
    $ctx->{strbuf_why}{$name} = [sort @why] if $ENV{PCL_B_DEBUG};
    return 0;
  }
  return 1;
}

# A STRING BUILT IN A LOOP THAT THEN LEAVES (#8110, s555j): `my $s = ''; $s .= X
# for LIST; return $s`.  The use is outside %STRBUF_USE, so there is no buffer,
# and the raw slot's `.=` copies the whole string per append: quadratic.  A BOX
# appends in place (the runtime's :strbuf cell) and hands every reader that
# keeps the value -- return, push, `my $t = $s`, a hash key, an argument, vec --
# a snapshot; an alias (`\$s`, a writing callee, a topic) boxes the name already.
# Only for an append in a loop the declaration is OUTSIDE of: a straight-line
# `$s .= "b"` copies once, and its raw slot is faster than a box.
sub _strbuf_wants_box {
  my ($ctx, $name) = @_;
  return 0 if !$ctx->{append_in_loop}{$name} || !Pl::Passes::enabled('str-buffer');
  return _strbuf_licensed($ctx, $name) ? 0 : 1;
}

# Is $root (the parse root of a statement) a bare `my $x` declaration -- the
# whole statement is the declared scalar, at a native statement root, no
# initializer?  Returns the name, or undef.
sub _tw_bare_my_decl {
  my ($xo, $root, $decls, $native) = @_;
  return undef if !$native || !defined $root || @{ $decls // [] } != 1;
  my $d = $decls->[0];
  return undef if ($d->{type} // '') ne 'my';
  my $n = $xo->get_a_node($root);
  return undef if ref($n) ne 'PPI::Token::Symbol'
    || @{ $xo->get_node_children($root) || [] }
    || $n->content ne ($d->{var} // '') || $n->content !~ /^\$\w+$/;
  return $n->content;
}

# Record one classified USE of a plain $scalar (B-regimes).  undef class =
# 'opaque' (the default for every read the whitelist tables do not prove).
sub _use {
  my ($ctx, $name, $class) = @_;
  return unless defined $name && $name =~ /^\$\w+$/;
  $ctx->{use_class}{$name}{$class // 'opaque'}++;
  if (my $k = $ctx->{fh_active}{$name}) {                 # the handle licence
    $ctx->{fh_decl}{$k}{uses}{$class // 'opaque'}++;
  }
}

# THE HANDLE LICENCE IS PER DECLARATION (task #2006 (b)): "every occurrence
# of the variable IN ITS SCOPE".  `open(my $fh, …)' opens a DECLARATION KEY
# for $fh, active in the walk from that point to the end of the enclosing
# block (a condition-`my' to the end of its construct) — `fh_active' is
# localized per block by _tw_stmts and per compound by _tw_stmt, so the
# key's lifetime is the declaration's lexical scope.  Every use / event /
# write of $fh the walk records while the key is active is ALSO recorded on
# the key, and the verdict reads only those.  A later `my $fh' that is not an
# `open' one does not open a key; its uses land on an enclosing open key if
# one is active, which can only DENY that key — never license anything.
#
# The declaration is keyed by its STATEMENT — the one Parser2 lowers: a
# token's ->statement is the innermost Statement, which for `open(my $fh, …)`
# is the expression INSIDE the parens, so climb out of every structure that
# is not a block or a compound's condition / loop head.
sub _fh_root_stmt {
  my ($tok) = @_;
  my $st = ref($tok) && $tok->can('statement') ? $tok->statement : undef;
  while ($st) {
    my $up = $st->parent;
    last if !$up || $up->isa('PPI::Document') || $up->isa('PPI::Structure::Block')
         || $up->isa('PPI::Structure::Condition') || $up->isa('PPI::Structure::For');
    my $next = $up->statement or last;
    last if $next == $st;
    $st = $next;
  }
  return $st;
}

sub _fh_open_decl {
  my ($ctx, $n) = @_;
  return if !(ref($n) eq 'PPI::Token::Symbol' && $n->content =~ /^\$\w+$/);
  my $prev = $n->sprevious_sibling;
  return if !($prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'my');
  my $stmt = _fh_root_stmt($n) or return;
  my $k = ++$ctx->{fh_seq};
  $ctx->{fh_decl}{$k} = { name => $n->content, stmt => $stmt };
  $ctx->{fh_active}{ $n->content } = $k;
}

# One non-event fact that denies the active declaration key of $name (a
# native root write, a deref base, …).
sub _fh_bad {
  my ($ctx, $name, $why) = @_;
  return if !(defined $name);
  my $k = $ctx->{fh_active}{$name} or return;
  $ctx->{fh_decl}{$k}{bad}{$why}++;
}

# `undef $fh;' / `$fh = undef;' as a whole statement: the licence's one
# accepted drop, recorded against the statement so Parser2 can emit the close
# ahead of it (Pl::Parser2::_fh_drop_name).
sub _fh_drop {
  my ($ctx, $name, $tok) = @_;
  my $k = $ctx->{fh_active}{$name} or return;
  my $stmt = _fh_root_stmt($tok);
  return _fh_bad($ctx, $name, 'drop-without-statement') if !$stmt;
  $ctx->{fh_decl}{$k}{drops}{ refaddr($stmt) } = 1;
}

# Is PPI node $node inside declaration $d's scope: after the declaring
# statement in the same block (any depth), or — for a condition-`my' —
# anywhere in the construct?
sub _fh_in_scope {
  my ($d, $node) = @_;
  my $stmt = $d->{stmt};
  my $up = $stmt->parent;
  if ($up && ($up->isa('PPI::Structure::Condition')     # condition-my, or
              || $up->isa('PPI::Structure::For')        # a loop head's
              || $up->isa('PPI::Structure::List'))) {
    my $cmp = $up->parent;
    for (my $p = $node; $p; $p = $p->parent) { return 1 if $p == $cmp }
    return 0;
  }
  return 0 if !$up;
  my $a = $node;
  $a = $a->parent while $a && $a->parent && $a->parent != $up;
  return 0 if !$a || !$a->parent;
  for my $c ($up->children) {
    return 1 if $c == $stmt;          # $stmt first (or $a IS $stmt): in scope
    return 0 if $c == $a;             # $a before the declaration
  }
  return 0;
}

# The verdict for one declaration key: every occurrence it saw carries an
# accepted use class (%FH_USE_OK), no event but the two the handle slots
# raise, no denying fact; no string eval and no nested sub naming the handle
# in its scope; the name in no unparsed statement; no `goto &sub' anywhere.
sub _fh_decl_verdict {
  my ($ctx, $d) = @_;
  my $why = _fh_decl_denial($ctx, $d);
  warn sprintf "F-DEBUG %s line %s %s\n", $d->{name}, $d->{stmt}->line_number // '?',
    $why // 'CLOSED' if $ENV{PCL_B_DEBUG};
  return defined $why ? 0 : 1;
}

# Why declaration $d is NOT licensed (undef = licensed).  The reason is only
# for PCL_B_DEBUG's F-DEBUG line; the verdict reads its definedness.
sub _fh_decl_denial {
  my ($ctx, $d) = @_;
  my $name = $d->{name};
  return 'fact:' . join(',', sort keys %{ $d->{bad} }) if $d->{bad};
  return 'goto-sub-in-region' if $ctx->{has_goto_sub};
  return 'unparsed-statement' if grep { /\Q$name\E(?!\w)/ } @{ $ctx->{fallback_texts} };
  my @ev = grep { $_ ne 'handle-viv-arg' && $_ ne 'mutating-builtin-arg' }
           keys %{ $d->{ev} // {} };
  return 'event:' . join(',', sort @ev) if @ev;
  my $uc = $d->{uses} // {};
  return 'no-open-use' if !$uc->{q{fh-open}};
  my @bad = grep { !$FH_USE_OK{$_} } keys %$uc;
  return 'use:' . join(',', sort @bad) if @bad;
  return 'string-eval-in-scope'
    if grep { _fh_in_scope($d, $_) } @{ $ctx->{str_eval_toks} // [] };
  my $re = qr/\$\{?\s*\Q${\ substr($name, 1)}\E\b/;
  return 'nested-sub-in-scope'
    if grep { $_->[1] =~ $re && _fh_in_scope($d, $_->[0]) } @{ $ctx->{sub_blocks} // [] };
  return undef;
}

sub _ev {
  my ($ctx, $name, $event) = @_;
  return unless defined $name && $name =~ /^\$\w+$/;
  $ctx->{ev}{$name}{$event}++;
  if (my $k = $ctx->{fh_active}{$name}) {                 # the handle licence
    $ctx->{fh_decl}{$k}{ev}{$event}++;
  }
}

# #2341: record that plain `$name` is the BASE of a dereference.  NOT an
# event (an event is a boxing reason by itself); the verdict loop reads it
# together with _name_touched — see `deref-of-unwritten` in the legend.
sub _deref_base {
  my ($ctx, $name) = @_;
  return unless defined $name && $name =~ /^\$\w+$/;
  $ctx->{deref_base}{$name}++;
  _fh_bad($ctx, $name, 'deref-base');
}

# The base operand ID of a dereference: a plain `$name`, in parentheses or in
# an arm of a ternary too (perl vivifies the arm it takes).
sub _tw_deref_base {
  my ($ctx, $xo, $id) = @_;
  my $n = $xo->get_a_node($id);
  my $k = $xo->get_node_children($id) || [];
  if ($xo->is_internal_node_type($n)) {
    my $t = $n->{type} // '';
    my @arm = $t eq 'tree_val' && @$k == 1 ? @$k : $t eq 'ternary' ? @$k[1, 2] : ();
    _tw_deref_base($ctx, $xo, $_) for @arm;
    return;
  }
  _deref_base($ctx, $n->content) if ref($n) eq 'PPI::Token::Symbol' && !@$k;
}

# The same fact read off SOURCE TEXT, for the places the tree walk does not
# reach: a nested anon sub's body, a parse-failure fallback text, a regex /
# heredoc / backtick leaf.  Text-shaped and therefore over-firing, which is
# the safe direction here: the fact can only box a name that has NO write,
# and such a slot holds undef whichever way it is stored.
sub _text_deref_bases {
  my ($ctx, $text) = @_;
  return unless defined $text;
  $text = Pl::InterpScan::ungap($text);                         # `$ $r`, #7402
  _deref_base($ctx, '$' . $1)
    while $text =~ /\$(\w+)\s*->\s*[\[\{\@\%\$]/g;
  _deref_base($ctx, '$' . $1)
    while $text =~ /(?:[\@\%]|\$\#?)\$\{?(\w+)/g;
  _deref_base($ctx, '$' . $1)
    while $text =~ /(?:[\@\%]|\$\#?)\{\s*\$(\w+)\s*\}/g;
}

# Is a foreach LIST exactly one range expression `A..B` / `A...B`?  Takes the
# TOP-LEVEL PPI token list (structures like parens are single nested elements,
# so scanning the list IS the depth-0 scan).  Returns ([FROM tokens], [TO
# tokens]) or the empty list.  Shared oracle: Parser2 uses it to emit
# p-foreach-range(-raw), THIS module uses it to skip the foreach-alias veto —
# one definition of "the list is one range".
#
# Guard: exactly one top-level `..`/`...` operator, non-empty sides, and NO
# other top-level operator of lower-or-equal precedence — comma/fat-comma (a
# multi-element list), `? :` (range binds tighter than ternary: `1..$x ? 3 :
# 5` is `(1..$x) ? 3 : 5`), and assignments.
#
# Top-level WORDS: a bare list operator (`reverse 1..3`, `sort`, `join`) has
# the LOWEST precedence — it swallows the range (`reverse (1..3)`), so
# splitting at `..` would miscompile.  Named unaries (`length $s`) bind
# tighter and would be safe, but telling the two apart needs the param-spec
# table; a Word is accepted only in the two provably-tight shapes — an
# explicit-paren call `scalar(@a)` (Word followed by a Structure::List) or a
# method name (Word preceded by `->`).  Everything else rejects (including
# and/or/not/xor): a bare-word miss is only a skipped optimization.
my %RANGE_SPLIT_STOP = map { $_ => 1 }
  (',', '=>', '?', ':', '=',
   # #140: every `OP=` from the one set.  The hand-listed copy this replaces
   # omitted `&.= |.= ^.=`, so `for ($y |.= "a" .. 3)` split at the `..` and
   # ran 4 iterations where perl runs ONE (the range is the assignment's RHS).
   Pl::PExpr::TokenUtils::compound_assign_ops());
sub foreach_range_split {
  my ($parts) = @_;
  my @p = @$parts;
  my @at;
  for my $i (0 .. $#p) {
    my $e = $p[$i];
    if (ref($e) eq 'PPI::Token::Operator') {
      my $c = $e->content;
      push @at, $i and next if $c eq '..' || $c eq '...';
      return () if $RANGE_SPLIT_STOP{$c};
    }
    elsif (ref($e) eq 'PPI::Token::Word') {
      my $tight_call = $i < $#p && ref($p[$i + 1]) eq 'PPI::Structure::List';
      my $method     = $i > 0
        && ref($p[$i - 1]) eq 'PPI::Token::Operator'
        && $p[$i - 1]->content eq '->';
      return () unless $tight_call || $method;
    }
  }
  return () unless @at == 1 && $at[0] > 0 && $at[0] < $#p;
  return ([@p[0 .. $at[0] - 1]], [@p[$at[0] + 1 .. $#p]]);
}

# THE ALIAS EVENTS OF A CLOSURE BODY (#7621).  No tree walk enters an anonymous
# sub's body on its captures' behalf, and outside a closure every variable in an
# ALIASING LIST has its box, written or not: `for ($o) {...}', `map { ... } $o', a call's
# argument.  Those lists are read here from the body's tokens, each by the slot
# reading the walk uses outside a closure (_ev_foreach_alias_list), into a scratch
# context.  Returns two sets of names: those whose slot needs a box, and those
# handed as THEMSELVES to a callee that may write `$_[N]' -- a raw `my' is copied
# back at such a call (#2636, #7420), so only the foreach licence reads the second
# set (_elem_passed).
sub _closure_alias_facts {
  my ($ctx, $toks) = @_;
  my ($list, $args) = ({ ev => {} }, { ev => {} });
  for my $t (@$toks) {
    if (ref($t) eq 'PPI::Token::Word') {
      my $prev = $t->sprevious_sibling;
      next if $prev && $prev->isa('PPI::Token::Operator') && $prev->content eq '->';
      my $c = $t->content;
      if ($c eq 'for' || $c eq 'foreach') {
        my $up  = $t->parent;
        my @run = $up->isa('PPI::Statement::Compound')
          ? (grep { $_->isa('PPI::Structure::List') } $up->schildren)[0]
          : Pl::PExpr::TokenUtils::operand_run($t->snext_sibling);
        _ev_foreach_alias_list($list, \@run) if $run[0];
      }
      elsif ($c eq 'map' || $c eq 'grep') {
        my @run = Pl::PExpr::TokenUtils::call_operands(Pl::PExpr::TokenUtils::operand_run($t->snext_sibling));
        my $blk = shift @run;
        _ev_foreach_alias_list($list, \@run)
          if @run && $blk->isa('PPI::Structure::Block');
      }
      elsif (_may_write_args($ctx, $c)) {        # `NAME LIST', no parens
        my $next = $t->snext_sibling;
        _ev_foreach_alias_list($args, [Pl::PExpr::TokenUtils::operand_run($next)])
          if $next && ($next->isa('PPI::Token::Symbol') || $next->isa('PPI::Token::Word'));
      }
    }
    elsif ($t->isa('PPI::Token::Structure') && $t->content eq '(') {
      my $l = $t->parent;
      next if !$l->isa('PPI::Structure::List');
      _ev_foreach_alias_list($args, [$l]) if _is_user_call_list($ctx, $l);
    }
  }
  my (%aliased, %passed);
  $aliased{$_} = 1 for keys %{ $list->{ev} };
  for my $n (keys %{ $args->{ev} }) {
    $passed{$n}  = 1 if $args->{ev}{$n}{'foreach-alias-list'};
    $aliased{$n} = 1 if grep { $_ ne 'foreach-alias-list' } keys %{ $args->{ev}{$n} };
  }
  return (\%aliased, \%passed);
}

# May a sub called by NAME write its caller's variables?  An unseen one may; one
# of this file answers with its own body (writes_args, #189).
sub _may_write_args {
  my ($ctx, $name) = @_;
  my $info = $ctx->{known_subs}{$name};
  return ref $info ? ($info->{writes_args} ? 1 : 0) : _unseen_callee($ctx, $name);
}

# Is the paren LIST the argument list of a call that may write its arguments:
# `NAME(...)', `->m(...)', `->$m(...)', `->(...)', `&$c(...)', `&{...}(...)',
# `$h{cb}(...)'?
sub _is_user_call_list {
  my ($ctx, $l) = @_;
  my $p = $l->sprevious_sibling or return 0;
  return $p->content eq '->' ? 1 : 0 if $p->isa('PPI::Token::Operator');
  return 1 if $p->isa('PPI::Structure::Subscript');
  my $pp = $p->sprevious_sibling;
  my $arrow = $pp && $pp->isa('PPI::Token::Operator') && $pp->content eq '->';
  return $arrow || _may_write_args($ctx, $p->content) ? 1 : 0
    if $p->isa('PPI::Token::Word');
  my $cast = $pp && $pp->isa('PPI::Token::Cast');
  return $arrow || $cast || $p->content =~ /^&/ ? 1 : 0
    if $p->isa('PPI::Token::Symbol');
  return $cast && $p->isa('PPI::Structure::Block') ? 1 : 0;
}

# Region facts for one top-level statement (find() descends everywhere,
# including nested sub bodies — same coverage as the text region scan).
sub _tw_region_facts {
  my ($ctx, $stmt) = @_;

  # String-eval reachability: an `eval` WORD token.  Structural, so `eval`
  # inside a comment or string literal no longer boxes the whole region —
  # the W12 flagship win.
  #
  # A BLOCK eval is NOT a boxing event (#758, Kind-A `raw-block-eval`).  The
  # mechanism that needs a cell per name is the eval CAPTURE ALIST (#296-B1),
  # and that is a STRING-eval feature: the runtime resolves a free name in the
  # eval'd source against the alist, so the name must have a box to alias.
  # `eval {…}` is plain control flow — its body is compiled in place (walked
  # with the seam flag by `_tw_expr_parse`, so its writes are counted) and a
  # die unwinding past a raw `let` slot leaves the slot holding its last value,
  # which is exactly perl's `my` retention.  A STRING eval nested inside an
  # eval block still fires: find() descends, and that inner `eval` Word has no
  # Block sibling.  PPI is unambiguous here — `eval {` always lexes the brace
  # run as a Structure::Block, never a hash Constructor (probed s456af over
  # nine spellings).
  my $block_eval_free = Pl::Passes::enabled('raw-block-eval');
  # The same walk answers the handle licence's own question, "is there a
  # STRING eval here", which must not depend on `raw-block-eval' (#2006 (b)).
  $stmt->find(sub {
    my $ee = Pl::PExpr::TokenUtils::subst_e_count($_[1]) >= 2;       # `s///ee'
    return '' if !$ee && !Pl::PExpr::TokenUtils::eval_word($_[1]);
    my $next = $_[1]->snext_sibling;
    my $str  = $ee || !($next && $next->isa('PPI::Structure::Block'));
    push @{ $ctx->{str_eval_toks} }, $_[1] if $str;
    $ctx->{has_eval}     = 1 if $str || !$block_eval_free;
    return '';
  });

  # Names captured by nested anon subs (`sub { … }` blocks): Symbol tokens
  # plus $names inside interpolatable quote-likes ("…", qq, regexes,
  # backticks) — a "$x" in a closure body is a capture.  Comments and
  # single-quoted strings no longer count (text-scan false fires).
  # (A NAMED sub's block has its own name as the previous sibling, so only
  # anon subs are collected here — the named-sub case is the file-promotion
  # story, p-defcell, and is deliberately out of this scan.)
  my $blocks = $stmt->find(sub {
    $_[1]->isa('PPI::Structure::Block') && _anon_sub_body($_[1]);
  }) || [];
  # #760 (Kind-A `raw-closure-capture`): CAPTURE is not itself a boxing event.
  # A CL closure over a `let` binding shares that binding natively — mutable,
  # kept alive — so a raw slot serves a capture-and-read exactly as a box does,
  # and the per-iteration `let` inside %expand-foreach-range means a closure
  # made in a raw range loop still captures a FRESH binding per iteration
  # (probed: 10/20/30, not 30/30/30).  What a capture cannot serve is a real
  # boxing EVENT inside the closure body — `\$x`, `local`, a write, `tie`, a
  # regex target — because the body lowers through the v1 seam, where every
  # write goes through box-set machinery and needs a box to write into.
  # The oracle for "is there an event" is the one answerer of "is this
  # occurrence written" (TokenUtils::written_by), over the body's tokens.
  my $capture_needs_event = Pl::Passes::enabled('raw-closure-capture');
  for my $b (@$blocks) {
    my %cap;
    my @toks = $b->tokens;
    for my $t (@toks) {
      if ($t->isa('PPI::Token::Symbol')) {
        $cap{$1}++ if $t->content =~ /^(\$\w+)/;
      }
      elsif ($t->isa('PPI::Token::Quote::Double')
          || $t->isa('PPI::Token::Quote::Interpolate')
          || $t->isa('PPI::Token::QuoteLike::Backtick')
          || $t->isa('PPI::Token::QuoteLike::Command')   # qx{…}, #369
          || $t->isa('PPI::Token::QuoteLike::Readline')
          || $t->isa('PPI::Token::QuoteLike::Regexp')
          || $t->isa('PPI::Token::Regexp')
          || $t->isa('PPI::Token::HereDoc')) {
        my $c = $t->content;
        $c .= join '', $t->heredoc if $t->isa('PPI::Token::HereDoc');
        $c = Pl::InterpScan::ungap($c);                         # `$ x`, #7402
        $cap{$1}++ while $c =~ /(\$\w+)/g;
      }
    }
    next unless %cap;
    _text_deref_bases($ctx, $b->content);                       # #2341
    my $placed = $capture_needs_event ? Pl::PExpr::TokenUtils::placed_names(\@toks) : {};
    my ($aliased, $passed) = _closure_alias_facts($ctx, \@toks);   # #7621, #7620
    for my $n (keys %cap) {
      $ctx->{nested_sub}{$n} += $cap{$n};
      $ctx->{nested_sub_ev}{$n} = 1
        if !$capture_needs_event || $aliased->{$n}
           || $placed->{$n} || $placed->{''};
      $ctx->{elem_passed}{$n} = 1 if $passed->{$n};
    }
  }

  # #1140, the ARRAY half of the same region fact: a nested sub that NAMES an
  # array makes it escape.  Two differences from the scalar scan above, both
  # deliberate:
  #   * NAMED subs count too.  The scalar scan is anon-only because a named
  #     sub's capture of a file lexical is the promotion story (p-defcell);
  #     for an array the question is not where the storage lives but WHO CAN
  #     WRITE IT during a loop, and a named sub in the region can.
  #   * The capture alone escapes — there is no "…and the body carries a
  #     boxing event" narrowing (#760's `raw-closure-capture`).  A CL closure
  #     shares a raw let SLOT natively, which is what makes that narrowing
  #     sound for a scalar; an array's elements are a different question and
  #     a read-only capture is not provable from here.
  # Text-shaped over the block's source, therefore over-firing — the safe
  # direction for an escape.  `$name[` catches an element write; `@$r` and
  # `@{…}` name no array, so they are not matched.
  my $subblocks = $stmt->find(sub {
    return '' unless $_[1]->isa('PPI::Structure::Block');
    return Pl::Binder::_is_cv_block($_[1]);
  }) || [];
  for my $b (@$subblocks) {
    my $c = Pl::InterpScan::ungap($b->content);
    _arr_esc($ctx, $1, 'nested-sub')       while $c =~ /(\@\w+)/g;
    _arr_esc($ctx, '@' . $1, 'nested-sub') while $c =~ /\$(\w+)\s*\[/g;
    # The handle licence (#2006 (b)): a nested sub — named OR anonymous —
    # IN A DECLARATION'S SCOPE that so much as mentions the handle's name may
    # hold it past the block (_fh_decl_verdict asks, text-shaped: over-firing
    # is the safe direction for a deny).
    push @{ $ctx->{sub_blocks} }, [$b, $c];
  }
  # The handle licence's facts, all independent of every PCL_OPT switch (the
  # licence is not an optimisation, so `none' must not move it): the STRING
  # evals (`str_eval_toks', collected by the eval walk at the top of this
  # function — a block eval is plain control flow) and a `goto &sub'.
  $ctx->{has_goto_sub} = 1 if $stmt->content =~ /\bgoto\s*&/;
}

# ---------------------------------------------------------- statement walk

# $uctx: use-class for the statements' root expressions ('bool' inside
# if/while/unless conditions) — consumed by the B-regime read classifier.
sub _tw_stmts {
  my ($ctx, $stmts, $uctx, $same_scope) = @_;
  # A statement list is a BLOCK unless the caller says otherwise (a compound's
  # condition / loop head): the handle licence's declaration keys opened in
  # it end with it (see _fh_open_decl).
  local $ctx->{fh_active} = { %{ $ctx->{fh_active} // {} } } if !$same_scope;
  for my $s (grep { ref $_ && $_->significant } @$stmts) {
    _tw_stmt($ctx, $s, $uctx);
  }
}

sub _tw_stmt {
  my ($ctx, $s, $uctx) = @_;
  return unless $s->isa('PPI::Statement');
  my $r = ref $s;

  # Named sub: its body is its OWN region (analyzed when the sub is lowered);
  # outer names it captures are handled by the nested-sub/file-lexical
  # machinery, and a `my` inside it is invisible at this region's level.
  return if $s->isa('PPI::Statement::Sub')
         && !$s->isa('PPI::Statement::Scheduled');

  if ($s->isa('PPI::Statement::Compound')) {
    # a condition-`my' handle's declaration key lives exactly as long as the
    # construct (its close is emitted at the enclosing block's exit)
    local $ctx->{fh_active} = { %{ $ctx->{fh_active} // {} } };
    my @k = $s->schildren;
    my ($kw) = grep { $_->isa('PPI::Token::Word') } @k;
    if ($kw && $kw->content =~ /^for(?:each)?$/) {
      # foreach loop variable (my or plain) is an ALIAS into the list —
      # EXCEPT `for my $v (A..B)`: a sole-range list has nothing to alias
      # (range elements are fresh values, perl-side read-only), so count it
      # as this region's declaration of the name instead of vetoing.  That
      # lets the counting-loop lowering bind the var RAW
      # (p-foreach-range-raw); every other veto (capture, \$v, local,
      # eval-in-region, multi-decl/shadowing) still applies from the body
      # walk.  Plain (non-my) loop vars are dynamically-scoped globals a
      # callee can see — always the alias veto, never raw.
      my ($var) = grep { $_->isa('PPI::Token::Symbol') } @k;
      my $is_my_var = 0;      # hoisted: #1140's array-alias record reads it
      if ($var) {
        my $is_my = do {
          my $prev;
          for my $e (@k) { last if $e == $var; $prev = $e }
          $prev && $prev->isa('PPI::Token::Word') && $prev->content eq 'my';
        };
        $is_my_var = $is_my ? 1 : 0;
        my ($list) = grep { $_->isa('PPI::Structure::List') } @k;
        my @lp = $list
          ? (map { $_->schildren } grep { $_->isa('PPI::Statement') } $list->children)
          : ();
        if ($is_my && @lp && foreach_range_split(\@lp)) {
          $ctx->{decl_count}{$var->content}++;
          # p-foreach-range(-raw) binds this var itself each iteration —
          # never a str-buffer slot (there is no buffer to append into)
          $ctx->{foreach_var}{$var->content} = 1;
        } else {
          _ev($ctx, $var->content, 'foreach-alias');
          # #862 ARM A (the boxed-aggregates design's §4.4 "proven arm"): a
          # `my` loop variable whose ONLY event is this very alias is read
          # ONLY, so the loop never needs the element's IDENTITY and the
          # elements need not be promoted to boxes.  Record the my-spelling;
          # the verdict loop turns "reasons == exactly [foreach-alias]" into
          # foreach_ro.  A PLAIN (non-my) loop var is excluded here and not
          # merely by the verdict: it is a dynamically-scoped global a callee
          # can read AND write, and the cell arm would then store a raw value
          # where the callee's write needs a box.
          $ctx->{foreach_my_alias}{$var->content}++ if $is_my;
        }
      }
      my ($list2) = grep { $_->isa('PPI::Structure::List') } @k;
      my @lp2 = $list2
        ? (map { $_->schildren } grep { $_->isa('PPI::Statement') } $list2->children)
        : ();
      # Same veto, one shape over: `for ($x) { $_ = … }` — see
      # _ev_foreach_alias_list.  The statement-MODIFIER spelling of the same
      # loop vetoes from _tw_stmt_expr, through the same helper.
      _ev_foreach_alias_list($ctx, \@lp2);
      # #1140: every array NAMED in the foreach LIST is ALIASED by this loop
      # variable, so whether it escapes depends on that variable's own
      # read-only verdict — which the verdict loop computes first, and then
      # reads back through arr_alias_by.  A PLAIN (non-`my`) loop variable,
      # `$_` included, is a dynamically-scoped global a callee can write, so
      # it is recorded under the name '' which no verdict can clear.
      _arr_alias_list($ctx, $list2, ($var && $is_my_var) ? $var->content : '');
    }
    # #1140: the loop BODY is the region `written_in` is asked about, keyed by
    # that block's refaddr — the same PPI object Parser2's foreach lowering
    # holds.  ONE id per loop, taken from the first block, so a write in the
    # `continue` block lands on the body's id too (it runs during the loop
    # just the same).
    my ($body_blk) = grep { $_->isa('PPI::Structure::Block') } @k;
    my $loop_rid = ($kw && $kw->content =~ /^for(?:each)?$/ && $body_blk)
                   ? refaddr($body_blk) : undef;
    for my $k (@k) {
      if ($k->isa('PPI::Structure::Condition')) {
        # if/while/unless/until condition: the root expression is truth-
        # tested — 'bool' use class (licenses raw-string, blocks raw-numeric)
        # — except a while / until loop that ENDS its block, whose condition
        # is also the loop's value (_loop_cond_uctx).
        my $cu = ($kw && $kw->content =~ /^(?:while|until)$/)
               ? _loop_cond_uctx($s) : _if_cond_uctx($s, $k);
        _tw_stmts($ctx, [$k->schildren], $cu, 1);   # same scope: the construct
      }
      elsif ($k->isa('PPI::Structure::For')
          || $k->isa('PPI::Structure::List')
          || $k->isa('PPI::Structure::Block')) {
        my $open = defined $loop_rid && $k->isa('PPI::Structure::Block');
        push @{ $ctx->{region} }, $loop_rid if $open;
        local $ctx->{loop_depth} = $ctx->{loop_depth} + 1
          if $kw && $kw->content =~ /^(?:for(?:each)?|while|until)$/ && $k->isa('PPI::Structure::Block');
        _tw_stmts($ctx, [$k->schildren], undef,
                  !$k->isa(q{PPI::Structure::Block}));   # a loop head is the construct
        pop @{ $ctx->{region} } if $open;
      }
    }
    return;
  }

  if ($s->isa('PPI::Statement::Break')) {
    # `return EXPR` (etc.) lowers via _lower_expr — never the native
    # statement-root setf — so root writes here are seam-embedded.
    my @k = grep { !_semi($_) } $s->schildren;
    shift @k if @k && $k[0]->isa('PPI::Token::Word');
    _tw_stmt_expr($ctx, \@k, 0) if @k;
    return;
  }

  if ($r eq 'PPI::Statement'
      || $r eq 'PPI::Statement::Variable'
      || $r eq 'PPI::Statement::Expression') {
    # Statement::Expression appears inside conditions/lists — those lower via
    # _lower_expr (seam for any write), not the native statement-root path.
    # So does a C-style for's CONDITION, although PPI builds it as a plain
    # Statement (_is_loop_head_expr) -- except for the ++/-- licence of its root,
    # which #1105 settled in the runtime (see _is_loop_head_expr).
    my $cfor_cond = _is_loop_head_expr($s);
    my $native_root = $r ne 'PPI::Statement::Expression' && !$cfor_cond;
    _tw_stmt_expr($ctx, [$s->schildren], $native_root, $uctx, $cfor_cond);
    return;
  }

  return if $s->isa('PPI::Statement::Null')
         || $s->isa('PPI::Statement::End')
         || $s->isa('PPI::Statement::Data');

  # Include/Package/Scheduled/Given/When/unknown: no tree parse — the names
  # are read from this statement's tokens (conservative).
  _fallback($ctx, $s);
}

sub _fallback {
  my ($ctx, @elems) = @_;
  push @{ $ctx->{fallback_texts} }, join(' ', map { $_->content } @elems);
  push @{ $ctx->{fallback_elems} }, @elems;
}

sub _semi {
  my ($e) = @_;
  return $e->isa('PPI::Token::Structure') && $e->content eq ';';
}

# THE C-FOR CONDITION IS NOT A STATEMENT ROOT (#6149, s548d; ir-spec §6.2).
# PPI builds the three sections of `for (INIT; COND; STEP)` as statements, and
# Parser2::_lower_cfor_stmt lowers INIT and STEP as statements -- but COND
# through _lower_expr, the generic expression path, whose value the loop
# READS.  A root licence there (a coercing compound's raw twin, %RAW_COMPOUND;
# the native `$x = RHS` setf) left the variable raw while the emitted `p-decf`
# / `p-my-=` stored through box-set, i.e. nowhere: `for (; $m -= 2; )` never
# ended.  The section is named by Pl::Stmt::compound_shape, the record the
# emitter itself lowers from, so the detector and the emitter cannot disagree
# about which statement it is.  Both walks reach it here: the block's walk of
# the compound, and the C-for's own re-analysis, which hands the sections over
# as a flat statement list.
#   ONE licence survives, by #1105's ruling (DECIDED s469bh): a `++` / `--`
# that IS the condition (`for (my $i = N; $i--; )`) keeps the A-num raw slot.
# It lowers through the value-consuming p-pre-- / p-post-- family, whose
# %p-incdec-store-form stores back into a raw symbol place -- the runtime half
# #1105 chose over a boxing event so as to keep exactly this counter raw.  The
# `=` and compound macros have no such store-back, so their licence goes.
#   A FOREACH LIST is the same case (#7855, s555w): PPI wraps `($n += 1)` of
# `for ($n += 1) { }` in a plain Statement, the lowering reads the list through
# the expression path, and the store went nowhere -- since #7070 it dies.
sub _is_loop_head_expr {
  my ($s) = @_;
  my $for = $s->parent;
  return 0 if !$for || !($for->isa('PPI::Structure::For') || $for->isa('PPI::Structure::List'));
  my $c = $for->parent;
  return 0 unless $c && $c->isa('PPI::Statement::Compound');
  my $sh = Pl::Stmt::compound_shape($c);
  return 1 if $sh->{ckind} eq 'foreach';
  return ($sh->{ckind} eq 'for-c' && $sh->{cond}
          && refaddr($sh->{cond}) == refaddr($s)) ? 1 : 0;
}

# THE USE CLASS OF A LOOP CONDITION (#4281, s537a; ir-spec §6.2).  A while /
# until loop -- compound or statement modifier, `do {} while` included -- is
# worth its condition's LAST VALUE, and that value is what a sub, a file or a
# do / eval / map block whose last statement is the loop answers.  There the
# condition is a VALUE read, not a truth test: a variable read only as `bool`
# is frozen to a string slot that reads an undef as "" (t/op/loopctl.t
# [perl #73618]: `my $i = undef; while ($i) { }` as a sub's body answered "").
# "Ends its block" = no statement that RUNS follows it in the same block or
# file -- a superset of the positions whose value reaches a reader, which only
# costs a raw-string verdict.  Everywhere else the condition stays `bool`.
sub _loop_cond_uctx {
  my ($st) = @_;
  return 'bool' if !$st;
  for (my $n = $st->snext_sibling; $n; $n = $n->snext_sibling) {
    next if _semi($n)
         || $n->isa('PPI::Statement::Null')    || $n->isa('PPI::Statement::End')
         || $n->isa('PPI::Statement::Data')    || $n->isa('PPI::Statement::Scheduled')
         || $n->isa('PPI::Statement::Package') || $n->isa('PPI::Statement::Sub')
         || ($n->isa('PPI::Statement::Include') && ($n->type // '') =~ /^(?:use|no)$/);
    return 'bool';
  }
  return undef;   # opaque: the loop's value may be read
}

# THE USE CLASS OF AN if / unless CONDITION (#7421; the sibling of the loop
# rule above).  When no branch runs, the statement's value IS the condition's:
# `sub f { ...; return "bad: $e" if $e }` answers $e itself, undef included,
# and `do { 1 unless $ref }` the reference.  So the LAST condition of a chain
# without an `else` is a VALUE read where the statement's value can reach a
# reader: it ends its block, and so does every if / unless / bare block around
# it, out to a sub, do, eval or map body or the file.  A loop's body has no
# reader.  $COND is a compound's condition structure (absent: a modifier).
sub _if_cond_uctx {
  my ($st, $cond) = @_;
  return 'bool' if !$st;
  if ($cond) {
    for (my $n = $cond->snext_sibling; $n; $n = $n->snext_sibling) {
      return 'bool' if $n->isa('PPI::Token::Word');       # elsif / else
    }
  }
  while ($st) {
    return 'bool' if defined _loop_cond_uctx($st);         # not its block's last
    my $b = $st->parent;
    return undef if !$b || !$b->isa('PPI::Structure::Block');
    my $up = $b->parent;
    return undef if !$up || !$up->isa('PPI::Statement::Compound');
    return 'bool' if ($up->type // '') =~ /^(?:for|foreach|while|until)$/;
    $st = $up;
  }
  return undef;
}

# `for ($x, $y) { $_ = … }` and its statement-modifier spelling
# `$_ = … for ($x)`: the loop var ALIASES each scalar list operand, so a write
# through it must reach that variable itself.  The list is evaluated once into
# a vector, and only a BOX carries the write back; a raw slot silently dropped
# it (probed s361 against perl: `alias=orig`, perl says `alias=written`).  Veto
# the raw slot of every bare `$name` operand — an element or a deref (`$h{k}`,
# `$$r`) needs nothing here, it already arrives as a live box.  BOTH lowering
# sites build the list the same way (ExprToCL::foreach_list_form), so both must veto the same way.
#
# This veto is a SUPERSET of what the list's emission needs (ExprToCL::
# foreach_list_form reads the tree): it splits past `or' / `and' / `xor', and
# `for ($x, @a)' vetoes `$x', which p-flatten-args still aliases.  A superset is
# the only safe direction for a veto.
# A magic-lvalue foreach alias — `for (substr($x,…))` / pos / vec — binds the
# loop var to a write-through cell (p-substr-lvalue-cell), so a write to the
# loop var mutates the SCALAR ARG $x.  VarAnnotator otherwise sees no write to
# $x and would raw-slot it, leaving the cell nothing to write back into.  Veto
# $x's raw slot (force-box) so the write-through works.  ONE comma walk, the
# slot walk of _ev_foreach_alias_list below, for every spelling: the sole
# element (the paren-less `substr $x, …` included, #4308), one of several
# single values (#4581), one element of a list the flattener spreads (#4684:
# ExprToCL's place table gives that one its cell).  The call's
# target is the first Symbol
# inside the parens, or the token right after the Word.  (_ev_foreach_magic_slot.)

# Is this slot a magic-lvalue call?  (The list itself is written from the tree:
# ExprToCL::foreach_list_form.)
# `substr(...)` / `pos(...)` / `vec(...)` is Word + argument-List.  The
# PAREN-LESS call is the same element (#4308): `substr` and `vec` are list
# operators, so `substr $s, 0, 1` swallows the rest of the element up to a
# low-precedence `or` / `and` / `xor` (perl dies on a fifth argument), and
# `pos` is a named unary that takes exactly one scalar (`pos $s`).  t/op/
# magic.t builds every caret name through `for (substr $v, 0, 1) { $_ = ... }`.
sub _magic_lvalue_call_head {
  my ($sig) = @_;
  return undef unless @$sig >= 2 && ref($sig->[0]) eq 'PPI::Token::Word';
  my %head = (substr => 'p-substr', pos => 'p-pos', vec => 'p-vec');
  my $name = $sig->[0]->content;
  my $h = $head{$name} or return undef;
  if (ref($sig->[1]) eq 'PPI::Structure::List') {
    return @$sig == 2 ? $h : undef;
  }
  if ($name eq 'pos') {
    return (@$sig == 2 && ref($sig->[1]) eq 'PPI::Token::Symbol'
            && $sig->[1]->content =~ /^\$/) ? $h : undef;
  }
  return undef unless ref($sig->[1]) eq 'PPI::Token::Symbol'
                   || ref($sig->[1]) eq 'PPI::Token::Magic';
  for my $t (@{$sig}[1 .. $#$sig]) {
    return undef if ref($t) eq 'PPI::Token::Operator'
                 && $t->content =~ /^(?:or|and|xor|not)$/;
  }
  return $h;
}

sub _ev_foreach_magic_slot {
  my ($ctx, $slot) = @_;
  return unless _magic_lvalue_call_head($slot);
  my $inner = $slot->[1]->isa('PPI::Structure::List') ? $slot->[1] : undef;
  my $arg = $inner ? $inner->find_first('PPI::Token::Symbol')
          : $slot->[1]->isa('PPI::Token::Symbol') ? $slot->[1] : undef;
  _ev($ctx, $arg->content, 'magic-lvalue-arg')
    if $arg && $arg->content =~ /^\$/;
}

# `do { $x }' is $x itself (#1008): in an aliasing list, or under `\', the
# variable needs its box.  A block of several statements answers a copy (probed).
sub _ev_do_tails {
  my ($ctx, $parts) = @_;
  for my $do (grep { ref($_) eq 'PPI::Token::Word' && $_->content eq 'do' } map { $_->isa('PPI::Token') ? $_ : $_->tokens } @$parts) {
    my $b = $do->snext_sibling;
    next if !$b || !$b->isa('PPI::Structure::Block') || $b->schildren != 1;
    for my $t (($b->schildren)[0]->tokens) {
      _ev($ctx, $t->content, 'do-tail-alias')
        if ref($t) eq 'PPI::Token::Symbol' && $t->content =~ /^\$\w+$/ && $t->symbol eq $t->content
        && Pl::PExpr::TokenUtils::written_by($t) =~ /^(?:alias|ref)\z/;
    }
  }
}

# A TERNARY slot `$c ? $x : $y` IS its chosen arm (#7111), so each arm is an
# aliasing slot.  Every piece after the first `?` is taken, a nested ternary's
# condition included: a superset, the safe direction for a veto.
sub _ev_foreach_ternary_slot {
  my ($ctx, $slot) = @_;
  my (@arm, $in);
  for my $e (@$slot) {
    if ($e->isa('PPI::Token::Operator') && $e->content =~ /^[?:]$/) { $in = 1; push @arm, [] }
    elsif ($in)                                                    { push @{ $arm[-1] }, $e }
  }
  local $ctx->{ternary_arm} = 1;
  _ev_foreach_alias_list($ctx, $_) for grep { @$_ == 1 } @arm;
}

sub _ev_foreach_alias_list {
  my ($ctx, $parts) = @_;
  # The list arrives wrapped differently per spelling: the block form hands
  # over the list's Statement children, the modifier form the parens.  One
  # shared peeler, so this veto and the rewrite it protects can never disagree
  # about what the sole element is (#263).
  my @sig = Pl::Parser::_foreach_list_unwrap($parts);
  # An operand handed on as itself -- `for (reverse $x)', `sort', `grep' -- is
  # the body's to write: the one answerer knows the ways (written_by).
  for my $t (map { $_->isa('PPI::Token') ? $_ : $_->tokens } @sig) {
    _ev($ctx, $t->content, 'foreach-alias-list')
      if ref($t) eq 'PPI::Token::Symbol' && $t->content =~ /^\$\w+$/ && $t->symbol eq $t->content
      && Pl::PExpr::TokenUtils::written_by($t) eq 'alias';
  }
  # One operand per top-level comma; only a lone bare scalar in a slot counts
  # (anything longer is an expression, whose value is already a fresh box).
  my @slot;
  for my $e (@sig, undef) {
    if (!defined $e
        || ($e->isa('PPI::Token::Operator') && $e->content =~ /^(?:,|=>)$/)) {
      _ev($ctx, $slot[0]->content,
          $ctx->{ternary_arm} ? 'foreach-alias-ternary' : 'foreach-alias-list')
        if @slot == 1 && $slot[0]->isa('PPI::Token::Symbol')
        && $slot[0]->content =~ /^\$\w+$/;
      _ev_foreach_magic_slot($ctx, \@slot) if @slot >= 2;
      _ev_foreach_ternary_slot($ctx, \@slot) if @slot >= 5;
      # A LIST SLICE `(LIST)[I]` aliases the list's own elements (#4682), and
      # so does a nested paren group (a list is flat), so their slots are
      # aliasing slots too -- the same veto, one level in.
      _ev_foreach_alias_list($ctx, [$slot[0]])
        if @slot && $slot[0]->isa('PPI::Structure::List')
        && (@slot == 1
            || (@slot == 2 && $slot[1]->isa('PPI::Structure::Subscript')
                && $slot[1]->content =~ /^\[/));
      # `scalar(E)` is E itself (#4685): its operand is the aliasing slot.
      _ev_foreach_alias_list($ctx, [$slot[1]])
        if @slot == 2 && $slot[0]->isa('PPI::Token::Word')
        && $slot[0]->content =~ /^(?:CORE::)?scalar$/
        && $slot[1]->isa('PPI::Structure::List');
      @slot = ();
      next;
    }
    push @slot, $e;
  }
}

# #1140: record every array NAMED in a foreach LIST as ALIASED BY $varname.
# The loop variable aliases the list's elements, so a write through it reaches
# the array — and whether that can happen is exactly the loop variable's own
# read-only verdict, which the array verdict loop reads back through here.
# $varname '' means a PLAIN (non-`my`) loop variable, `$_` included: a
# dynamically-scoped global a callee can write, so no verdict clears it.
#
# Text-shaped over the list's source, therefore over-firing — the safe
# direction for an escape (`for my $x (scalar(@a))` aliases nothing and is
# recorded anyway).  Takes either the PPI list structure (the block spelling)
# or the modifier spelling's token run.
sub _arr_alias_list {
  my ($ctx, $list, $varname) = @_;
  return unless defined $list;
  my $c = ref($list) eq 'ARRAY'
        ? join(' ', map { $_->content } grep { ref $_ } @$list)
        : $list->content;
  $c = Pl::InterpScan::ungap($c);
  $ctx->{arr_alias_by}{$1}{$varname} = 1       while $c =~ /(\@\w+)/g;
  $ctx->{arr_alias_by}{'@' . $1}{$varname} = 1 while $c =~ /\$(\w+)\s*\[/g;
}

sub _tw_stmt_expr {
  # $CFOR_COND: the statement is a C-for condition, whose ROOT ++/-- keeps
  # its raw licence (_is_loop_head_expr).
  my ($ctx, $parts, $native_root, $uctx, $cfor_cond) = @_;
  my @parts = grep { ref $_ && $_->significant && !_semi($_) } @$parts;
  return unless @parts;

  _ev_do_tails($ctx, \@parts);
  # Trailing statement modifier: `EXPR if COND` — the native setf path
  # requires !$mod (D12), so root writes under a modifier box (write-cond);
  # while/until/for modifiers lower whole-statement via v1 → same treatment.
  my ($expr, $mod, $cond) = Pl::Parser2::_split_modifier(\@parts);
  if ($mod) {
    _tw_stmt_expr($ctx, $cond, 0,
                  $mod =~ /^(?:while|until)$/ ? _loop_cond_uctx($parts[0]->parent)
                : $mod =~ /^(?:if|unless)$/   ? _if_cond_uctx($parts[0]->parent)
                                              : 'bool');
    if ($mod =~ /^for(?:each)?$/) {
      _ev_foreach_alias_list($ctx, $cond);
      # #1140: the modifier spelling's loop variable is always `$_` — a
      # global, hence the unclearable '' name.
      _arr_alias_list($ctx, $cond, '');
    }
    local $ctx->{cond} = 1;
    _tw_expr_parse($ctx, $expr, 0);
    return;
  }
  # Perl parses `$x = A, B` as `($x = A), B`, so Parser2's native token split
  # DECLINES any statement carrying a depth-0 operator below assignment
  # precedence and hands the whole thing to the generic machinery — where
  # every write is a box-set that cannot store into a raw slot.  Such a write
  # is therefore not a native root for this walk either: ONE predicate, both
  # models (Parser2::_tail_below_assign_prec).
  #
  # Until #77 this agreement held by ACCIDENT, and Parser2's own comment said
  # so: the shape where the two models disagree is the parenless list-op call
  # (`$x = f 1, 2` — PExpr folds the comma into the CALL, so the parse root is
  # the `=` and this walk saw a native root, while the token split saw the
  # comma and rerouted).  A funcall root was never a proven write shape, so
  # the name was boxed anyway.  With `raw-return-family` it can be proven, and
  # the write went to a raw slot through p-my-= — storing nothing at all.
  $native_root = 0
    if $native_root && Pl::Parser2::_tail_below_assign_prec(\@parts);
  # The append spelling (append_rest): the root `=` arm below counts it as a
  # `.=` write, so the str-buffer verdict sees the same writes Parser2 emits.
  local $ctx->{append_root} =
    ($native_root && append_rest(\@parts)) ? $parts[0]->content : undef;
  _tw_expr_parse($ctx, \@parts, $native_root, $uctx, $cfor_cond);
}

# An append to $name: is it inside a loop its declaration is outside of?
sub _append_seen {
  my ($ctx, $name) = @_;
  $ctx->{append_in_loop}{$name} = 1
    if $ctx->{loop_depth} > ($ctx->{decl_loop}{$name} // 0);
}

# An anonymous sub's body: past a prototype, a signature or attributes too
# (`sub (&) {...}`, `sub :lvalue {...}`; #3368 R9 -- the one reading, Binder's).
sub _anon_sub_body {
  my ($b) = @_;
  my $up = $b->parent;
  return 0 if $up && $up->isa('PPI::Statement::Sub');
  return Pl::Binder::_is_cv_block($b);
}

sub _tw_expr_parse {
  my ($ctx, $parts, $native_root, $uctx, $cfor_cond) = @_;
  my @parts = grep { ref $_ && $_->significant } @$parts;
  return unless @parts;

  # Expression-embedded blocks (do/map/grep/sort/eval{} …): the analysis
  # parse below leaves their bodies UNCOMPILED (opaque lambda nodes, invisible
  # to the tree walk), and they lower inside the v1 seam, where every write
  # is a box-set.  Walk their statements STRUCTURALLY with the seam flag so all
  # writes count as write-embedded.  Sub-blocks are closures: the nested-sub
  # region fact owns those.
  for my $b (@{ _tw_top_blocks(\@parts) }) {
    next if _anon_sub_body($b);
    # `print {$fh} …' — the block is the FILEHANDLE, and the tree walk below
    # meets its content in the `filehandle' node (the handle licence's `fh'
    # class, #2006 (b)); walking it here as a statement would record the same
    # `$fh' as an opaque read.  Only the lone-scalar spelling is skipped.
    next if _print_fh_block_scalar($b);
    local $ctx->{seam} = 1;
    _tw_stmts($ctx, [$b->schildren]);
  }

  # D7 (extended): PExpr parses DESTRUCTIVELY rewrite shared token content
  # (`=>` → `,`) AND store parse-state keys on the elements (the analysis
  # parse runs BEFORE later `use constant`/sub registrations, so a stale
  # `_bareword_string` here poisons the real parse — the split.t `nought`
  # bug).  Snapshot/restore both, via the shared Parser2 helper.
  my $snap = Pl::Parser2::_ppi_state_snapshot(@parts);

  # ANALYSIS-ONLY parse (PExpr `analysis_only`, Phase B1): the embedded
  # blocks' bodies are not compiled at all — no structural lowering through
  # the `_v2_embed` hook, no v1 text compile — so nothing here can emit or
  # recurse into Parser2, and the parser's emission buckets need no
  # save/redirect/restore.  (Before B1 this parse compiled every block body
  # through v1 into a scratch section and threw the text away: ~900 discarded
  # block compiles per corpus, measured s411.)
  my $p = $ctx->{host}->fallback_parser;
  my $ok = eval {
    # (The `local $SIG{__WARN__} = sub {}` that used to sit here silenced ONE
    # line — PExpr's "Handle single node of unknown type" warn before its
    # decline die.  That warn is gone since task #339, so the workaround left
    # with its cause; an analysis parse that has something real to say should
    # say it.)
    my $expr_o = Pl::PExpr->new(
      e             => \@parts,
      environment   => $ctx->{host}->environment,
      parser        => $p,
      analysis_only => 1,
    );
    my ($root, $decls) = $expr_o->parse_expr_to_tree(\@parts);
    for my $d (@{ $decls // [] }) {
      my $var = $d->{var} // '';
      # #1140: an `@name` declaration is the ARRAY family's entry point.  A
      # `my` decl is the only one that can carry a verdict — `our`/`state`/
      # `local` name a package or persistent cell a callee can reach, so they
      # escape (and `local @a` on a lexical is not legal perl anyway).
      if ($var =~ /^\@\w+$/) {
        if ($d->{type} eq 'my') { $ctx->{arr_decl}{$var}++ }
        else                    { _arr_esc($ctx, $var, "decl-$d->{type}") }
        next;
      }
      next unless $var =~ /^\$\w+$/;
      if    ($d->{type} eq 'my')    { $ctx->{decl_count}{$var}++; $ctx->{decl_loop}{$var} = $ctx->{loop_depth} }
      elsif ($d->{type} eq 'local') { _ev($ctx, $var, 'local') }
      # our/state: package/persistent cells — never raw-let candidates here
    }
    # #2880: a bare `my $x;` statement READS nothing -- it declares an undef
    # slot.  It records the `undef-decl` class (opaque to every verdict but
    # the str-buffer licence, which reads it through %STRBUF_USE) instead of
    # the opaque leaf read the generic walk would record.
    my $bare = _tw_bare_my_decl($expr_o, $root, $decls, $native_root && !$ctx->{seam});
    if (defined $bare) { _use($ctx, $bare, 'undef-decl') }
    else {
      # read (and deleted) by the ROOT node's _tw_walk alone -- see there.
      # (Not `incdec_root`: that key is the root ++/-- COUNT per name.)
      local $ctx->{cfor_cond_root} = ($cfor_cond && !$ctx->{seam}) ? 1 : 0;
      _tw_walk($ctx, $expr_o, $root, $native_root && !$ctx->{seam}, $uctx, 1);
    }
    1;
  };

  Pl::Parser2::_ppi_state_restore($snap);

  _fallback($ctx, @parts) if !$ok;
}

# Is block $b the `{$fh}' of `print {$fh} …' / `printf' / `say' (bare or
# parenthesised), holding nothing but one plain scalar?
my %PRINT_FN = map { $_ => 1 } qw(print printf say);
sub _print_fh_block_scalar {
  my ($b) = @_;
  my @in = map { $_->isa('PPI::Statement') ? $_->schildren : $_ } $b->schildren;
  return 0 if !(@in == 1 && $in[0]->isa('PPI::Token::Symbol')
             && $in[0]->content =~ /^\$\w+$/);
  my $prev = $b->sprevious_sibling;
  if (!$prev) {                         # print({$fh} …): first in the parens
    my $st = $b->parent;
    my $list = $st && $st->parent;
    return 0 if !($list && $list->isa('PPI::Structure::List')
               && $st->schild(0) == $b);
    $prev = $list->sprevious_sibling;
  }
  return $prev && $prev->isa('PPI::Token::Word') && $PRINT_FN{ $prev->content } ? 1 : 0;
}

# Top-most Structure::Block descendants of the expression parts (blocks
# nested inside a found block are reached via the statement walk instead).
sub _tw_top_blocks {
  my ($parts) = @_;
  my @found;
  for my $part (@$parts) {
    next unless $part->isa('PPI::Node');
    if ($part->isa('PPI::Structure::Block')) {
      push @found, $part;
      next;
    }
    my $inner = $part->find(sub {
      my $b = $_[1];
      return 0 unless $b->isa('PPI::Structure::Block');
      # skip blocks contained in another block below $part
      my $up = $b->parent;
      while ($up && $up != $part) {
        return 0 if $up->isa('PPI::Structure::Block');
        $up = $up->parent;
      }
      return 1;
    }) || [];
    push @found, @$inner;
  }
  return \@found;
}

# ------------------------------------------------------------- tree walk

# $uctx (B-regimes): the use class this subtree's VALUE is consumed under —
# 'num' / 'str' / 'bool' / undef (= opaque, the conservative default).  It
# reaches plain-$scalar Symbol leaves via _use; every consuming node sets its
# operands' classes from the whitelist tables (its own incoming $uctx only
# passes through value-transparent wrappers: parens/tree_val, unary +,
# ternary branches, and &&/||-in-bool).
# $aread (#1140) is the ARRAY licence of this subtree's POSITION: true when
# an `@name` leaf found here is only READ (its values copied or inspected),
# false — the default — when the position hands the array somewhere this walk
# cannot follow, which escapes.  Deliberately the unsafe-by-default polarity:
# a spelling nobody classified costs an optimization, never a value.
sub _tw_walk {
  my ($ctx, $xo, $id, $root_native, $uctx, $aread) = @_;
  # The C-for condition's ROOT ++/-- licence (_is_loop_head_expr): set by
  # _tw_expr_parse for the root walk only, and taken by its first call -- this
  # one -- so no node below the root, and no nested parse, ever sees it.
  my $cfor_cond_root = delete $ctx->{cfor_cond_root};
  my $node = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];

  if ($xo->is_internal_node_type($node)) {
    my $t = $node->{type} // '';
    if ($t eq 'funcall' && @$kids) {
      my $f = $xo->get_a_node($kids->[0]);
      my $fname = (ref($f) eq 'PPI::Token::Word') ? $f->content : '';
      my $mark = $MUTATING_FN{$fname}     ? 'mutating-builtin-arg'
               : $HANDLE_VIV_FN{$fname}   ? 'handle-viv-arg'
               : $TIE_FN{$fname}          ? 'tie-target'
               : $fname eq 'pos'          ? 'pos-arg'
               : arg_writing_builtin($fname, $#$kids)
                                          ? 'mutating-builtin-arg'  # 4-arg substr / select
               :                            undef;
      if ($mark) {
        # The operands it writes, by position (arg_writing_builtin): both
        # handles of `pipe' / `socketpair' (#5120), the masks of a 4-argument
        # select (#8982), the first of the other openers, tie, pos and
        # 4-argument substr, any of chomp/chop/undef/read/sysread/recv.
        # Each is an lvalue: `chomp $h{$k}` writes the ELEMENT (#995).
        _tw_mark_lvalue($ctx, $xo, $kids->[$_], $mark)
          for grep { arg_writing_builtin($fname, $#$kids, $_ - 1) } 1 .. $#$kids;
      }
      # #189: a KNOWN user sub whose body writes through @_ aliases EVERY
      # argument, exactly as chomp aliases its own — same marking, same
      # mechanism, one more reason.  The fact rides sub_info (writes_args),
      # computed once from the callee's body by Parser2's _sub_writes_args.
      elsif ($fname
             && ref $ctx->{known_subs}{$fname}
             && $ctx->{known_subs}{$fname}{writes_args}) {
        _tw_mark_lvalue($ctx, $xo, $_, 'arg-to-writer')         # #995
          for @$kids[1 .. $#$kids];
      }
      # #3141: a substr/vec argument of a sub this walk cannot see (an
      # imported or not-yet-known name) is passed as a write-through CELL
      # over its target -- which needs a box to write into.
      elsif ($fname && !Pl::PExpr::Config::is_core_keyword($fname)
             && !ref $ctx->{known_subs}{$fname}) {
        _tw_mark_magic_lvalue_args($ctx, $xo, @$kids[1 .. $#$kids]);
      }
      # A REFERENCE prototype slot a SCALAR may fill passes `\ARG` (#6982): the
      # `\` arm's marking.
      # The RAW record: this walk runs at no call site of its own, so the
      # positional lookup (and the detector table it feeds) is not for it; a
      # prototype not yet in force at the call only over-marks.
      my $env   = $fname ? $xo->environment : undef;
      my $proto = $env ? $env->raw_prototype($fname) : undef;
      if ($proto && $proto->{is_proto} && $proto->{params}) {
        for my $i (1 .. $#$kids) {
          my $p = $proto->{params}[$i - 1] or last;
          _tw_mark_lvalue($ctx, $xo, $kids->[$i], 'ref-taken')
            if ($p->{proto_type} // '') =~ m{^\\.*\$};
        }
      }
      _arg_passed($ctx, $xo, @$kids[1 .. $#$kids])
        if !$fname || !Pl::PExpr::Config::is_core_keyword($fname);
      _elem_passed($ctx, $xo, @$kids[1 .. $#$kids]) if _unseen_callee($ctx, $fname);
      # A map / grep BLOCK sees `$_` ALIASED to each list element, exactly as
      # a foreach body does, so a bare scalar in the list (and one reached
      # through a paren group, a list slice or `scalar(...)`) needs its box
      # (#4685: `map { $_ .= "X" } $m` copied a raw-slot $m).
      # In the EXPR form (`map(s/b/X/, $m)') the first operand is the code.
      _tw_alias_list_operands($ctx, $xo, @$kids[(_has_block_arg($xo, $kids) ? 1 : 2) .. $#$kids])
        if $fname eq 'map' || $fname eq 'grep';
      _tw_walk_funcall_args($ctx, $xo, $fname, $kids, $aread, $root_native);
      return;
    }
    if ($t eq 'filehandle' || $t eq 'readline') {
      # `print $fh …' / `print {$fh} …' / `<$fh>': a plain $scalar here is a
      # HANDLE SLOT (the handle licence's `fh' class — opaque to every other
      # verdict, exactly the class it had before); anything else is walked
      # as it always was.
      for my $k (@$kids) {
        my $kn = $xo->get_a_node($k);
        if (ref($kn) eq 'PPI::Token::Symbol' && $kn->content =~ /^\$\w+$/
            && !@{ $xo->get_node_children($k) || [] }) {
          _use($ctx, $kn->content, 'fh');
          next;
        }
        _tw_walk($ctx, $xo, $k, 0);
      }
      return;
    }
    if ($t eq '=~') {
      # the match/substitution target is an lvalue: `$h{$k} =~ s///` writes
      # the ELEMENT, the key is a read (#995)
      _tw_mark_lvalue($ctx, $xo, $kids->[0], 'regex-target') if @$kids;
      _tw_walk($ctx, $xo, $_, 0, undef, 1) for @$kids;
      return;
    }
    if ($t eq 'prefix_op' || $t eq 'postfix_op') {
      my ($op_i, $ex_i) = $t eq 'prefix_op' ? (0, 1) : (1, 0);
      my $op = $xo->get_a_node($kids->[$op_i]);
      my $opc = (ref($op) && !$xo->is_internal_node_type($op)) ? $op->content : '';
      if ($opc eq '++' || $opc eq '--') {
        my $ex  = $xo->get_a_node($kids->[$ex_i]);
        my $exk = $xo->get_node_children($kids->[$ex_i]) || [];
        if (($root_native || $cfor_cond_root) && ref($ex) eq 'PPI::Token::Symbol' && !@$exk
            && $ex->content =~ /^\$\w+$/) {
          # `$x++;` / `++$x;` as its OWN statement (A-num regime, task #62):
          # a numeric ±1 write Parser2 lowers via the -raw twin.  Recorded
          # separately, NOT as a boxing event; the verdict allows it only
          # when every other write to $x is NUMERIC-valued (then magical
          # string increment is unreachable and the twin matches perl).
          # For B-num the wrapped writes guarantee a numeric slot, so the
          # same twin applies — recorded as a 'num' use (which also blocks
          # B-str: ++ on a frozen string cannot magically increment).
          $ctx->{incdec_root}{$ex->content}++;
          _fh_bad($ctx, $ex->content, q{incdec});   # the handle licence
          _use($ctx, $ex->content, 'num');
          return;  # the incdec IS the bare symbol's use — nothing to walk
        }
        # The write lands on the lvalue ROOT, never on a subscript: `$h{$k}++`
        # writes the ELEMENT and READS the key (#995).
        _tw_mark_lvalue($ctx, $xo, $kids->[$ex_i], 'write-incdec');
        # the operand subtree (`++($x = 5)`, `++$a[$i]`) can hold embedded
        # writes/uses that still need the generic walk
        _tw_walk($ctx, $xo, $kids->[$ex_i], 0, undef, 1);
        return;
      }
      if ($opc =~ /^(?:[\@\%\$]|\$\#)$/
          && ref($op) && $op->isa('PPI::Token::Cast')) {
        # `@$x` / `%$x` / `$$x` / `$#$x` (and their `@{$x}` / `->@*`
        # spellings, which parse to the same node): $x is a deref base (#2341)
        _tw_deref_base($ctx, $xo, $kids->[$ex_i]);
      }
      if ($opc eq '\\') {
        # \$h{$k} refs the ELEMENT — the key is a read (#995); every other
        # operand shape still marks the WHOLE subtree, which is what covers
        # \$x and \substr($x,…)/\vec/\pos
        _tw_mark_lvalue($ctx, $xo, $kids->[$ex_i], 'ref-taken');
      }
      # Operand use class: `!`/`not` truth-test → bool; unary `+` is value-
      # transparent → pass through; unary `-` is TYPE-SENSITIVE in perl
      # (string negation: -"abc" eq "-abc") → opaque, like everything else.
      my $child_uctx = ($opc eq '!' || $opc eq 'not') ? 'bool'
                     : $opc eq '+'                    ? $uctx
                     :                                  undef;
      _tw_walk($ctx, $xo, $kids->[$ex_i], 0, $child_uctx, 1) if @$kids > $ex_i;
      return;
    }
    if ($t eq 'string_concat') {
      # interpolation stringifies each part → 'str' use of a part's value
      _tw_walk($ctx, $xo, $_, 0, 'str', 1) for @$kids;
      return;
    }
    if ($t eq 'ternary' && @$kids == 3) {
      _tw_walk($ctx, $xo, $kids->[0], 0, 'bool', 1);
      _tw_walk($ctx, $xo, $_, 0, $uctx, $aread) for @$kids[1, 2];  # value pass-through
      return;
    }
    if ($ACCESS_NODE{$t}) {
      # element/slice access: the key/index position classifies the key var
      # ($h{$q} / $r->{$q} / @h{$q,…} → strkey, $a[$q] / $r->[$q] → num)
      # regardless of where the element's value flows.  Hash keys get their
      # OWN class: a stringify use for the B-verdicts, but the hash RETAINS
      # the key object, so it must block the str-buffer regime (an
      # in-place-mutated buffer as a stored key would corrupt the table).
      # The base walk stays opaque: a $-Symbol base is either a deref-chain
      # root (must disqualify — the vivification writes back through it) or
      # the '$a'-content token of an @a element access (over-conservative
      # pollution of a same-named scalar — safe).
      # ALL EIGHT access types, not just the two plain ones (#1056): the
      # deref and slice spellings stringify/numify their subscripts exactly
      # as the plain ones do, and %ACCESS_NODE is the one table that knows
      # both the shape and the class.
      # #1241: the CONTAINER of a subscript is DEREFERENCED, and perl
      # vivifies an undef dereference target on a READ exactly as on a write.
      # When the base is itself an ELEMENT access, ExprToCL marks it
      # `p-viv-container`, so `my $v = $a[0]{k}` CREATES element 0 — a write
      # to @a, and the array verdicts have to see it.  The same marker the
      # write side asks (rule 11), in its read-vivify mode: scalars are NOT
      # boxed here (the emitted root vivification assigns through the place).
      if (@$kids
          && $VIV_CONTAINER_NODE{
               ($xo->is_internal_node_type($xo->get_a_node($kids->[0])) // '') }) {
        _tw_mark_lvalue($ctx, $xo, $kids->[0], 'write-deref-viv', 1);
      }
      # #2341: a plain `$x` base of a REF access (`$x->[0]`, `$$x{k}`) or of
      # a slice (`@$x[…]`, `@{$x}{…}`, `%$x{…}` — a slice of the container
      # itself has an `@`/`%` base) is dereferenced.  The deref-chain root is
      # known HERE, which is why the fact is recorded here and not in the
      # lvalue marker's read-vivify mode (that mode must stay scalar-blind).
      if (@$kids && ($t =~ /_ref_acc$/ || $t =~ /slice/)) {
        _tw_deref_base($ctx, $xo, $kids->[0]);
      }
      _tw_walk($ctx, $xo, $kids->[0], 0, undef, 1) if @$kids;
      my $key_uctx = $ACCESS_NODE{$t};
      _tw_walk($ctx, $xo, $_, 0, $key_uctx, 1) for @$kids[1 .. $#$kids];
      return;
    }
    if ($t eq 'tree_val' && @$kids == 1) {           # parens: value-transparent
      _tw_walk($ctx, $xo, $kids->[0], 0, $uctx, $aread);
      return;
    }
    # progn, slices, hash_init/arr_init, methodcall, anon_sub, inline_lambda
    # (list args only — body is opaque body_cl, covered by the seam block
    # walk), readline, glob, backtick, filehandle, func_ref, ref_funcall, …:
    # recurse with opaque use class (their operands' values escape).
    # root-nativeness never propagates through a wrapper: Parser2's native
    # setf path requires the bare `$x = RHS` token shape at statement root.
    # #1140: `progn` (a comma list) is value-transparent, so it passes the
    # position's array licence through; `[…]`/`{…}` constructors COPY what
    # they are given, so an array in one is a read.  Every other type here
    # hands the array to code this walk cannot see (a method's @_, a
    # closure, a code-ref call) — the default, which escapes.
    # #2341: `"@$x"` / `"@{$x}"` interpolate a dereference of $x
    _tw_deref_base($ctx, $xo, $kids->[0]) if $t eq 'array_str_interp' && @$kids == 1;
    my $kid_aread = $ARR_TRANSPARENT{$t} ? $aread : $ARR_COPYING{$t} ? 1 : 0;
    # #3141: a method / code-ref call's @_ aliases a substr/vec argument.
    _tw_mark_magic_lvalue_args($ctx, $xo, @$kids)
      if $t eq 'methodcall' || $t eq 'ref_funcall';
    # So does it alias a TERNARY argument's chosen arm (#7111).
    if ($t eq 'methodcall' || $t eq 'ref_funcall') {
      _tw_alias_list_operands($ctx, $xo, grep { _is_ternary($xo, $_) } @$kids);
      my $first = $t eq 'methodcall' ? 2 : 1;     # past the invocant and the name
      _elem_passed($ctx, $xo, @$kids[$first .. $#$kids]);
    }
    _arg_passed($ctx, $xo, @$kids) if !$ARR_TRANSPARENT{$t} && !$ARR_COPYING{$t};
    _tw_walk($ctx, $xo, $_, 0, undef, $kid_aread) for @$kids;
    return;
  }

  my $r = ref $node;
  if ($r eq 'PPI::Token::Operator' && @$kids) {
    my $op = $node->content;
    if ($op eq '=' && @$kids == 2) {
      my $l = $xo->get_a_node($kids->[0]);
      my $lkids = $xo->get_node_children($kids->[0]) || [];
      if (ref($l) eq 'PPI::Token::Symbol' && !@$lkids
          && $l->content =~ /^\$\w+$/) {
        my $name = $l->content;
        if (!$root_native)     { _ev($ctx, $name, 'write-embedded') }
        elsif ($ctx->{cond})   { _ev($ctx, $name, 'write-cond') }
        # The handle licence (#2006 (b)) accepts ONE write: `$fh = undef;' as
        # its own statement, which drops the only reference (perl closes the
        # handle there; Parser2::_fh_drop_name emits the close).  Any other
        # write denies.
        if ($root_native && !$ctx->{cond} && _tw_is_bare_undef($xo, $kids->[1])) {
          _fh_drop($ctx, $name, $l);
        }
        else { _fh_bad($ctx, $name, 'write') }
        my $fam = _tw_shape_ok($ctx, $xo, $kids->[1]);
        if ($fam) { $ctx->{write_fam}{$name}{$fam}++ }
        else      { $ctx->{init_bad}{$name} = 1 }
        $ctx->{write_obj}{$name} = 1 if _tw_rhs_is_object($xo, $kids->[1]);
        # `numonly' (task #1183): only a compile-time NUMBER keeps it.  NOT
        # `$fam eq 'num'` — an arithmetic RHS is num-FAMILY and still yields
        # an OBJECT when an operand is overloaded (`$x = $a + $obj`), which is
        # exactly the value this licence promises can never be in the slot.
        $ctx->{numlit_bad}{$name} = 1 unless _tw_num_literal($xo, $kids->[1]);
        # `$s = $s . REST` at the statement root IS an append (append_rest).
        if ($root_native && defined $ctx->{append_root} && $ctx->{append_root} eq $name) {
          $ctx->{write_ops}{$name}{'.='}++;
          _append_seen($ctx, $name);
        }
      }
      else {
        # Everything else — a container element ($h{$k} = …), a deref chain,
        # a list/paren/lvalue-fn target — asks the ONE lvalue-root marker
        # which scalar (if any) the write lands on.  'write-list' is this
        # arm's reason for the shapes that need one (D11: every $scalar
        # inside a list LHS is written by seam machinery).
        _tw_mark_lvalue($ctx, $xo, $kids->[0], 'write-list');
        _tw_walk($ctx, $xo, $kids->[0], 0, undef, 1);
      }
      _tw_walk($ctx, $xo, $kids->[1], 0, undef, 1);
      return;
    }
    if ($COMPOUND_ASSIGN{$op}) {
      # A COERCING compound op (%RAW_COMPOUND) writing a plain $scalar at
      # native statement root stores an operator-coerced raw value, exactly
      # like a root `$x = ARITH;` — Parser2 lowers it via the -raw macro twin
      # (raw_compound_macro), so it is NOT a boxing event.  Every other shape
      # (seam/embedded/modifier position, element or list LHS, ||= &&= //=)
      # still lowers through box-set machinery → veto as before.
      my $l  = $xo->get_a_node($kids->[0]);
      my $lk = $xo->get_node_children($kids->[0]) || [];
      my $raw_ok = $root_native && @$kids == 2 && $RAW_COMPOUND{$op}
        && ref($l) eq 'PPI::Token::Symbol' && !@$lk
        && $l->content =~ /^\$\w+$/;
      if ($raw_ok) {
        $ctx->{write_fam}{$l->content}{ $NUM_COMPOUND{$op} ? 'num' : 'str' }++;
        $ctx->{write_ops}{$l->content}{$op}++;   # str-buffer verdict input
        _append_seen($ctx, $l->content) if $op eq '.=';
        _fh_bad($ctx, $l->content, q{compound});   # the handle licence
        # `numonly' (task #1183): a NUMERIC compound op with a compile-time
        # NUMBER on the right takes a number to a number.  Any other delta —
        # `$s += $obj` is the measured one — can put an OBJECT in the slot,
        # and a later `$s *= 3` would then be reading a blessed box.
        $ctx->{numlit_bad}{$l->content} = 1
          unless $NUM_COMPOUND{$op} && _tw_num_literal($xo, $kids->[1]);
        # The compound also READS the old value — classify the LHS use by
        # the op's coercion family.  The bitwise trio (&= |= ^=, and the
        # .-suffixed string forms) is TYPE-SENSITIVE (& | ^ dispatch on
        # both operands' types) → opaque, blocks both B-verdicts.
        _use($ctx, $l->content,
             $op =~ /^[&|^]/     ? undef
           : $NUM_COMPOUND{$op}  ? 'num'
           :                       'str');
      } else {
        # same lvalue-root rule as `=` and `++`: `$h{$k} .= "x"` writes the
        # element, the key is a read (#995)
        _tw_mark_lvalue($ctx, $xo, $kids->[0], 'write-compound');
        _tw_walk($ctx, $xo, $kids->[0], 0, undef, 1);
      }
      # RHS operand class follows the op's coercion: += … <<= → num;
      # .= → str; x= repeat COUNT → num; bitwise/||=/&&=///= → opaque.
      my $ru = $op =~ /^[&|^]/    ? undef
             : $NUM_COMPOUND{$op} ? 'num'
             : $op eq '.='        ? 'str'
             : $op eq 'x='        ? 'num'
             :                      undef;
      _tw_walk($ctx, $xo, $kids->[1], 0, $ru, 1) if @$kids > 1;
      _tw_walk($ctx, $xo, $_, 0, undef, 1) for @$kids[2 .. $#$kids];  # arity safety
      return;
    }
    if ($op eq '=~' || $op eq '!~') {
      _tw_mark_lvalue($ctx, $xo, $kids->[0], 'regex-target');   # #995
      _tw_walk($ctx, $xo, $_, 0, undef, 1) for @$kids;
      return;
    }
    # Generic operator: classify operands from the whitelist tables.
    # `x` splits (LHS, numeric repeat count RHS).  A PARENTHESISED left side is
    # perl's list repetition: its operands are copied AS THEY ARE (#7421), so
    # it is a string use only where the consumer stringifies each value.
    # &&/||/and/or
    # pass 'bool' through ONLY in bool context (outside it their operand
    # value escapes to the consumer).  Everything else — `..` endpoints,
    # `& | ^`, `//` (a defined-test), `,` — stays opaque.
    if ($op eq 'x' && @$kids == 2) {
      # paren_list_node is the code generator's own test (`+(LIST) x N`, #7401).
      my $list = $xo->paren_list_node($kids->[0]);
      _tw_walk($ctx, $xo, $list // $kids->[0], 0,
               (!defined $list || ($uctx // '') eq 'str') ? 'str' : undef, 1);
      _tw_walk($ctx, $xo, $kids->[1], 0, 'num', 1);
      return;
    }
    my $child_uctx = ($USE_NUM_OP{$op} && @$kids >= 2) ? 'num'
                   : $USE_STR_OP{$op}                  ? 'str'
                   : ($USE_BOOL_THROUGH_OP{$op}
                      && ($uctx // '') eq 'bool')      ? 'bool'
                   :                                     undef;
    _tw_walk($ctx, $xo, $_, 0, $child_uctx, 1) for @$kids;
    return;
  }

  # Leaf tokens are reads.  A plain $scalar records its consumer's use class
  # (B-regimes; undef = opaque).  Interpolatable quote-likes hide reads the
  # tree has no Symbol node for (regex patterns, backticks, heredocs) —
  # scanned textually.  A substitution with /e has CODE in the replacement
  # the tree cannot see: its names are read from that code's tokens.
  # The `$x` of an element `$x[0]` / `$x{k}` is @x / %x by the binder's one
  # resolver (_sym_canon, which the capture promoter's per-canon identity
  # agrees with, #6041) -- never a read of the scalar $x; a token it cannot
  # resolve stays a use (the conservative side).
  _arr_leaf($ctx, $node, $aread);          # #1140: the @array half
  if ($r eq 'PPI::Token::Symbol' && !@$kids && $node->content =~ /^\$\w+$/) {
    _use($ctx, $node->content, $uctx)
      if (eval { Pl::Binder::_sym_canon($node) } // $node->content) eq $node->content;
    return;
  }
  if ($r eq 'PPI::Token::Regexp::Substitute') {
    my %m = $node->get_modifiers;
    _fallback($ctx, $node) if $m{e} || $m{ee};
  }
  if (ref($node)
      && ($node->isa('PPI::Token::Regexp')
          || $node->isa('PPI::Token::Quote::Double')
          || $node->isa('PPI::Token::Quote::Interpolate')
          || $node->isa('PPI::Token::QuoteLike::Backtick')
          || $node->isa('PPI::Token::QuoteLike::Command')   # qx{…}, #369
          || $node->isa('PPI::Token::HereDoc'))) {
    _tw_scan_quote_leaf($ctx, $node);
  }
  _tw_walk($ctx, $xo, $_, 0) for @$kids;
}

# Reads hidden inside an interpolatable quote-like LEAF token: interpolation
# is a stringify use ('str') — except a deref form ("$q->[0]", "$q->{k}"):
# there the ELEMENT is interpolated and $q's own use is a dereference →
# opaque.  "$q[0]"/"$q{k}" (element of @q/%q) over-fires on the same-named
# SCALAR as opaque — over-conservative, safe.  ${name} spelled with braces
# is caught.
#
# #1621: A 'str' use is a LICENCE (it is what lets the B-str freeze fire and
# stringify the slot's value), so over-firing here is NOT the safe direction
# — the opposite of the array-escape scan below, which only adds vetoes.
# Text that perl never interpolates must therefore register NOTHING:
#   * an ESCAPED sigil (`"a \$cr b"` is the literal text `$cr`).  The escape
#     rule is the ONE scanner's (Pl::InterpScan::escape_skip, §8 standing
#     rule) — a backslash hides the next character, and in dq text `\cX`
#     hides the X too.  `"\\$cr"` is a literal backslash followed by a real
#     interpolation and still counts.
#   * a LITERAL heredoc (`<<'EOT'`), which PPI marks `_mode eq 'literal'`.
# Both were `:str` freeze licences before, so `my $cr = sub {…}; "…\$cr…";`
# stringified the code ref into its own slot and the value was LOST.
sub _tw_scan_quote_leaf {
  my ($ctx, $node) = @_;
  my $heredoc = $node->isa('PPI::Token::HereDoc');
  return if $heredoc && ($node->{_mode} // '') eq 'literal';
  my $c = $node->content;
  $c .= join '', $node->heredoc if $heredoc;
  my %esc = (in_regex => ($node->isa('PPI::Token::Regexp') ? 1 : 0));
  # A pattern COMMENT holds no reference (task #3856): skip the spans the ONE
  # scanner reports over the PATTERN section (never the delimiters or an
  # s/// replacement), keyed on the token's trailing /x.
  my %skip;
  my $sec = $esc{in_regex} ? ($node->{sections} || [])->[0] : undef;
  if ($sec) {
    my %rx = (%esc, x => (($node->get_modifiers || {})->{x} ? 1 : 0));
    my $pat = substr($c, $sec->{position}, $sec->{size});
    $skip{ $_->[0] + $sec->{position} } = $_->[1] + $sec->{position}
      for @{ Pl::InterpScan::comment_spans($pat, %rx) };
  }
  my ($i, $n) = (0, length $c);
  my $pdq;                      # postderef_qq here: asked once, when a sigil is met
  # An s/// REPLACEMENT is dq text: `$ {r}` is a reference there, an anchor and
  # a blank in the pattern before it (#7402).
  my $rep = $esc{in_regex} ? ($node->{sections} || [])->[1] : undef;
  while ($i < $n) {
    $esc{in_regex} = 0 if $rep && $i >= $rep->{position};
    if (exists $skip{$i}) { $i = $skip{$i}; next }
    my $ch = substr($c, $i, 1);
    if ($ch eq '\\') {
      $i += Pl::InterpScan::escape_skip($c, $i, %esc);
      next;
    }
    # A DEREFERENCE -- `$$r`, `@$ar`, `${ EXPR }`, `@{ EXPR }`, as the ONE
    # scanner reads them -- is not a stringification of the variable it names
    # (#691: `s/A/${$r}/` licensed the B-str freeze of `$r` and the
    # replacement read the stringified reference, empty): its base, and every
    # scalar its code names, is an opaque use.  Every other reference keeps
    # the name scan below.
    if ($ch eq '$' || $ch eq '@') {
      # postderef_qq at THIS token (the ONE reader, #5252): `$r->$*` /
      # `$r->@*` in an s/// replacement or a dq text is a dereference of `$r`.
      # (The reader walks the enclosing blocks' statements: asked only when the
      # text holds a postfix-deref arrow at all, so a leaf without one costs
      # one index.)
      $pdq //= ($c =~ /->[\$\@]/
                && Pl::PExpr::StringInterpolation::postderef_qq_active_for($node)) ? 1 : 0;
      my $ev = Pl::InterpScan::scan_one($c, $i, %esc, postderef_qq => $pdq);
      if ($ev && $ev->{postderef} && defined $ev->{name} && $ev->{form} ne 'magic') {
        # the base is an opaque use; the slice guts' code too
        _use($ctx, '$' . $ev->{name}, undef);
        _tw_code_uses($ctx, substr($c, $_->[0], $_->[1] - $_->[0]))
          for Pl::InterpScan::code_spans($ev);
        $i = $ev->{span}[1];
        next;
      }
      if ($ev && $ev->{form} eq 'deref') {
        # the base; a subscript after it is scanned on, as before
        _use($ctx, '$' . $ev->{name}, undef);
        $i = $ev->{name_span}[1];
        next;
      }
      if ($ev && $ev->{form} eq 'expr') {
        # the braces' code and every subscript's code: skipped by this scan
        _tw_code_uses($ctx, substr($c, $_->[0], $_->[1] - $_->[0]))
          for Pl::InterpScan::code_spans($ev);
        $i = $ev->{span}[1];
        next;
      }
      # `$ x`, `$ {x}` (#7402): the scanner's name, classified as the name scan
      # below classifies `$x`; a subscript after it is scanned on.
      if ($ev && $ev->{gap}) {
        _use($ctx, '$' . $ev->{name}, @{ $ev->{chain} } ? undef : 'str')
          if $ev->{form} ne 'magic';
        $i = $ev->{name_span}[1];
        next;
      }
    }
    if ($ch eq '$') {
      pos($c) = $i;
      # the name ends where the ONE scanner's does (#5470: ASCII without
      # `use utf8`, so "$x²" in a UTF-8 file names $x)
      my $idc = Pl::InterpScan::ident_char_rx();
      if ($c =~ /\G\$\{?((?:$idc)+)\}?((?:->)?[\[\{])?/gc) {
        _use($ctx, '$' . $1, $2 ? undef : 'str');
        $i = pos($c);
        next;
      }
    }
    $i++;
  }
  pos($c) = undef;        # the /g loops below must start at 0, not at my pos()
  _text_deref_bases($ctx, $c);                                   # #2341
  # #1140: a plain `"@a"` interpolation only STRINGIFIES the array, but a
  # BLOCK deref `"@{[ … ]}"` carries arbitrary code this walk never sees (it
  # is compiled by StringInterpolation, not by the tree), so every array named
  # in such a string escapes.
  return unless $c =~ /\@\{/;
  $c = Pl::InterpScan::ungap($c);
  my $idc = Pl::InterpScan::ident_char_rx();
  _arr_esc($ctx, $1, 'interp-block')       while $c =~ /(\@(?:$idc)+)/g;
  _arr_esc($ctx, '@' . $1, 'interp-block') while $c =~ /\$((?:$idc)+)\s*\[/g;
}

# The CODE inside an interpolated reference (`${ EXPR }`, `@{[ … ]}`, a
# subscript of one -- Pl::InterpScan::code_spans): the walk never sees it as a
# tree, so every scalar it names -- a `$x`, the base of a `$$x` / `@$x`, the
# names of a nested braced expression -- is an OPAQUE use (a licence is never
# read off code).  The names come from the one scanner's events over the text.
sub _tw_code_uses {
  my ($ctx, $code) = @_;
  return unless $code =~ /[\$\@]/;
  my $evs = eval { Pl::InterpScan::scan($code) } || [];
  for my $ev (@$evs) {
    _use($ctx, '$' . $ev->{name}, undef)
      if defined $ev->{name} && $ev->{form} ne 'magic'
      && ($ev->{sigil} eq '$' || $ev->{form} eq 'deref');
    _tw_code_uses($ctx, substr($code, $_->[0], $_->[1] - $_->[0]))
      for Pl::InterpScan::code_spans($ev);
  }
}

# Classified walk of funcall ARG subtrees (B-regimes): builtins in %USE_FN
# get their per-position class; args of every other callee — including KNOWN
# user subs — are opaque (the value escapes into the callee).  'filehandle'
# nodes (print $fh …) never consume an arg position and their innards are
# opaque (a handle-carrying scalar must stay boxed).
sub _tw_walk_funcall_args {
  my ($ctx, $xo, $fname, $kids, $aread, $root_native) = @_;
  my $spec = $USE_FN{$fname};
  # #1140: the ARRAY licence of each argument position.  %ARRAY_READ_FN
  # copies its arguments; %ARRAY_WRITE_FN writes its FIRST and copies the
  # rest; %ARRAY_THRU_FN passes THIS call's own licence through (it returns
  # the caller's aliases unchanged); every other callee — a user sub, a
  # method, `map`/`grep`, a `sort` with a block — escapes (probed).
  my $arr_write = $ARRAY_WRITE_FN{$fname} ? 1 : 0;
  my $has_block = $ARRAY_THRU_FN{$fname} && _has_block_arg($xo, $kids);
  my $arr_thru  = $ARRAY_THRU_FN{$fname} && !$has_block;
  # A `sort { … }` escape is recorded as its OWN reason and NOT left to the
  # leaf handler's position-blind one, because the verdict loop can RELAX it:
  # the block's only channel to the array is the alias pair `$a`/`$b`, and
  # this same walk already records every write and every `\$a` of those (the
  # comparator body is walked with the seam flag by _tw_expr_parse).  Without
  # that, `for my $x (sort { $a <=> $b } @src) {…}` would lose the raw arm for
  # a comparator that provably only reads — and with it `classic-sort`'s
  # foreach licence, which reads the p-foreach-raw head (#996 A5).
  my $sort_block = $has_block && $fname eq 'sort';
  my $arr_read  = ($arr_write || $ARRAY_READ_FN{$fname}) ? 1
                : $arr_thru                              ? ($aread ? 1 : 0)
                : $sort_block                            ? 1
                :                                          0;
  my $argi = 0;
  for my $kid (@$kids[1 .. $#$kids]) {
    my $n = $xo->get_a_node($kid);
    if ($xo->is_internal_node_type($n) && ($n->{type} // '') eq 'filehandle') {
      _tw_walk($ctx, $xo, $kid, 0);
      next;
    }
    my $class = !$spec     ? undef
              : !ref $spec ? 'str'          # 'str-all'
              :              $spec->[$argi];
    # The handle licence's classes (see %FH_SLOT_FN): each is `opaque' to
    # every other verdict, so only the fh-scope-close licence reads them.
    if ($argi == 0) {
      $class = $fname eq 'open'      ? 'fh-open'
             : $FH_SLOT_FN{$fname}   ? 'fh'
             : $fname eq 'defined'   ? 'defined'
             # `undef $fh;' as its OWN statement drops the only reference:
             # perl closes the handle there, and so does the emission
             # (Parser2::_fh_drop_name).  Any other `undef $fh' is opaque.
             : ($fname eq 'undef' && $root_native && @$kids == 2) ? 'fh-drop'
             :                         $class;
      _fh_open_decl($ctx, $n) if $fname eq 'open';
      _fh_drop($ctx, $n->content, $n)
        if ($class // q{}) eq q{fh-drop} && ref($n) eq q{PPI::Token::Symbol};
    }
    _arr_mark_target($ctx, $xo, $kid) if $arr_write && $argi == 0;
    # The generic leaf handler records this escape too, under its own
    # position-blind name; this arm adds the CALLEE, which is the only thing
    # that makes an A-DEBUG line actionable ("arg-to-grep", "arg-to-mysub").
    _arr_esc($ctx, $n->content, "arg-to-$fname")
      if !$arr_read && ref($n) eq 'PPI::Token::Symbol' && length($fname // '');
    _arr_mark_subtree($ctx, $xo, $kid, 'sort-block') if $sort_block;
    _tw_walk($ctx, $xo, $kid, 0, $class, $arr_read);
    $argi++;
  }
}

# Does this funcall carry a BLOCK argument (a `sort { … }` comparator, a
# `map`/`grep` body)?  A block is user code that sees the aliased elements.
sub _has_block_arg {
  my ($xo, $kids) = @_;
  for my $kid (@$kids[1 .. $#$kids]) {
    my $n = $xo->get_a_node($kid);
    next unless $xo->is_internal_node_type($n);
    return 1 if $ARRAY_BLOCK_NODE{ $n->{type} // '' };
  }
  return 0;
}

# Task #3141: an argument of a user / method / code-ref call that hands on a
# 3-argument-or-fewer substr, or a vec, is emitted as a write-through cell
# (ExprToCL::_place_magic_cell) -- @_ aliases perl's LV -- so its TARGET is
# written when the callee writes $_[N], and a raw slot has no place for that.
# pos() needs nothing here: 'pos-arg' already boxes its target.
sub _tw_mark_magic_lvalue_args {
  my ($ctx, $xo, @args) = @_;
  for my $p (map { Pl::Place::handed_on($xo, $_) } @args) {
    next if $p->{kind} ne 'magic' || $p->{fn} !~ m{\A(?:substr|vec)\z};
    _tw_mark_lvalue($ctx, $xo, $p->{args}[0], 'magic-lvalue-arg') if @{ $p->{args} } && @{ $p->{args} } <= 3;
  }
}

# The list operands of an ALIASING consumer that has no token-level veto of
# its own -- a map / grep list (#4685): `$_` aliases each element, so every
# bare `$name` the list hands on as ITSELF needs its box.  Itself means: the
# operand, one inside a paren group, a list slice, a repetition, an operand of
# `||' `&&' `//', a ternary's arm, of `scalar(...)' (Pl::Place::handed_on), of
# sort and reverse; a magic-lvalue call's target.  An element or a deref is
# already a live box; anything else is an expression whose value is fresh.
sub _is_ternary {
  my ($xo, $id) = @_;
  my $n = $xo->get_a_node($id);
  return 0 if !$xo->is_internal_node_type($n);
  my $t = $n->{type} // '';
  return 1 if $t eq 'ternary';
  my $k = $xo->get_node_children($id) || [];
  return $t eq 'tree_val' && @$k == 1 ? _is_ternary($xo, $k->[0]) : 0;
}

sub _tw_alias_list_operands {
  my ($ctx, $xo, @ids) = @_;
  for my $p (map { Pl::Place::handed_on($xo, $_) } @ids) {
    my $args = $p->{args} || [];
    if ($p->{kind} eq 'scalar') {
      my $n = $xo->get_a_node($p->{id});
      _ev($ctx, $n->content, 'map-alias-list') if ref($n) eq 'PPI::Token::Symbol';
    }
    elsif ($p->{kind} eq 'magic' && $p->{fn} ne 'keys') {
      _tw_mark_lvalue($ctx, $xo, $args->[0], 'magic-lvalue-arg') if @$args && ($p->{fn} ne 'substr' || @$args <= 3);
    }
    elsif ($p->{kind} eq 'call' && ($p->{fn} // '') =~ /\A(?:sort|reverse)\z/) {
      _tw_alias_list_operands($ctx, $xo, @$args);
    }
  }
}

# THE lvalue-root marker (#995) — the ONE place that decides which scalar a
# write to a non-plain-scalar lvalue lands on.  Every write arm of the walk
# asks it: `=`, `++`/`--`, the compound assigns, `=~`/`!~`, the mutating
# builtins (chomp/read/tie/pos/4-arg substr/open…), an argument to a known
# @_-writing sub, and `\`.  Before s465bd only `=` had the rule and the other
# arms _tw_mark-ed the WHOLE operand subtree, so `$h{$k}++`, `$h{$k} .= "x"`
# and `chomp $h{$k}` all recorded a WRITE against the hash KEY (and `$a[$i]++`
# against the index) — boxing a variable perl only reads.  That single false
# positive was 15.4 % %make-p-box + 8.1 % box-set of the arrhash bench row.
#
# The rule, which is just perl's: a write to a container element writes the
# ELEMENT, so every subscript on the way down is an ordinary READ (the
# caller's own generic walk classifies them: h_acc key → strkey, a_acc index
# → num).  Only the ROOT of the access chain can be a scalar the write
# reaches, and then only by autovivification:
#   %h / @a plain container root  → NO scalar is written.  ($h{$k}{$j} = 1
#     vivifies into %h's own element box, never into a lexical slot.)
#   $r scalar root ($r->{A}[0], $$r{k}, @{$r}{…})  → the vivified container is
#     written BACK into $r's box, so $r must stay boxed: an unboxed root made
#     every deref re-vivify a fresh hash (exists_sub.t t13) — 'write-deref-viv'.
#   any other root (a funcall, a paren list, `++($x = 5)`, a plain $x, $$r,
#     substr($x,…))  → the whole subtree, with the caller's own reason.
# Marks only; the caller walks the subtree for reads exactly as before.
#
# READ-VIVIFY MODE (task #1241), the caller passes $viv_only: the position is
# a CONTAINER being dereferenced on a read.  Only the ARRAY bookkeeping is
# wanted — `$a[0]{k}` READ vivifies element 0, which writes @a — and NO scalar
# is boxed, because the emitted code no longer needs a box to vivify a chain
# root: `p-viv-ensure-hashref` assigns through the PLACE, so a raw slot works
# (cl/pcl-runtime.lisp).  Marking scalars here instead cost Text::CSV_PP its
# three raw parameters and +97 % on an accessor loop, measured s473b — and it
# would have marked far too much anyway: `$se->facets->{a}{b}` writes nothing
# lexical, the vivification lands in the value the method returned.
sub _tw_mark_lvalue {
  my ($ctx, $xo, $id, $event, $viv_only) = @_;
  return if !defined $id;
  my $n = $xo->get_a_node($id);
  my $t = $xo->is_internal_node_type($n) // '';
  my $descended = 0;
  my $last_t;                          # #1140: the INNERMOST access type
  while ($ACCESS_NODE{$t}) {
    my $base = ($xo->get_node_children($id) || [])->[0];
    return if !defined $base;          # subscript-less access: nothing to mark
    $descended = 1;
    $last_t = $t;
    $id = $base;
    $n  = $xo->get_a_node($id);
    $t  = $xo->is_internal_node_type($n) // '';
  }
  if ($descended
      && ref($n) && !$xo->is_internal_node_type($n)
      && $n->isa('PPI::Token::Symbol') && $n->symbol =~ /^[\@\%]/) {
    # A plain container root: NO scalar is written (the existing rule), but
    # the ARRAY family wants to know (#1140).  `$a[i] = …` / `@a[…] = …`
    # WRITE @a; `\$a[i]` hands out a live element, which ESCAPES it.  The
    # container kind comes from the innermost ACCESS TYPE, not from
    # ->symbol's own re-reading of the token's sibling.
    if ($ARRAY_ACCESS{ $last_t // '' } && $n->content =~ /^[\$\@\%](\w+)$/) {
      my $arr = '@' . $1;
      if ($event eq 'ref-taken' || $event eq 'tie-target'
          || $event eq 'arg-to-writer') { _arr_esc($ctx, $arr, $event) }
      else                              { _arr_write($ctx, $arr) }
    }
    return;
  }
  return if $viv_only;                 # array roots already handled above
  _tw_mark($ctx, $xo, $id, $descended ? 'write-deref-viv' : $event);
}

# Mark every $scalar Symbol in the subtree with a boxing event.
# #1140: an `@name` Symbol or a `$#name` ArrayIndex in the same subtree is the
# ARRAY half of the very same event — `@a = …` / `undef @a` / `chomp @a` /
# `$#a = 3` write it, `\@a` and `tie @a` hand it out.
sub _tw_mark {
  my ($ctx, $xo, $id, $event) = @_;
  my $node = $xo->get_a_node($id);
  if (ref($node) && !$xo->is_internal_node_type($node)
      && $node->isa('PPI::Token::Symbol')) {
    _ev($ctx, $node->content, $event);
    _tw_mark_array($ctx, $node->content, $event);
  }
  elsif (ref($node) && !$xo->is_internal_node_type($node)
         && $node->isa('PPI::Token::ArrayIndex')
         && ($node->content // '') =~ /^\$#(\w+)$/) {
    _tw_mark_array($ctx, '@' . $1, $event);
  }
  _tw_mark($ctx, $xo, $_, $event) for @{ $xo->get_node_children($id) || [] };
}

sub _tw_mark_array {
  my ($ctx, $name, $event) = @_;
  return unless $name =~ /^\@\w+$/;
  if ($event eq 'ref-taken' || $event eq 'tie-target'
      || $event eq 'arg-to-writer') { _arr_esc($ctx, $name, $event) }
  else                              { _arr_write($ctx, $name) }
}

# Mirror of _arith_rhs on the tree: the RHS stores a raw CL value when its
# ROOT is an %ARITH_OP operator (which coerces its operands) over operands
# from the allowed vocabulary, or a single number/string literal.
# string_concat (an interpolated "…") returns a raw string, like the text
# scanner's Quote::Double-counts-as-literal rule.
# Returns the stored value's FAMILY — 'num' (numeric-op result / number
# literal) or 'str' (string-op result / quote literal / interpolation) — or
# 0 when the shape is unproven (may alias a box).  Truthiness is the old
# ok/not-ok verdict; the family feeds the A-num root-incdec gate.
# True when a root write's RHS produces an OBJECT whose string form is lossy —
# today exactly `qr//`.  A Regexp carries flags and identity that its
# stringification `(?^flags:…)` cannot round-trip: perl's rule is that a lone
# interpolated qr IS that regex (`qr/$re/` keeps $re's own flags and ignores the
# outer ones), which only holds while the value is still the object.  Freezing
# such a variable to text at the write site turns every later use into a
# re-parse of the wrapper, which is how `qr/$re/` came out double-wrapped and a
# /xx pattern silently reverted to /x (task #181).  This is NOT the same as an
# unproven shape: `write-shape` alone is liftable by the B regime, this is not.
sub _tw_rhs_is_object {
  my ($xo, $id) = @_;
  my $node = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];
  if ($xo->is_internal_node_type($node)) {
    return (($node->{type} // '') eq 'tree_val' && @$kids == 1)
      ? _tw_rhs_is_object($xo, $kids->[0]) : 0;
  }
  return ref($node) eq 'PPI::Token::QuoteLike::Regexp' ? 1 : 0;
}

# #759 (Kind-A `raw-op-family`): under an %ARITH_OP root the family is decided
# by the OPERATOR, not by its operands.  That is this file's own stated
# invariant (the header above: "every such p-op coerces its operands — boxes,
# strings, sub results — and returns a raw CL number or string"), and the
# `_tw_operand_ok` walk below contradicts it: it rejected a `PPI::Token::Magic`
# operand and an unknown-sub call, so `$s = $s + $_` was an unproven
# write-shape while `$s += $_` — the same value through the same coercion —
# went raw.  Three spellings of one sum, three verdicts (probed s453/s456af).
#
# What the operand walk still owns is the NO-operator case, and that is the
# real hazard the check was written for: a bare `$y` RHS stores $y's BOX, so
# the slot becomes an alias.  An operator root cannot do that — `p-+` builds a
# fresh CL number.  Overload does not add a class here: a plain `$scalar`
# operand was ALREADY accepted and may hold an overloaded object, so
# `$a + f()` is exactly as exposed as `$a + $b` was before (probed).
sub _op_family_by_operator { return Pl::Passes::enabled('raw-op-family') }

# Task #77 (Kind-A `raw-return-family`), the callee→caller half.  A funcall
# ROOT is unproven because a sub can hand back a BOX — its own lexical's, a
# global's — and storing that in a raw slot would make the slot an ALIAS.  But
# when every value a named sub can return is itself operator-coerced or a
# literal, its result is a fresh raw CL value by the same argument that
# licenses `$x = $a + $b`: the ONE proof, applied to the sub's returns instead
# of to this RHS.  Parser2's sub_info pre-pass records the verdict as
# `returns => 'num'/'str'` (Parser2::_sub_return_family); nothing is recorded
# unless every return is proven and they agree, so a present key IS the proof.
#
# NO new soundness assumption over the direct-call facts already on sub_info
# (`insensitive`, `writes_args`): same closed world, same table, same
# invalidation.  What it does NOT cover is a method / coderef / AUTOLOAD call —
# those are not funcall-with-a-Word roots and never reach here.
sub _tw_known_sub_return_family {
  my ($ctx, $xo, $node, $kids) = @_;
  return 0 unless ($node->{type} // '') eq 'funcall' && @$kids;
  return 0 unless Pl::Passes::enabled('raw-return-family');
  my $f = $xo->get_a_node($kids->[0]);
  return 0 unless ref($f) eq 'PPI::Token::Word';
  my $info = $ctx->{known_subs}{ $f->content };
  return 0 unless ref $info;
  return $info->{returns} || 0;
}

# THE `numonly' LICENCE (task #1183, the Kind-A `numeric-slot' emission).
#
# `_tw_shape_ok' answers "is this write's value RAW-STORABLE", which is a
# question about the STORAGE.  This one answers a strictly narrower question
# about the VALUE — "is it a compile-time NUMBER" — and the two must not be
# confused, which is why it is its own predicate rather than a new return of
# that one: a num-FAMILY arithmetic RHS is raw-storable and can still be an
# OBJECT (`$x = $a + $obj` runs the class's `+` handler and stores what it
# returns).  The whole point of `numonly' is that no such value can reach the
# slot, so only a literal will do.
#
# Value-transparent wrappers are looked through — parens (`tree_val') and
# unary +/- in front of a number — and NOTHING else.
sub _tw_num_literal {
  my ($xo, $id) = @_;
  my $node = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];
  if ($xo->is_internal_node_type($node)) {
    my $t = $node->{type} // '';
    return _tw_num_literal($xo, $kids->[0]) if $t eq 'tree_val' && @$kids == 1;
    if ($t eq 'prefix_op' && @$kids == 2) {
      my $op = $xo->get_a_node($kids->[0]);
      my $opc = (ref($op) && !$xo->is_internal_node_type($op)) ? $op->content : '';
      return _tw_num_literal($xo, $kids->[1]) if $opc eq '-' || $opc eq '+';
    }
    return 0;
  }
  return 0 if @$kids;
  return (ref($node) && $node->isa('PPI::Token::Number')) ? 1 : 0;
}

sub _tw_shape_ok {
  my ($ctx, $xo, $id) = @_;
  my $node = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];
  my $by_op = _op_family_by_operator();

  if ($xo->is_internal_node_type($node)) {
    my $t = $node->{type} // '';
    return _tw_shape_ok($ctx, $xo, $kids->[0]) if $t eq 'tree_val' && @$kids == 1;
    return 'str' if $t eq 'string_concat';
    if ($t eq 'prefix_op' && @$kids == 2) {          # -$y / +$y / !$y roots
      my $op = $xo->get_a_node($kids->[0]);
      my $opc = (ref($op) && !$xo->is_internal_node_type($op)) ? $op->content : '';
      # perl's unary PLUS is a NO-OP — `+$y` IS `$y`, and `+{…}` is the
      # anon-hash constructor with a disambiguator in front.  It computes
      # nothing, so it cannot make a raw value: it is VALUE-TRANSPARENT and
      # takes its operand's shape, exactly like the parens arm above.  Calling
      # it 'num' with the other two was a SILENT WRONG of the bare-`$y` kind
      # this oracle exists to reject — `my $b = +$h; $h = 77;` stored $h's BOX
      # and then read 77 where perl reads the old value (probed s461aq, wrong
      # on HEAD too; found extending this oracle for #77, which would have
      # transferred it through every `return +$y`).
      return _tw_shape_ok($ctx, $xo, $kids->[1]) if $opc eq '+';
      # `-` and `!` DO compute: p--/p-! return a fresh raw value.  (Perl's
      # unary minus on a non-numeric string yields a STRING — "-foo" — so the
      # 'num' LABEL is imprecise there, but the value is raw either way, which
      # is what the write proof is about; task #921 has the residue.)
      return (($by_op || _tw_operand_ok($ctx, $xo, $kids->[1])) ? 'num' : 0)
        if $opc eq '-' || $opc eq '!';
    }
    # funcall/h_acc/… root: the value may BE or alias a box — except a call to
    # a known sub whose returns are all proven (#77).
    return _tw_known_sub_return_family($ctx, $xo, $node, $kids);
  }
  my $r = ref $node;
  if ($r eq 'PPI::Token::Operator' && @$kids) {
    return 0 unless $ARITH_OP{$node->content};
    if (!$by_op) {
      for my $k (@$kids) {
        return 0 unless _tw_operand_ok($ctx, $xo, $k);
      }
    }
    return $NUM_OP{$node->content} ? 'num' : 'str';
  }
  return 'num' if ref($node) && $node->isa('PPI::Token::Number');
  return 'str' if _is_quote($node);
  return 0;                 # bare $y / f() / anything else: may alias a box
}

# The family oracle as a NAMED SEAM for a caller outside this file (task #77):
# Parser2's sub_info pre-pass asks it of every `return` expression, so that the
# proof licensing `my $x = $a + $b` and the proof licensing `my $x = f()` are
# THE SAME proof — the alternative was a second family table in Parser2, which
# is exactly the drift rule 11 forbids.  KNOWN_SUBS is the call table
# _tw_operand_ok consults; a caller with none passes {}.  Returns 'num' / 'str'
# / undef (never 0), because the fact it feeds is an ABSENT-or-proven key.
sub value_family {
  my ($known_subs, $xo, $id) = @_;
  return _tw_shape_ok({ known_subs => $known_subs // {} }, $xo, $id) || undef;
}

# Allowed vocabulary INSIDE an operator-coerced RHS (mirror of _scan):
# numbers, strings, plain $scalars, parens, arith operators, element reads
# (key shape free — the read returns a value the operator coerces), and
# calls to KNOWN user subs with args of ANY shape.
sub _tw_operand_ok {
  my ($ctx, $xo, $id) = @_;
  my $node = $xo->get_a_node($id);
  my $kids = $xo->get_node_children($id) || [];

  if ($xo->is_internal_node_type($node)) {
    my $t = $node->{type} // '';
    if ($t eq 'tree_val') {
      for my $k (@$kids) {
        return 0 unless _tw_operand_ok($ctx, $xo, $k);
      }
      return 1;
    }
    return 1 if $t eq 'string_concat';
    return 1 if $t eq 'h_acc' || $t eq 'a_acc';      # element read = a value
    if ($t eq 'funcall' && @$kids) {                 # known user sub call
      my $f = $xo->get_a_node($kids->[0]);
      return 1 if ref($f) eq 'PPI::Token::Word'
        && $ctx->{known_subs}{$f->content};
      return 0;
    }
    if ($t eq 'prefix_op' && @$kids == 2) {
      my $op = $xo->get_a_node($kids->[0]);
      my $opc = (ref($op) && !$xo->is_internal_node_type($op)) ? $op->content : '';
      return _tw_operand_ok($ctx, $xo, $kids->[1])
        if $opc eq '-' || $opc eq '+' || $opc eq '!';
    }
    return 0;
  }
  my $r = ref $node;
  if ($r eq 'PPI::Token::Operator') {
    return 0 unless $ARITH_OP{$node->content};
    for my $k (@$kids) {
      return 0 unless _tw_operand_ok($ctx, $xo, $k);
    }
    return 1;
  }
  return 1 if ref($node) && $node->isa('PPI::Token::Number');
  return 1 if _is_quote($node);
  # ref() equality (not isa): PPI::Token::Magic ($_, $1, …) stays REJECTED,
  # mirroring _scan — relaxing it is a separate, measured decision.
  return 1 if $r eq 'PPI::Token::Symbol' && !@$kids
           && $node->content =~ /^\$\w+$/;
  return 0;
}

# A quote in any spelling, interpolating or not, is a NEW string: no box.
sub _is_quote {
  my ($n) = @_;
  return Scalar::Util::blessed($n) && $n->isa('PPI::Token::Quote') ? 1 : 0;
}

1;
