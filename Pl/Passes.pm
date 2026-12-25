# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::Passes;
# The optimization registry (docs/v2-target-architecture.md §3;
# docs/plan-one-compiler-s411.md Phase R, task #383).
#
# Two kinds of optimization, one switchboard:
#
#   Kind A — a FACTS-LICENSED EMISSION: the emitter uses a fast shape only
#     when an analysis fact grants it and the general (boxed) form otherwise.
#     Every such site asks `Pl::Passes::enabled('name')` and takes the general
#     form when the answer is no.  The names are the closed set %KIND_A below;
#     a site that consults an unknown name dies (rule 12 — a typo would
#     otherwise silently mean "always on").
#
#   Kind B — a CLForm→CLForm PASS run on every top-level form just before it
#     is printed: `register_pass('name', \&f)` appends to an ordered list;
#     `run($form)` applies the enabled ones in registration order.  A pass is
#     a pure function of the tree (plus whatever facts it closes over); it
#     never sees text.  The first one is `classic-sort' (Pl/ClassicSort.pm,
#     task #996 half A5): it is Kind B and not Kind A because its licence is a
#     fact about the sort's CONSUMER — `sort' returns aliases, so a
#     value-sorting fast path is legal only where the consumer copies — and
#     the consumers are six different emitters with no parent link in the
#     PExpr tree.  The lowered CLForm tree is the one place they all pass
#     through, and it already carries the `p-foreach-raw' head, i.e.
#     VarAnnotator's read-only verdict, so the pass consults that fact rather
#     than walking for it a second time (rule 11).
#
# The switch is the environment: PCL_OPT=none turns everything off;
# PCL_OPT=-raw-numeric,+str-buffer is a comma list of -name (off) / +name or
# name (on), applied left to right after `none` if both are present.  It is
# read once at load and inherited by every compiler process (pl2cl --server,
# the runtime's module transpiles), so a whole run sees one setting.  The
# pre-registry knob PCL_NO_RAW_VERDICT=1 is kept as an alias of -raw-numeric.
#
# What the flag is FOR: an optimization can be developed, measured and
# bisected AFTER the compiler is done — `PCL_OPT=none` is the general-form
# compiler, and corpus-diff between two settings shows exactly what a
# transform buys.  What it is NOT: a correctness switch.  Every general form
# must be correct on its own; the Phase R bar runs the gate and the sweep
# under PCL_OPT=none for that reason.
use v5.20;
use strict;
use warnings;
use Exporter 'import';
our @EXPORT_OK = qw(enabled register_pass run fact);


# Kind-A names → the fact/site that owns each.  Add a name here when a new
# facts-licensed emission lands; the emitter's gate is the second half.
our %KIND_A = (
  'raw-slot'      => 'VarAnnotator unboxable verdict: an unshared `my` scalar becomes a raw let slot instead of a p-box',
  'raw-numeric'   => 'VarAnnotator B-regime freeze (docs/raw-numeric-verdict.md): use-proven eager coercion, %pcl-to-number-strict / %pcl-to-string-strict',
  'str-buffer'    => 'VarAnnotator S1 verdict: an append-only string slot holds a fill-pointer buffer, `.=` becomes in-place %pcl-str-append',
  'foreach-range' => 'Parser2 foreach: `for $v (A..B)` lowers to the counting macro p-foreach-range instead of materializing the range',
  'insensitive-call' => 'ExprToCL funcall: a KNOWN user sub whose body never observes *wantarray* (Parser2::_sub_return_facts) is called without the context bind (the p-…-ctx wrap, ir-spec §4)',
  'elem-setf'      => 'ExprToCL `=`: `$h{k} = V` / `$a[i] = V` on a let-bound container with a pure key writes through CL setf instead of p-setf (no boundp auto-declare)',
  'self-append'    => 'Parser2 expression statement (#6950): `$s = "${s}X"` / `$h{k} = $h{k} . X` on a boxed scalar or a plain element is wrapped as (p-self-append STORE), which appends in place when no operand is overloaded, tied or magic',
  'tail-return'   => "Parser2 _lower_body_regime: a `return EXPR` that IS the sub body's last statement lowers as the tail expression EXPR (task #994) -- its value is already the frame's, so the throw to :p-return and p-return-value's normalisation (which %p-leavesub repeats at the frame exit) are pure overhead",
  # --- verdict-COVERAGE narrowings (s453 review §13, tasks #758-#761).  Each
  # widens where the raw-slot/raw-numeric verdicts above may fire; none is a
  # new fast shape except raw-topic.  Named separately so a coverage widening
  # can be bisected on its own (PCL_OPT=-raw-op-family), which -raw-slot
  # cannot do (it turns the whole verdict off).
  'raw-block-eval' => 'VarAnnotator eval-in-region: a BLOCK `eval {…}` is not a boxing event (the capture alist is a STRING-eval mechanism), so it no longer boxes every name in its region',
  'raw-op-family'  => "VarAnnotator write family: a root write whose RHS is a closed-set arith/string OPERATOR takes the operator's result family, so `\$s = \$s + \$_` proves num like `\$s += \$_` does",
  'raw-closure-capture' => 'VarAnnotator nested-sub-ref: an anon sub CAPTURING a name is not itself a boxing event (a CL closure captures a raw let slot natively) — only a real boxing event inside the closure vetoes',
  'raw-topic'      => 'Parser2 foreach: a topic loop `for (A..B) {…}` whose body has no dynamic `$_` reader binds `$_` as a raw per-iteration lexical (p-foreach-range-raw) instead of localizing the global',
  'raw-return-family' => "Parser2 sub_info `returns` + VarAnnotator write family (task #77): a root write `my \$x = f()` calling a KNOWN user sub whose every return is operator-coerced or literal takes THAT family, so the slot is a PROVEN raw write (no strict-freeze wrapper) instead of an unproven shape",
  'local-push'     => "VarAnnotator array facts (task #1140) + ExprToCL's push emission: `push \@a, SCALAR` on a NON-ESCAPING `my \@a` is (%p-push1 \@a X) -- %p-array-store-scalar plus the new length -- instead of p-push-impl's &rest consing, array-shape type test and four-way per-item cond (task #996 half A3)",
  # THE ONE Kind-A gate that is not purely about speed, and it says so: with
  # it OFF a loop emits today's frame-less shape AND the exit site keeps half
  # (a)'s trappable "unsupported" die, so the two halves agree (no frame =>
  # the site dies).  A program with no dynamic loop exit runs identically
  # either way, which is the identity `Pl/t/passes-01.t` guards; a program
  # that HAS one cannot, because the frame is the feature.
  'dyn-loop-exit'  => "Pl::PExpr::TokenUtils::may_dyn_exit + Parser2 loops (task #1022 half (b), licence narrowed by #1162): a loop that can REACH a marked exit site BY NAME in this compilation unit establishes ONE catch of 'p-loop-dyn per loop ENTRY (`:dyn t`, %p-loop-driver / p-dyn-once), so a bare `last`/`next`/`redo` in a CALLED sub acts on the caller's innermost loop as perl's does; every other loop is emitted byte-identically and pays nothing, which matters because the catch costs ~4.8 MB of SBCL COMPILE IR",
  'foreach-arrays' => "Pl::Parser::_foreach_bare_arrays + Parser2 foreach (tasks #1184, #1409): a `for my \$x (\@a)` or `(\@a, \@b)` that already qualifies for the read-only arm AND whose list is nothing but BARE named arrays iterates each array IN TURN over its element-storage SIMPLE vector (`:arrays t`, %p-make-array-run / %p-run-elt-raw) instead of flattening them into a temporary first -- the flattening is 88 % of the `feread2` bench row, and for the SINGLE-array list (#1409) there is no flattening at all: %p-flatten-for-list hands the live adjustable vector back and every access is then a HAIRY data-vector-ref, which is why one array read 0.47x of perl where two read 0.28x.  No new fact: the licence is `foreach-raw`'s own two conjuncts plus the list SHAPE",
  'numeric-slot'   => "VarAnnotator `numonly' + Parser2's raw compound-assign lowering (task #1183): a raw slot every one of whose writes stores a compile-time NUMBER (directly, or through a numeric compound op with a literal delta) can never hold a blessed box, so its `+=`/`-=`/`*=`/`%=`/`++`/`--` carry `:numeric` and the raw twin drops %compound-arith-form's overload guard -- whose cost is the BRANCH, not the tests (-62.5 % on a 4e6 `*=`/`%=` loop)",
  'symref-const'   => "ExprToCL sigil casts (task #1180): a symbolic dereference whose operand is a compile-time STRING -- `\${\"main::g\"}`, `\@{\"Pkg::ISA\"}`, `%{\"Pkg::H\"}` -- passes the cast a PER-SITE cache cell ((p-symref-site)), so the symbol the name denotes is resolved once for the site instead of through #812's name memo (a string sxhash + an `equal` gethash + a list walk + an O(n) NUL scan) on every access",
  # A CORRECTNESS gate, not a speed one: ON by default since s543a (the USER,
  # s543) and kept by `PCL_OPT=none' (%NOT_OFF_BY_NONE below);
  # `PCL_OPT=-line-track' is the A/B switch that measures its cost.
  'line-track'     => "Parser2 _lower_block + cl/pcl-runtime.lisp's location register: every statement writes its LINE to *p-src-line* (and every sub body its FILE to *p-src-file-id*, an index into *p-src-files*), so a die raised BY THE RUNTIME reports `at FILE line N.` as perl does instead of the placeholder `(eval 0) line 0.`",
  'fh-scope-close' => "VarAnnotator handle licence (task #2006 (b)): a `my \$fh' declared only by `open(my \$fh, ...)' whose every use is a core I/O builtin's handle slot or a truth/defined test -- never returned, assigned, referenced, passed, captured, select()ed, interpolated, with no string eval in the region -- is closed when its block exits: (p-scope-close (\$fh) BODY...) = unwind-protect + %p-scope-close.  NOT an optimisation (it is perl's semantics), so %NOT_OFF_BY_NONE keeps it under PCL_OPT=none",
  'sig-classic'    => "Parser2 _normalize_signature_subs (task #2514): a named sub whose signature is nothing but plain named parameters (`(\$x, \$y)`, `(\$self, \@rest)`, no default, no placeholder) and whose body never observes \@_ is lowered as the SAME sub written `{ my (PARAMS) = \@_; ... }` plus the signature's arity check (p-check-arity), so it takes the classic spelling's raw verdicts (p-raw-params, raw p-let slots) instead of v1's all-boxed signature binding.  The rewrite also runs for a sub that declares a `state` variable when the pass is switched off (PCL_OPT=none / -sig-classic): there the unrewritten v1 form is WRONG, not merely slower (a nested sub and a string eval do not see the state cell, #5722), so it is a correctness rewrite until #5722 is fixed",
  'list-decl-split' => "Parser2 _split_literal_list_decls (task #2114): a statement `my (\$a, \$b) = (L1, L2);` of plain distinct scalars and the same count of LITERALS (number, non-interpolating string, undef), not its block's last statement, is lowered as `my \$a = L1; my \$b = L2;` -- the same declarations -- so each name gets its own raw verdict instead of the list-assignment's boxes (reason write-list; the str-buffer `.=` licence)",
  'args-copy'      => "Parser2 _lower_sub_inner (task #2515 (i)): a sub whose body reads \@_ ONLY by copying it -- a leading `my (LIST) = \@_;' (a normalised signature's included) and nothing after it that observes \@_ (\@_, \$_[, shift, pop, goto, `&name;', a string eval) -- is emitted `(p-args-body :copy …)', which builds \@_ from the argument VALUES (%p-flatten-arg-values) instead of promoting every raw element slot of an array passed whole to a box",
  'const-fold'     => "Pl::Parser::constant_fold_cl + ExprToCL gen_funcall_form (task #4982): a bare `NAME` / `NAME()` naming a `use constant` of THIS unit whose value is a LITERAL scalar (a number, `-` number, or a non-interpolating string), in the declaring package, below the declaration (the #2871 parse clock), is that literal -- perl inlines such a constant at every use it compiles after the declaration -- instead of a call through the constant sub's frame and a context bind (-70 % on a constant-check loop).  `&NAME`, `->NAME`, a list or non-literal constant and an imported one stay calls",
  # A WORKAROUND FOR SBCL, not an optimisation and not perl's semantics: kept by
  # `PCL_OPT=none' (%NOT_OFF_BY_NONE below); `PCL_OPT=-outline-exits' removes the
  # mechanism whole -- the switch to measure a newer SBCL with.
  'outline-exits'  => "Parser2 _many_exits (task #6642): a sub, or a top-level run form, that holds more than \$Pl::Parser2::OUTLINE_EXITS_MIN (16) `eval { }' / `local' scopes is marked (the p-sub fact `:outline-exits t'; `(p-outline-exits FORM)' round a run form), and p-eval-block / p-local-cell in it compile their bodies as local functions one runtime frame calls -- SBCL's compile cost grows by the square of the non-local exits in ONE function, so a generated constructor of 30 checked attributes exhausted the heap",
  'foreach-raw'    =>'VarAnnotator foreach_ro + Parser2 foreach: a `for my $v (LIST)` whose only region event is the foreach alias itself AND which has no native-write fact either (a root `$v = …` / `$v *= 2` / `$v++` leaves no event) — i.e. every use is a pure read — lowers to p-foreach-raw, which binds the slot AS IT STANDS instead of promoting each element to a box (boxed-aggregates design SS4.4, the proven arm)',
);

my @PASSES;          # [name, coderef] in registration order (Kind B)
my $FORM_HOOK;      # an OBSERVER of every finished top-level form (set_form_hook)
my $TEXT_HOOK;      # ... and of the two v1-TEXT buckets (set_text_hook)
my %PASS_INDEX;

# ── `--facts`: THE LICENCE, PRINTED ON THE FORM (task #1213; §B.3) ────────
# A foreign backend cannot use PCL's fast SHAPES (`%p-push1`, `%p-sort-classic`
# and `p-incf-raw` are SBCL-shaped), but it can use the PROOF behind each of
# them to pick its own.  With `pl2cl --facts` every licence that HELD is
# printed as `(p-fact (NAME) FORM)` around the form it licensed — so
# `PCL_OPT=none --facts` is the general-form IR with every proof attached,
# which is the portable half of PCL's own optimizations.
#
# THE FACT IS COMPUTED INDEPENDENTLY OF THE SWITCH, and that is the whole
# design: a site asks `fact(NAME, HELD, FORM)` with HELD already evaluated, so
# turning the emission off with PCL_OPT does not turn the PROOF off.  A site
# whose gate reads `Pl::Passes::enabled(NAME) && FACT` would short-circuit the
# fact away, which is why those gates are written fact-first.
#
# `p-fact` expands to FORM (cl/pcl-runtime.lisp), so the flag costs nothing at
# run time and the wrapper is invisible to every consumer that ignores it.
my $FACTS = $ENV{PCL_FACTS} ? 1 : 0;

sub facts_on   { $FACTS = defined $_[0] ? ($_[0] ? 1 : 0) : 1; return }
sub facts_enabled { return $FACTS }

sub fact {
  my ($name, $held, $form, @detail) = @_;
  return $form unless $FACTS && $held;
  die "Pl::Passes::fact: '$name' is not a registered optimization\n"
    unless $KIND_A{$name} || exists $PASS_INDEX{$name};
  return ['p-fact', ['list', $name, @detail], $form];
}
my ($all_off, %off, %on, $checked);
_parse_env();

sub _parse_env {
  ($all_off, %off, %on, $checked) = (0);
  my $spec = $ENV{PCL_OPT} // '';
  $spec = "-raw-numeric,$spec" if $ENV{PCL_NO_RAW_VERDICT};
  for my $tok (grep { length } map { s/^\s+|\s+$//gr } split /,/, $spec) {
    if    ($tok eq 'none') { $all_off = 1; %off = (); %on = () }
    elsif ($tok eq 'all')  { $all_off = 0; %off = (); %on = () }
    elsif ($tok =~ /^-(.+)$/) { $off{$1} = 1; delete $on{$1} }
    elsif ($tok =~ /^\+?(.+)$/) { $on{$1} = 1; delete $off{$1} }
  }
}

# Names in PCL_OPT are checked against the registry LAZILY — Parser2::parse
# calls check_env() once every module is loaded (a Kind-B pass registered by
# a later module can still be named in the environment); enabled() calls it
# too as the backstop.  An unknown name is an error, not a silent no-op.
sub check_env {
  return if $checked++;
  my @unknown = sort grep { !$KIND_A{$_} && !exists $PASS_INDEX{$_} } keys %off, keys %on;
  die "Pl::Passes: unknown optimization name(s) in PCL_OPT: @unknown\n"
    . "  known: " . join(' ', names()) . "\n" if @unknown;
}

# Names that are OFF unless PCL_OPT names them (`PCL_OPT=NAME`), the reverse
# of every other entry.  A name lands here when the emission is implemented,
# measured and guarded but its DEFAULT is not the implementing batch's call to
# make.  THE SET IS EMPTY since s543a: its one member, `line-track` (task
# #1240), was turned on by the USER (s543) and moved to %NOT_OFF_BY_NONE --
# its cost (~0.25 ns per statement: the counting-loop bench rows, the emitted
# text) is recorded in docs/caller-implementation.md.  The hash and its test in
# enabled() stay: they are the one place the next such emission is parked, at
# the cost of a hash probe per enabled() call at compile time.
our %DEFAULT_OFF = ();

# Names `none` does NOT switch off.  `PCL_OPT=none` means "the general-form
# compiler" — the emission a reader should be able to predict from the source —
# and a CORRECTNESS mechanism is part of that form, not an optimization of it.
# Keep this set at two or three entries: a growing exemption list would make
# `none` mean nothing.
#
# `fh-scope-close' (task #2006 (b)) is the first: closing a non-escaping
# lexical handle at its block's exit is perl's semantics (the bytes are in the
# file when the next step reads it; the descriptor is free), so the general
# form has it too.  `PCL_OPT=-fh-scope-close' remains the A/B switch.
#
# `line-track' (task #1240, ON by default since s543a) is the second: perl's
# PL_curcop -- the location a runtime-raised die, `caller' and Carp report --
# is the language's, so `none' writes it too.  `PCL_OPT=-line-track' remains
# the A/B switch (the default build of every PCL before s543a).
#
# `outline-exits' (task #6642, s555k) is the third, and the one that is not
# perl's semantics but a workaround for SBCL's compile cost on many exits in one
# function.  `none' must RUN every program the default runs, and without this
# mechanism a sub of 20 to 30 `eval { }' + `local' pairs exhausts the heap while
# it compiles.  `PCL_OPT=-outline-exits' is the switch: use it to measure a newer
# SBCL, and delete the entry with the mechanism when it is no longer needed.
our %NOT_OFF_BY_NONE = ('fh-scope-close' => 1, 'line-track' => 1, 'outline-exits' => 1);


sub enabled {
  my ($name) = @_;
  die "Pl::Passes::enabled: '$name' is not a registered optimization\n"
    unless $KIND_A{$name} || exists $PASS_INDEX{$name};
  check_env();
  return 1 if $on{$name};
  return 0 if $off{$name};
  return 0 if $DEFAULT_OFF{$name};
  return 0 if $all_off && !$NOT_OFF_BY_NONE{$name};
  return 1;
}

sub register_pass {
  my ($name, $code) = @_;
  die "Pl::Passes::register_pass: '$name' is already registered\n" if exists $PASS_INDEX{$name};
  die "Pl::Passes::register_pass: '$name' collides with a Kind-A name\n" if $KIND_A{$name};
  push @PASSES, [$name, $code];
  $PASS_INDEX{$name} = $#PASSES;
  $checked = 0;   # a new name may make a pending PCL_OPT token valid
  return;
}

# Apply every enabled Kind-B pass, in order, to one top-level form.
#
# THE FORM HOOK HANGS OFF THIS FUNCTION (task #1171, Part B item B2): every
# top-level form reaches here on its way to text, so a consumer that wants to
# see the finished tree — `pl2cl --manifest`'s ONE walk — installs itself
# with set_form_hook and needs no second walk and no second tree
# representation.  An OBSERVER, not a pass: its return value is discarded, so
# it cannot change emission, and with no hook installed the cost is one
# scalar test per top-level form.
sub run {
  my ($form, $bucket) = @_;
  return $form unless @PASSES || $FORM_HOOK;
  for my $p (@PASSES) {
    my $on = enabled($p->[0]) ? 1 : 0;
    # A DISABLED Kind-B pass still runs under `--facts`, in ANNOTATE-ONLY mode
    # (second argument): its licence is a fact about the program, and the point
    # of `PCL_OPT=none --facts` is the general form WITH the proofs.  A pass
    # that ignores the argument simply rewrites as usual, which is why every
    # pass must read it (Pl/ClassicSort.pm is the worked example).
    next unless $on || $FACTS;
    $form = $p->[1]->($form, $on ? 0 : 1);
  }
  # The BUCKET (`decls` / `defs` / `run` / `pkg_enter`) reaches the observer
  # too: `--emit-sexp` must print the forms in the file's own order, and the
  # phase model (#469) puts every section's compile buckets ahead of every
  # section's run bucket.  An observer that does not care ignores it.
  $FORM_HOOK->($form, $bucket) if $FORM_HOOK;
  return $form;
}

sub set_form_hook {
  my ($code) = @_;
  die "Pl::Passes::set_form_hook: not a code ref\n"
    if defined $code && ref($code) ne 'CODE';
  $FORM_HOOK = $code;
  return;
}

# The TEXT twin.  Two top-level buckets are v1 text and never become trees
# (Parser2's `captured` and `sched`), so an observer that wants the WHOLE
# program has to be offered them in the only form they have.  Same contract:
# an observer, return value discarded, one scalar test when nothing watches.
sub set_text_hook {
  my ($code) = @_;
  die "Pl::Passes::set_text_hook: not a code ref\n"
    if defined $code && ref($code) ne 'CODE';
  $TEXT_HOOK = $code;
  return;
}

sub note_text {
  $TEXT_HOOK->($_[0]) if $TEXT_HOOK;
  return;
}

sub names { return (sort(keys %KIND_A), map { $_->[0] } @PASSES) }
sub passes { return map { $_->[0] } @PASSES }

1;
