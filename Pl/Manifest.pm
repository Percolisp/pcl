# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package Pl::Manifest;
# THE PER-PROGRAM MANIFEST (task #1171; docs/plan-speed-and-ir-s470.md Part B
# item B2).  `pl2cl --manifest FILE` prints JSON saying what THIS program
# demands of a target:
#
#   uses   every runtime op with its count (and, in `uses_other`, every other
#          head symbol, so nothing is silently dropped)
#   needs  the OBLIGATION classes with counts — dynamic scope, non-local exit,
#          string eval, regex, phase, tie, overload, formats, xs, io, process
#   facts  which Kind-A/Kind-B licences fired, as `fired / candidates` wherever
#          the tree can say both (Pl/Passes.pm's names)
#
# A backend author reads it and knows what the program needs before writing a
# line: "string_eval 2 → not the browser without a compiler service";
# "dynamic_scope.local 7 → I need the save/restore stack".
#
# WHERE THE COUNTS COME FROM — ONE walk of the LOWERED CLForm tree, at the one
# place a lowered tree becomes text.  That place is `Pl::Passes::run`, which
# every top-level form passes through already (Parser2::_lower_sections calls
# it for decls, defs, run and pkg_enter), so the collector hangs off the
# registry's own hook and there is no second tree walk and no second tree
# representation.  The two v1-TEXT buckets (`captured`, `sched`) never become
# trees, so they are handed to note_text instead — a regex over `(NAME`, which
# is approximate by construction and says so in the output (`text_scanned`).
#
# OFF BY DEFAULT AND OFF IN EVERY OTHER MODE.  Nothing here runs unless
# `enable()` was called, so the default emission cannot move: the collector's
# entry points are two `return unless $ON` guards.  `pl2cl --manifest` prints
# the JSON INSTEAD of the CL, so the flag cannot contaminate an output file
# either.
#
# THE OBLIGATION CLASSES ARE THIS MODULE'S OWN DATA, and deliberately NOT the
# 53-family taxonomy of docs/ir-op-inventory.tsv: that answers "what is this
# op", this answers "what machinery must a target have".  They overlap but are
# not the same question (`p-die` is `exception` in the taxonomy and
# `nonlocal_exit` here).  The drift risk is real and is closed by a GATE ROW,
# not by a comment: Pl/t/manifest-01.t asserts that every op name below exists
# in the generated inventory, so a renamed op fails a row instead of silently
# dropping out of `needs`.
use v5.20;
use strict;
use warnings;
use Pl::CLForm ();   # is_raw / is_raw_wrap -- the walk's leaf tests

our $VERSION = '1.0';

my $ON = 0;

# THE WALK IS REENTRANT (task #1214, Part B item B3).  Every count lives in an
# ACCUMULATOR the walk is handed, because the walk now has TWO callers: the
# `--manifest` collector, which accumulates the whole program into $ACC, and
# `needs_of_form`, which walks ONE sub body into a fresh accumulator to compute
# that sub's `:needs` obligations.  Same table, same walk, two scopes — the
# alternative was a second walk with its own copy of %OBLIGATION, which is
# exactly the drift rule 11 forbids.
sub _new_acc {
  return {
    HEAD => {}, TEXT_HEAD => {}, PLET_CLASS => {}, PARAM_CLASS => {},
    PLET_FACT => {}, SUB_FACT => {}, TIER => {},
    TEXT_CHUNKS => 0, SUBS => 0, SETF_ELEM => 0, PSETF_ELEM => 0,
    LOCAL_VALUE_WRAPS => 0,
  };
}
my $ACC = _new_acc();

sub enable {
  $ON = 1;
  require Pl::Passes;
  # The ONE walk: Pl::Passes::run sees every finished top-level form, and its
  # text twin sees the two v1-TEXT buckets.  Installed as HOOKS so neither
  # Pl::Passes nor Pl::Parser2 gains a compile-time dependency on a
  # flag-only module — with no hook installed each site is a scalar test.
  Pl::Passes::set_form_hook(\&note_form);
  Pl::Passes::set_text_hook(\&note_text);
  return;
}
sub enabled { return $ON }

sub reset_all { $ACC = _new_acc(); return }

# ── The obligation classes ────────────────────────────────────────────────
# op name => the class it obliges.  A name here that the runtime no longer
# exports is caught by Pl/t/manifest-01.t against docs/ir-op-inventory.tsv.
my %OBLIGATION = (
  # dynamic scope: the save/restore stack a target must have for `local`.
  # `p-box-for-local` is in the set and needs its correction below — see
  # _local_sites.
  (map { ($_ => 'dynamic_scope.local') }
    qw(p-local-cell p-local-cell-if p-local-maybe p-local-glob p-local-glob-if
       p-local-glob-dynamic p-local-dot p-local-pipe p-local-aliases p-local-hash-elem
       p-local-array-elem p-local-hash-elem-init p-local-array-elem-init
       p-local-array-slice p-local-deref-scalar p-local-deref-array
       p-local-deref-hash p-box-for-local
       p-my-cell)),          # #2644: a promoted `my`'s save / install / restore
  # non-local exit: an exception, a longjmp, or a labelled break
  # `p-return-empty' is NOT here: it is the empty-list VALUE (a bare tail
  # `return;`, an empty body, a tail `()` — #2680), with no throw; a non-tail
  # bare `return;` is `(p-return)', which carries the class itself.
  'p-return'        => 'nonlocal_exit.return',
  'p-last'          => 'nonlocal_exit.loop_control',
  'p-last-dynamic'  => 'nonlocal_exit.loop_control',
  'p-next'          => 'nonlocal_exit.loop_control',
  'p-redo'          => 'nonlocal_exit.loop_control',
  'p-goto-sub'      => 'nonlocal_exit.goto',
  'p-goto-computed' => 'nonlocal_exit.goto',
  'p-die'           => 'nonlocal_exit.die',
  'p-eval-block'    => 'nonlocal_exit.eval_block',
  'p-try'           => 'nonlocal_exit.eval_block',
  # string eval: a compiler must be reachable at run time
  'p-eval'          => 'string_eval.eval',
  'p-eval-thunk'    => 'string_eval.thunk',
  'p-evalbytes'     => 'string_eval.eval',
  # regex: which construct classes appear, and — since B5 (task #1211) — the
  # engine TIER histogram, read off the `:tier` keyword the literals now carry
  'p-regex'             => 'regex.literal',
  'p-regex-from-parts'  => 'regex.interpolated',
  'p-qr-from-parts'     => 'regex.interpolated',   # an interpolated qr (#4060)
  'p-qr'                => 'regex.qr',
  'p-subst'             => 'regex.subst',
  'p-tr'                => 'regex.tr',
  'p-split'             => 'regex.split',
  # the phase model
  'p-BEGIN'                    => 'phase.begin',
  'p-CHECK'                    => 'phase.check',
  'p-eval-always'              => 'phase.eval_when',
  'p-run-compile-phase-blocks' => 'phase.run_blocks',
  # tie / overload
  'p-tie'   => 'tie', 'p-untie' => 'tie', 'p-tied' => 'tie',
  'p-register-overloads' => 'overload',
  # formats — `write` is the only format op PCL has
  'p-write' => 'formats', 'p-formline' => 'formats',
  # XS
  'p-load-extension' => 'xs',
  # I/O: filehandles, directories, glob
  (map { ($_ => 'io') }
    qw(p-print p-say p-printf p-print-word p-open p-sysopen p-close p-eof p-tell p-seek
       p-sysseek p-pipe p-select p-binmode p-read p-sysread p-syswrite
       p-fileno p-fcntl p-getc p-readline p-lock p-opendir p-readdir
       p-closedir p-rewinddir p-telldir p-seekdir p-glob)),
  # processes and the shell
  (map { ($_ => 'process') }
    qw(p-exit p-system p-fork p-waitpid p-wait p-getppid p-kill p-exec
       p-getpgrp p-setpgrp p-getpriority p-setpriority p-backtick)),
);

# The assignment heads whose FIRST argument is the write target — used to spot
# a magic-global write, which is the other half of `dynamic_scope`.
my %ASSIGN_HEAD = map { ($_ => 1) }
  qw(p-setf p-scalar-= p-array-= p-hash-= p-list-= p-my-= p-array-fill
     p-hash-fill p-box-init p-incf p-decf p-pre++ p-post++ p-pre-- p-post--
     p-incf-raw p-decf-raw p-op= p-op=-raw);

# A MAGIC-GLOBAL NAME, by shape (ir-spec §8).  Written as a pattern set
# because the population is open at the punctuation end: perl allows a
# punctuation name for every sigil, and the runtime owns them all (#506).
my @MAGIC_SHAPE = (
  qr/\A\$[0-9]+\z/,            # $1 .. $20
  qr/\A\$_\z/,                 # the topic
  qr/\A\|?[\$\@%]\^/,          # $^W, |$^E|, %^H
  qr/\A\|?[\$\@%][^A-Za-z_|]/, # $/ @- %+ |$"| — a punctuation name
  qr/\A[\@%](?:INC|ENV|SIG|ARGV)\z/,
  qr/\A\$(?:ARGV|0|@|\$|\?|!)\z/,
);
sub _is_magic_name {
  my ($n) = @_;
  return 0 if !defined $n || ref $n;
  for my $r (@MAGIC_SHAPE) { return 1 if $n =~ $r }
  return 0;
}

# The element places `elem-setf` competes for: a CL `setf` of one, versus
# `p-setf` of one.
my %ELEM_PLACE = map { ($_ => 1) } qw(p-aref p-gethash);

# The regex-literal heads that carry a `:tier` keyword.  `p-tr` is not one:
# a transliteration needs no regex engine.
my %TIER_HEAD = map { ($_ => 1) }
  qw(p-regex p-qr p-regex-from-parts p-subst p-qr-from-parts);

# ── THE MATCH-STATE WRITERS (task #5545, s543t2; docs/ir-spec.md "Match
# variables") ─────────────────────────────────────────────────────────────
# A SUB FRAME is the scope of the match variables ($1.., $&, @-, %+: s543t,
# p-sub-frame's %p-match-scope), and the scope costs every call a special
# binding.  A body needs it only if running it can WRITE the match state
# without a sub frame of its own in between.  The ops that can, by NAME:
#   p-=~ p-!~        every m// and s/// is (p-=~ TARGET OP) or (p-!~ ...): the
#                    runtime's ONE writer, %p-match-record, is reachable from
#                    no other exported op -- Pl/t/match-scope-01.t row 1
#                    derives the call graph from cl/pcl-runtime.lisp and fails
#                    when a new exported caller is not listed here;
#   p-eval p-eval-thunk p-evalbytes   a string eval runs its text INLINE;
#   p-require p-require-file p-do p-use p-require-parent   a file's top level
#                    is not a sub frame (require / do FILE / use at run time);
#   p-write          a format's lines run inline.
# Not writers (probed perl 5.40.3 = PCL): split (with or without a capture
# group), tr, pos(), qr, a FAILED match, a READ of $1.  A sort / map / grep
# block, an eval BLOCK, an s///e replacement are inline in the body, so the
# walk sees their p-=~; a call is not a writer -- the callee has its own frame.
# RULE 12 TURNED AROUND: a shape the walk does not recognise answers TRUE (the
# scope's cost), never FALSE (a silent wrong) -- a form whose head is itself a
# form (see _may_write_match_state).  v1 TEXT is not such a shape: _scan_text
# reads every `(HEAD` in it, so a writer in text is counted like one in the tree
# (an over-count, a head inside a string literal, only costs the scope).
our %MATCH_STATE_HEAD = map { ($_ => 1) }
  qw(p-=~ p-!~ p-eval p-eval-thunk p-evalbytes p-require p-require-file p-do
     p-use p-require-parent p-write);

sub _may_write_match_state {
  my ($acc, $all) = @_;
  return 1 if $acc->{FORM_HEAD};
  # The bindings that are a literal tr/// (_note_special) write nothing.
  my $n = 0;
  $n += $all->{$_} // 0 for keys %MATCH_STATE_HEAD;
  return $n > ($acc->{TR_BIND} // 0) ? 1 : 0;
}

# The fact for a body the caller has lowered (an anonymous sub's frame asks
# it; a named sub's reads `:match` off its `:needs`): true when running FORMS
# may write the match state inline.  The same walk as needs_of_form.
sub may_write_match_state {
  my (@forms) = @_;
  my $acc = _new_acc();
  _walk($_, $acc) for @forms;
  my ($all) = _all_heads($acc);
  return _may_write_match_state($acc, $all);
}

# The two facts a BLOCK's match-variable scope reads (task #684, s550b; the
# same walk): (1) may running FORMS write the match state, and (2) may a loop
# control in them jump OUT of the block -- a `next` / `last` / `redo` / `goto`
# anywhere in them, a nested loop's own included (an over-read only buys the
# dearer scope shape, see p-match-scope).  A die needs no such fact: the eval
# that catches it is a scope with an unwind-protect, and its restore is the
# last word.
my %LOOP_EXIT_HEAD = map { ($_ => 1) }
  qw(p-next p-last p-redo p-last-dynamic go p-goto-computed);
sub match_scope_facts {
  my (@forms) = @_;
  my $acc = _new_acc();
  _walk($_, $acc) for @forms;
  my ($all) = _all_heads($acc);
  return (_may_write_match_state($acc, $all),
          (grep { $all->{$_} } keys %LOOP_EXIT_HEAD) ? 1 : 0);
}

# ── Collection ────────────────────────────────────────────────────────────

# Called from Pl::Passes::run — the one place a lowered top-level form is
# finished.  Walks the tree; a Raw leaf's TEXT goes to the scanner.
sub note_form {
  return unless $ON;
  my ($form) = @_;
  _walk($form, $ACC);
  return;
}

sub note_text {
  return unless $ON;
  _scan_text($_[0], $ACC);
  return;
}

sub _scan_text {
  my ($text, $acc) = @_;
  return unless defined $text && length $text;
  $acc->{TEXT_CHUNKS}++;
  while ($text =~ /\(([^\s()"]+)/g) { $acc->{TEXT_HEAD}{ _canon($1) }++ }
  # THE `local` SITE CORRECTION, measured s470bm on five spellings.  The whole
  # `local` family is v1 TEXT (a raw_wrap open), and it has TWO shapes:
  #
  #   local $g = 2;        (p-local-cell $g (p-box-for-local 2)   <- BOTH heads
  #   local @ga = (2);     (p-local-cell @ga (p-copy-array …)     <- one head
  #   local $h{a} = 3;     (p-local-hash-elem-init %h "a" 3       <- one head
  #   local $/ = ":";      (let (($/ (p-box-for-local ":")))      <- NO p-local
  #   local $_ = "x";      (let (($_ (p-box-for-local "x")))      <- NO p-local
  #
  # So `p-box-for-local` is sometimes the site's only marker and sometimes
  # merely the VALUE wrapper of a `p-local-*` call.  Counting both heads gave
  # 6 sites for 5 `local`s; counting only `p-local-*` gave 3.  The site count
  # is therefore (p-local-* heads) + (p-box-for-local) − (the wraps), and this
  # counts the wraps.
  $acc->{LOCAL_VALUE_WRAPS}++
    while $text =~ /\(p-local-[^\s()]*\s+[^\s()]+\s+\(p-box-for-local\b/g;
  return;
}

# `pcl::p-qr` and `pcl:p-defpackage` are the same ops as `p-qr`/
# `p-defpackage`; the emitter writes a few heads package-qualified.  ONE
# canonicalisation, or the same op is counted under two names.
sub _canon {
  my ($n) = @_;
  $n =~ s/\Apcl::?//;
  return $n;
}

sub _walk {
  my ($f, $acc) = @_;
  # One frame per statement (each `my` nests the block remainder): a block of
  # >100 statements crosses perl's depth-100 report threshold legitimately
  # (the s403 ruling: tree walkers get 'recursion'; #1531).
  no warnings 'recursion';
  return unless defined $f;
  if (!ref $f) { return }
  if (Pl::CLForm::is_raw($f))      { _scan_text($$f, $acc); return }
  if (Pl::CLForm::is_raw_wrap($f)) {
    _scan_text($f->{open}, $acc);
    _walk($_, $acc) for @{ $f->{body} };
    return;
  }
  return unless ref $f eq 'ARRAY';
  my ($head, @args) = @$f;

  if (!ref $head) {
    my $h = _canon($head);
    if ($h ne 'list') {
      $acc->{HEAD}{$h}++;
      _note_special($h, \@args, $acc);
    }
    else {
      # A headless list: a let-binding list, a lambda list, a facts plist.
      # Nothing to count as an op; its members are walked below.
    }
  }
  # A head that is itself a form ((lambda ...) ARGS) is not walked: the
  # match-state fact must not read it as "no writer" (#5545).
  else { $acc->{FORM_HEAD}++ }
  _walk($_, $acc) for @args;
  return;
}

# The head-specific readings: the declaration classes (ir-spec §2b.2a), the
# p-sub facts plist (§5.1), and the two element-write shapes.
sub _note_special {
  my ($h, $args, $acc) = @_;
  if ($h eq 'p-let')        { _note_let_entries($args->[0], $acc) }
  elsif ($h eq 'p-raw-params') { _note_param_entries($args->[0], $acc) }
  elsif ($h eq 'p-sub')     { $acc->{SUBS}++; _note_sub_facts($args->[2], $acc) }
  elsif ($h eq 'setf')      { $acc->{SETF_ELEM}++  if _is_elem_place($args->[0]) }
  elsif ($h eq 'p-setf')    { $acc->{PSETF_ELEM}++ if _is_elem_place($args->[0]) }
  # `$x =~ tr///' binds through p-=~ but writes no match state (probed): a
  # binding whose operation is a LITERAL (p-tr ...) form is not a writer (#5545).
  elsif ($h eq 'p-=~' || $h eq 'p-!~') {
    $acc->{TR_BIND}++
      if ref $args->[1] eq 'ARRAY' && !ref $args->[1][0] && _canon($args->[1][0]) eq 'p-tr';
  }
  # THE `local` SITE CORRECTION (see _scan_text) for the TREE spelling: since
  # s533c the `local` statement is a tree, `(p-local-cell $g (p-box-for-local
  # 2) …)` -- the same two heads for one site, the same shape test.
  $acc->{LOCAL_VALUE_WRAPS}++
    if $h =~ /\Ap-local-/ && @$args >= 2 && !ref $args->[0]
    && ref $args->[1] eq 'ARRAY' && !ref $args->[1][0]
    && _canon($args->[1][0]) eq 'p-box-for-local';
  # THE REGEX TIER (task #1211): a regex literal carries `:tier :native` /
  # `:pcre` / `:refused` / `:dynamic` in its keyword form (ir-spec §10 regex
  # row), so the histogram is a read of the emitted tree — this is what makes
  # `needs.regex.tier` a measurement instead of the `unclassified` it printed
  # before B5.
  if ($TIER_HEAD{$h}) {
    my $t = _plist_value($args, ':tier');
    $acc->{TIER}{ $t =~ s/\A://r }++ if defined $t;
  }
  if ($ASSIGN_HEAD{$h} && _is_magic_name($args->[0])) {
    $acc->{HEAD}{'#magic-write'}++;
  }
  return;
}

# The value of KEY in a keyword-plist argument run, or undef.  Stops at the
# first non-keyword: `p-subst`'s `:pat` value can be an arbitrary form, so the
# scan reads pairs rather than assuming positions.
sub _plist_value {
  my ($args, $key) = @_;
  for (my $i = 0; $i + 1 < @$args; $i += 2) {
    return undef if ref $args->[$i] || $args->[$i] !~ /\A:/;
    return $args->[$i + 1] if $args->[$i] eq $key;
  }
  return undef;
}

sub _is_elem_place {
  my ($p) = @_;
  return 0 unless ref $p eq 'ARRAY' && !ref $p->[0];
  return $ELEM_PLACE{ _canon($p->[0]) } ? 1 : 0;
}

# `(p-let ((NAME CLASS INIT . FACTS) …) …)` — the bindings are a headless
# list of headless lists.
sub _note_let_entries {
  my ($bindings, $acc) = @_;
  return unless ref $bindings eq 'ARRAY' && !ref $bindings->[0]
             && $bindings->[0] eq 'list';
  for my $e (@$bindings[1 .. $#$bindings]) {
    next unless ref $e eq 'ARRAY' && !ref $e->[0] && $e->[0] eq 'list';
    my (undef, $name, $class, undef, @facts) = @$e;
    next if ref $class || !defined $class || $class !~ /\A:/;
    $acc->{PLET_CLASS}{$class}++;
    for (my $i = 0; $i < @facts; $i += 2) {
      next if ref $facts[$i] || $facts[$i] !~ /\A:/;
      $acc->{PLET_FACT}{ $facts[$i] }++;
    }
  }
  return;
}

# `(p-raw-params ((NAME CLASS) …) …)`
sub _note_param_entries {
  my ($params, $acc) = @_;
  return unless ref $params eq 'ARRAY' && !ref $params->[0]
             && $params->[0] eq 'list';
  for my $e (@$params[1 .. $#$params]) {
    next unless ref $e eq 'ARRAY' && !ref $e->[0] && $e->[0] eq 'list';
    my $class = $e->[2];
    next if ref $class || !defined $class || $class !~ /\A:/;
    $acc->{PARAM_CLASS}{$class}++;
  }
  return;
}

# `(p-sub pl-NAME LAMBDA-LIST FACTS body…)` — FACTS is at a FIXED position
# and is a headless plist, possibly empty (ir-spec §5.1).
sub _note_sub_facts {
  my ($facts, $acc) = @_;
  return unless ref $facts eq 'ARRAY' && !ref $facts->[0]
             && $facts->[0] eq 'list';
  my @kv = @$facts[1 .. $#$facts];
  for (my $i = 0; $i < @kv; $i += 2) {
    next if ref $kv[$i] || $kv[$i] !~ /\A:/;
    $acc->{SUB_FACT}{ $kv[$i] }++;
  }
  return;
}

# ── The report ───────────────────────────────────────────────────────────

sub _count { my ($h, @k) = @_; my $n = 0; $n += $h->{$_} // 0 for @k; return $n }

# The head census of one accumulator: the runtime vocabulary by SPELLING and
# everything else, merged from the walked forms and the regex-scanned text.
# Returns the merged map and the magic-write count taken out of it.
sub _all_heads {
  my ($acc) = @_;
  my %all;
  $all{$_} += $acc->{HEAD}{$_}      for keys %{ $acc->{HEAD} };
  $all{$_} += $acc->{TEXT_HEAD}{$_} for keys %{ $acc->{TEXT_HEAD} };
  my $magic_writes = delete($all{'#magic-write'}) // 0;
  return (\%all, $magic_writes);
}

# The OBLIGATION classes of one accumulator, as `group => count` or
# `group => {sub => count}`.  Shared by `report` (whole program) and
# `needs_of_form` (one sub) — one reading of %OBLIGATION, so a sub's `:needs`
# and the program's `needs` can never disagree about what a class is.
sub _needs_from {
  my ($acc, $all, $magic_writes) = @_;
  my %needs;
  for my $k (keys %$all) {
    my $cls = $OBLIGATION{$k} or next;
    my ($group, $sub) = split /\./, $cls, 2;
    if (defined $sub) { $needs{$group}{$sub} += $all->{$k} }
    else              { $needs{$group} += $all->{$k} }
  }
  # The `local` site count, corrected for the value-wrapper double count
  # (see _scan_text).  Clamped at 0: an arithmetic correction must never make
  # a count negative, and if it ever would the shape assumption has changed —
  # which is what Pl/t/manifest-01.t's exact rows are there to catch.
  if (($needs{dynamic_scope}{local} // 0) && $acc->{LOCAL_VALUE_WRAPS}) {
    my $n = $needs{dynamic_scope}{local} - $acc->{LOCAL_VALUE_WRAPS};
    $needs{dynamic_scope}{local} = $n > 0 ? $n : 0;
  }
  $needs{dynamic_scope}{magic_global_write} = $magic_writes if $magic_writes;
  return \%needs;
}

# THE PER-SUB OBLIGATIONS (task #1214, Part B item B3; ir-spec §5.1).
# The `:needs` list on `p-sub`'s facts plist: the obligation CLASSES this sub's
# own body exercises, spelled as keywords with §10b's own class names
# (`:nonlocal_exit.die`, `:io`) so the two answers cannot drift.  A backend
# reads it to compile a program PARTIALLY — every sub whose classes it
# implements — and, on the CL target, to see where a frame or a save/restore
# stack is provably unnecessary (plan §B.3's table).
#
# ALWAYS COMPUTED, not gated on `--manifest`: absence is the valuable half of
# the fact ("nothing in this sub can throw"), so an empty list is printed
# rather than omitted.  Cost is one walk of the body the emitter has just
# built, no second representation.
sub needs_of_form {
  my ($form) = @_;
  my $acc = _new_acc();
  _walk($form, $acc);
  my ($all, $magic) = _all_heads($acc);
  my $needs = _needs_from($acc, $all, $magic);
  my @classes;
  for my $g (sort keys %$needs) {
    if (ref $needs->{$g} eq 'HASH') {
      push @classes, map { ":$g.$_" } grep { $needs->{$g}{$_} } sort keys %{ $needs->{$g} };
    }
    elsif ($needs->{$g}) { push @classes, ":$g" }
  }
  # The regex TIERS this sub's literals need, from the same walk.
  push @classes, map { ":regex.$_" } grep { $acc->{TIER}{$_} } sort keys %{ $acc->{TIER} };
  # `:match` -- running the body may write the match state inline, so its
  # frame needs the capture scope (task #5545; %MATCH_STATE_HEAD above).  The
  # p-sub macro builds the scope unless `:needs` is PRESENT and lacks `:match`.
  push @classes, ':match' if _may_write_match_state($acc, $all);
  return @classes;
}

sub report {
  my (%o) = @_;
  my ($all_ref, $magic_writes) = _all_heads($ACC);
  my %all = %$all_ref;
  my (%uses, %other);
  for my $k (keys %all) {
    if ($k =~ /\A%?p-/ || $k =~ /\A%pcl-/) { $uses{$k} = $all{$k} }
    else { $other{$k} = $all{$k} }
  }

  my %needs = %{ _needs_from($ACC, \%all, $magic_writes) };
  $needs{dynamic_scope}{magic_global_write} = $magic_writes;
  # Every class is PRESENT with a zero, never absent: "the program does not
  # need tie" is an answer, and a missing key would make a consumer guess.
  $needs{$_} //= 0 for qw(tie overload formats xs io process);
  for my $g (qw(dynamic_scope nonlocal_exit string_eval regex phase)) {
    $needs{$g} //= {};
  }
  $needs{dynamic_scope}{local}       //= 0;
  $needs{nonlocal_exit}{$_}          //= 0 for qw(return loop_control goto die eval_block);
  $needs{string_eval}{$_}            //= 0 for qw(eval thunk);
  $needs{regex}{$_}                  //= 0 for qw(literal interpolated qr subst tr split);
  $needs{regex}{tier} = { map { ($_ => $ACC->{TIER}{$_} // 0) } qw(native pcre refused dynamic) };
  $needs{phase}{$_}                  //= 0 for qw(begin check eval_when run_blocks);

  # The Kind-A/Kind-B licences.  `fired`/`candidates` wherever the tree can
  # say both — a bare `fired` where it cannot.
  my $scalarish = _count($ACC->{PLET_CLASS}, ':box', ':scalar', ':num', ':str', ':str-buffer');
  my %facts = (
    'raw-slot' => {
      fired      => _count($ACC->{PLET_CLASS}, ':scalar', ':num', ':str', ':str-buffer'),
      candidates => $scalarish,
    },
    'raw-numeric' => {
      fired      => _count($ACC->{PLET_CLASS}, ':num', ':str'),
      candidates => $scalarish,
    },
    'str-buffer' => {
      fired      => _count($ACC->{PLET_CLASS}, ':str-buffer'),
      candidates => $scalarish,
    },
    'foreach-range' => {
      fired      => _count(\%all, 'p-foreach-range', 'p-foreach-range-raw'),
      candidates => _count(\%all, 'p-foreach', 'p-foreach-raw',
                                  'p-foreach-range', 'p-foreach-range-raw'),
    },
    'foreach-raw' => {
      fired      => _count(\%all, 'p-foreach-raw', 'p-foreach-range-raw'),
      candidates => _count(\%all, 'p-foreach', 'p-foreach-raw',
                                  'p-foreach-range', 'p-foreach-range-raw'),
    },
    'local-push' => {
      fired      => _count(\%all, '%p-push1'),
      candidates => _count(\%all, '%p-push1', 'p-push'),
    },
    'classic-sort' => {
      fired      => _count(\%all, '%p-sort-classic'),
      candidates => _count(\%all, '%p-sort-classic', 'p-sort'),
    },
    'tail-return' => {
      fired      => _count(\%all, 'p-tail-value'),
      candidates => _count(\%all, 'p-tail-value', 'p-return'),
    },
    'elem-setf' => {
      fired      => $ACC->{SETF_ELEM},
      candidates => $ACC->{SETF_ELEM} + $ACC->{PSETF_ELEM},
    },
    # insensitive-call's licence is a SUB fact, not a call-site shape the tree
    # can count both sides of: what the IR carries is the proof.
    'insensitive-call' => {
      fired      => $ACC->{SUB_FACT}{":wantarray-insensitive"} // 0,
      candidates => $ACC->{SUBS},
    },
    # The declaration/parameter/sub verdicts themselves (#1035) — a fast
    # backend's raw material (plan-speed-and-ir §B.3).
    'declaration_classes' => { %{ $ACC->{PLET_CLASS} } },
    'declaration_facts'   => { %{ $ACC->{PLET_FACT} } },
    'parameter_classes'   => { %{ $ACC->{PARAM_CLASS} } },
    'sub_facts'           => { subs => $ACC->{SUBS}, %{ $ACC->{SUB_FACT} } },
  );

  return {
    file        => $o{file},
    mode        => $o{mode},
    generation  => $o{generation},
    manifest_version => $VERSION,
    # WHAT THIS TRANSPILE READ (task #1261).  The same ONE dependency walk the
    # runtime's cache sidecar is written from (Pl::ProtoCache's frames): every
    # module or file whose prototypes/exports decided how this program parses.
    # A backend author reads it as "these files are part of my input"; the
    # runtime reads the sidecar form of it to decide whether a cached
    # transpile is still valid.
    depends     => ($o{depends} || []),
    # The v1-text chunks the head census could only REGEX, not walk.  Nonzero
    # means `uses` is approximate for those chunks and says so out loud.
    text_scanned => $ACC->{TEXT_CHUNKS},
    uses        => \%uses,
    uses_other  => \%other,
    needs       => \%needs,
    facts       => \%facts,
  };
}

1;
