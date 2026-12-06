#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# global-partition-01.t — Pl::GlobalPartition, the ONE answer to "does this
# global keep a dynamic binding?" that direction D's two emitters share
# (task #289 step 2, plan docs/direction-d-plan.md).
#
# Why this file is worth its seconds: the declaration emitter and the `local`
# lowering live in different modules (Pl/Parser2.pm and Pl/Parser.pm), and a
# disagreement between them is a LOAD-TIME error, not a wrong answer — SBCL
# refuses a name that is both `defvar`-special and `define-symbol-macro`'d.
# Pinning the predicate here means the two call sites can be read as "asks the
# shared function" without re-deriving the set at each one.
#
# Pure perl, no SBCL spawn.
use v5.30;
use utf8;                # the #313 rows below name a Unicode package
use strict;
use warnings;
use Test::More;
# The #313 rows put Unicode names in their descriptions; without this the TAP
# stream warns "Wide character in print" on every one of them.
binmode(Test::More->builder->$_, ':encoding(UTF-8)')
  for qw(output failure_output todo_output);
use FindBin;
use lib "$FindBin::Bin/../..";
use Pl::GlobalPartition qw(is_exception_global partition_name);

# --- ORDINARY: user package variables become symbol-macro cells -------------
for my $n ('$x', '@arr', '%h', '$VERSION', '@ISA', '%config', '$_private',
           '$x9', 'Foo::$x', 'Foo::@ISA', 'Foo::Bar::%h', '|Foo Bar|::$x',
           '@a', '@b', '%a', '%b') {
  is(partition_name($n), 'ordinary', "ordinary: $n");
}

# --- EXCEPTION (b): word-shaped but runtime-owned / thread-of-control -------
for my $n ('$_', '@_', '%_', '%_args', '@ARGV', '$ARGV', '@ARGVOUT', '@INC', '%INC',
           '%ENV', '%SIG') {
  is(partition_name($n), 'exception', "exception, runtime-owned: $n");
}

# The sort pair is bound BY the sort lowering — in every package (#287).
for my $n ('$a', '$b', 'Foo::$a', 'Foo::$b', '|Foo Bar|::$a') {
  is(partition_name($n), 'exception', "exception, sort pair: $n");
}

# --- EXCEPTION (a): not word-shaped ----------------------------------------
# Punctuation and caret magic, in every spelling the emitters produce.  These
# are also where `local` runs hot, which is the whole reason they keep the
# fast dynamic bind (plan §2).
for my $n ('$@', '$!', '$1', '$0', '$/', '$\\', '$|', '$.', '$,', '$;', '$?',
           '@#', '|$.|', '|$"|', '|$^W|', '|${^MPE}|', '|${^WARNING_BITS}|',
           '$^W', '%+', '@-', '@+') {
  is(partition_name($n), 'exception', "exception, not word-shaped: $n");
}

# Non-variables and junk answer 'exception' — the conservative side, which
# leaves today's emission in place rather than minting a cell for a form that
# is not a variable at all.
for my $n ('(p-stash "Foo")', '(unbox $r)', 'pcl-local-rhs-0', '', undef,
           '$', '@', 'Foo::', '$x-y', '%pcl-str-buffer') {
  is(partition_name($n), 'exception',
     'exception, not a plain variable: ' . (defined $n ? "'$n'" : 'undef'));
}

# --- is_exception_global is the boolean face of the same answer ------------
ok(is_exception_global('$_'),   'is_exception_global true for $_');
ok(!is_exception_global('$x'),  'is_exception_global false for $x');
ok(is_exception_global('$a'),   'is_exception_global true for $a');
ok(!is_exception_global('@a'),  'is_exception_global false for @a');

# --- the cross-table coincidence, pinned ----------------------------------
# %PKG_SWITCH_IMMUNE_VARS answers a DIFFERENT question ("can an in-block
# `package X;` re-home this name?"), and the tables are deliberately separate.
# They happen to agree today on every name that table lists; if a future
# session changes one, this row fails and forces the other to be re-decided
# on its own cause instead of drifting silently.
my @immune = qw($_ @_ %_ %_args @ARGV $ARGV @ARGVOUT @INC %ENV %INC %SIG);
my @disagree = grep { !is_exception_global($_) } @immune;
is_deeply(\@disagree, [],
          'every %PKG_SWITCH_IMMUNE_VARS name is also a partition exception');

# ...and the converse is NOT claimed: $a/$b are partition exceptions but were
# deliberately REMOVED from the immune table by #287.
ok(is_exception_global('$a'), '$a is a partition exception');

# --- Unicode names are ORDINARY (task #313) --------------------------------
# `use utf8` source gives PCL real Unicode package and variable names (perl's
# own t/mro/*_utf8.t).  The segment head used to be matched ASCII-only while
# the rest was \w, so a name whose FIRST character is non-ASCII failed to
# split and fell to EXCEPTION = `defvar` — colliding at load time with the
# symbol-macro cell p-defpackage had already made for that package's @ISA.
# `Baɾ::@ISA` passed even then (ASCII head), which is why only the *_utf8
# suite files ever crashed; both spellings are pinned here.
for my $n ('બʑ::@ISA', 'Baɾ::@ISA', 'બʑ::$VERSION', 'Ünïcode::Bʑ::%h',
           '$café', '@bʑ', 'બʑ::Inner::@a') {
  is(partition_name($n), 'ordinary', "ordinary, Unicode name: $n");
}
# The exception causes still win over a Unicode PACKAGE: cause (b) keys on the
# bare name, which is what the sort lowering and the runtime bind.
is(partition_name('બʑ::$a'), 'exception', 'sort pair stays an exception in a Unicode package');
# A digit may not start an identifier — still not word-shaped.
is(partition_name('9bad::$x'), 'exception', 'digit-initial package segment is not word-shaped');

# --- $Pl::Parser2::VAR_TOKEN_RX: the free-global scan's NAME CLASS (#1650) --
# The declaration pass scans EMITTED CL TEXT for undeclared package globals,
# and its two readings (the unqualified scan and the cross-package scan) share
# this one class.  It is pinned here, beside the partition predicate, because
# the class is where perl's rule for a DIGIT-headed name lives and that rule is
# narrow: a digit-headed variable name must be ALL DIGITS and, beyond one
# digit, must not start with `0`.  PROBED vs perl 5.40.3:
#     @0a  = (1)   syntax error ("Bareword found where operator expected")
#     @02x = (1)   "Numeric variables with more than one digit may not start with '0'"
#     @007 = (1)   same
#     @1, %12, @119797   legal ordinary package containers
# The first version of this class was "a digit then word characters", which
# minted a phantom `%02x` out of `(p-sprintf "%02x" …)` in perl-tests/sort.t --
# caught by tools/corpus-diff.pl, and the task-#66 phantom one sigil over.  So
# the NEGATIVES below are the point of these rows, not the positives.
require Pl::Parser2;
# `no warnings 'once'`: a runtime `require` means the compiler sees this
# package variable named exactly once here, which is not a typo.
my $vt = do { no warnings 'once'; $Pl::Parser2::VAR_TOKEN_RX };
for my $n ('$x', '@arr', '%h', '$_private', '@a9', '@1', '%1', '%12', '@119797',
           '@424242') {
  ok("$n" =~ /\A$vt\z/, "VAR_TOKEN_RX matches $n");
}
for my $n ('@0a', '@02x', '@007', '%02x', '$1', '$119797', '@', '%', '$0z9!',
           '@-', '%+') {
  ok("$n" !~ /\A$vt\z/, "VAR_TOKEN_RX does NOT match $n");
}
# …and the scan's own use of it: a format spec in a CL string must not yield a
# name even when the string is scanned as code (the sort.t phantom).  `%02x`
# cannot match even as a PREFIX, which is what the possessive/lookahead buys.
ok('%02x' !~ /$vt/, 'VAR_TOKEN_RX finds no name inside the format spec %02x');
ok('%1x'  !~ /$vt/, 'VAR_TOKEN_RX finds no name inside the format spec %1x');

# --- _blank_string_innards: a `\|` stays INSIDE a pipe symbol (#1655) -------
# The same pass's other half.  It blanks CL string literals and `;` comments
# before the scan reads the emitted text, so that a name occurring only in
# string DATA (an eval'd Perl source, a sprintf format, a `format` picture
# line) cannot be declared a package global.  perl's `$|` compiles to the
# pipe-quoted symbol `|$\||` -- the inner pipe is ESCAPED -- and the pipe
# branch used to end the region there, after which the real closing pipe
# opened a NEW region and the blanker ran one region out of phase for the rest
# of the file: every string literal after the first `$|` was read as CODE (and,
# where quote parity inverted, real code was blanked as if it were a string).
# The rows below pin both directions.
{
  my $blank = \&Pl::Parser2::_blank_string_innards;
  # Expectations are built with `' ' x length` so a space count can never be
  # miscounted by hand: sp('…') is the blanked stand-in for that text.
  my $sp = sub { ' ' x length $_[0] };
  # A plain string's innards go blank; the delimiters stay.
  is($blank->('(p-print "hello $x")'),
     '(p-print "' . $sp->('hello $x') . '")',
     'blanker: a string literal is blanked, delimiters kept');
  # A pipe symbol passes through WHOLE -- it is code, not data.
  is($blank->('(p-setf |$;| 1)'), '(p-setf |$;| 1)',
     'blanker: an unescaped pipe symbol passes through whole');
  # THE REGRESSION: `|$\||` must not end at its escaped pipe, so the string
  # that follows is still recognised as a string and blanked.
  is($blank->('(p-setf |$\|| 1) (pl-plan "tests" 205)'),
     '(p-setf |$\|| 1) (pl-plan "' . $sp->('tests') . '" 205)',
     'blanker: a string after |$\\|| is still blanked (#1655)');
  # A `format` picture line and an eval'd Perl source are the two shapes that
  # minted phantoms once the phase slipped.
  is($blank->('(p-setf |$\||1)(p-array-init "@0##")'),
     '(p-setf |$\||1)(p-array-init "' . $sp->('@0##') . '")',
     'blanker: a format picture after |$\\|| is blanked (#1655)');
  # A `;` comment is blanked to end of line, and the newline survives.
  is($blank->("(a) ; my \$x = 1\n(b)"),
     '(a) ' . $sp->('; my $x = 1') . "\n(b)",
     'blanker: a line comment is blanked, the newline kept');
  # #\" is a CHARACTER literal and must not open a string.
  is($blank->('(p-eq $c #\") (f "zz")'),
     '(p-eq $c #\") (f "' . $sp->('zz') . '")',
     'blanker: #\\" does not open a string');
}

done_testing();
