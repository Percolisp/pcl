#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# bareword-call-01.t — task #266: when is a bare NAME (no parens, no args) a
# CALL and when is it the string "NAME"?
#
# Perl decides at COMPILE time, top-down: a call only if the name is already
# known callable where the call site is compiled; otherwise (no `strict subs`)
# the bareword is simply its own text.  PCL got both halves wrong:
#
#   * a QUALIFIED name never matched the sub tables (they are keyed by the bare
#     name plus a package), so `Foo::init` read as the string even with
#     `sub init` in package Foo ABOVE it — perl calls;
#   * the whole-file pre-scan made the answer position-blind, so a call site
#     ABOVE `sub foo {…}` was told the name is callable — perl reads "foo".
#     Qualified, the two compounded into a SILENT WRONG: a call to a sub not
#     yet defined, which returned EMPTY.
#   * and an unknown name at the END of a list (`print "x=", nosuch;`) fell
#     through to a funcall that CRASHED at load with an undefined function.
#
# The INVERSE guards matter as much: PCL's compile-time name knowledge is
# incomplete (builtins outside the arity table, subs from a `require`d file,
# `:DEFAULT` imports), so a lone bareword starting its own run must still be a
# CALL — `next;`, `goto again;`, `rel2abs(curdir)`.
#
# Every expectation below is the live `perl` answer (probed s374).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 87;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    is(run_cl($code), $expected, $name);
}

my $DECL_Q = 'package Foo; sub init { return 7 } package main;';

# ── QUALIFIED name, declared ABOVE: perl CALLS ───────────────────────────────
test_cl('qualified bareword declared above, mid-list, is a call',
    qq{$DECL_Q\nprint "R=", Foo::init, "!\\n";}, "R=7!\n");

test_cl('qualified bareword declared above, end of list, is a call',
    qq{$DECL_Q\nprint "R=", Foo::init; print "!\\n";}, "R=7!\n");

# ── QUALIFIED name, declared BELOW: perl STRINGIFIES ─────────────────────────
test_cl('qualified bareword declared below, mid-list, is the string',
    qq{print "R=", Foo::init, "!\\n";\n$DECL_Q}, "R=Foo::init!\n");

# This one was the filed #266 silent wrong: PCL called a sub not yet defined
# and printed nothing at all.
test_cl('qualified bareword declared below, end of list, is the string',
    qq{print "R=", Foo::init; print "!\\n";\n$DECL_Q}, "R=Foo::init!\n");

# ── name declared NOWHERE: perl STRINGIFIES (this used to CRASH) ─────────────
test_cl('unknown qualified bareword at end of list is the string, not a crash',
    qq{print "R=", Nope::nope; print "!\\n";}, "R=Nope::nope!\n");

test_cl('unknown plain bareword at end of list is the string, not a crash',
    qq{print "R=", nosuch; print "!\\n";}, "R=nosuch!\n");

# ── PLAIN name, position decides ─────────────────────────────────────────────
test_cl('plain bareword declared above is a call',
    qq{sub init { return 7 }\nprint "R=", init, "!\\n";}, "R=7!\n");

test_cl('plain bareword declared below is the string',
    qq{print "R=", init, "!\\n";\nsub init { return 7 }}, "R=init!\n");

# ── INVERSE GUARDS: the shapes the widening must NOT touch ───────────────────

# A control-flow operator is callable everywhere, including after a comma —
# `last` here exits the loop, so nothing is ever pushed (perl: @a is empty).
test_cl('`push @a, last;` is a last, not the string "last"',
    'my @a; for (1) { push @a, last; } print "n=", scalar(@a), "\n";', "n=0\n");

test_cl('`redo` after && is a redo, not the string "redo"',
    'my $n = 2; my $c = 0; { $c++; $n-- && redo; } print "c=$c\n";', "c=3\n");

# A lone bareword starting its own run keeps CALLING: this compiler cannot see
# every name perl can (here: declared later in the file, reached at runtime).
test_cl('a bare statement-position call to a sub declared below still calls',
    'my $r = 0; sub later { $r = 5 } later(); print "r=$r\n";', "r=5\n");

# A class-name invocant is not a value bareword — it must keep its runtime
# sub-or-class resolution, not be flattened to a string by the string reading.
test_cl('bareword class invocant before -> still dispatches',
    'sub new { my $c = shift; bless {}, $c } my $o = main -> new (sub {1});'
  . ' print "r=", ref($o), "\n";', "r=main\n");

# `Foo::` (trailing ::) is perl's explicit class-name string, value "Foo".
test_cl('bless into a trailing-:: bareword class',
    'my $x = 5; my $r = bless \$x, Foo::; print "ref=", ref($r), "\n";',
    "ref=Foo\n");

# Under `strict subs` perl would refuse an unknown bareword at compile time;
# PCL does not reproduce compile-time refusal (principle 9) and keeps the CALL,
# because a sub installed through a dynamic glob is invisible here but real at
# runtime (task #193).  Guard that the strict path did not move.
test_cl('under strict subs a declared sub is still a plain-bareword call',
    'use strict; use warnings; sub helper { 42 } print "h=", helper;'
  . ' print "\n";', "h=42\n");

# ── `-BAREWORD` autoquoting: the fat comma and the hash subscript (#234) ─────
#
# Perl autoquotes a `-BAREWORD` in the two positions that autoquote at all —
# before `=>` and inside a hash subscript — and the STRING reading wins over
# the operator one.  PPI hands a single-letter `-f` over as the FILETEST
# operator token, so neither autoquote site recognised it: the `$_` default
# turned it into `-f($_)` and the result ATE the next list element, or produced
# an empty key.  `-foo` and `-1` tokenize differently and were always right.

test_cl('a filetest letter before => is the key "-f", not a filetest',
    'my %h = (-f => 4, abc => 3);'
  . ' print join(",", map { "$_=$h{$_}" } sort keys %h), "\n";',
    "-f=4,abc=3\n");

test_cl('a filetest letter is a hash KEY in a subscript and in interpolation',
    'my %h; $h{-f} = 1; $h{-foo} = 2; $h{-1} = 4;'
  . ' print join(",", sort keys %h), " i=$h{-f}\n";',
    "-1,-f,-foo i=1\n");

# INVERSE: a REAL filetest whose RESULT the fat comma follows keeps running —
# perl only autoquotes the word IMMEDIATELY before `=>`.
test_cl('a filetest applied to an operand is still a filetest before =>',
    'sub g { return "[@_]" } my $f = "/etc/hostname";'
  . ' print g(-e $f => 1), " ", (-e $f ? "y" : "n"), "\n";',
    "[1 1] y\n");

# INVERSE: an ARRAY subscript is not autoquoted in perl, and a numeric key is
# still the number.
test_cl('array subscripts and numeric keys are untouched',
    'my @a = (10,20,30); my %h = (-1 => 5);'
  . ' print "$a[-1] $a[1] ", join(",", %h), "\n";',
    "30 20 -1,5\n");

# ── `x`: the one operator-shaped name that is a legal sub name (task #361) ───
#
# PPI decides operator-vs-term by looking at the token before `x`, and counts
# any Word as a complete term — so `print x(), …` came out as
# `(print $_) x ()`, which prints NOTHING and says nothing (silent wrong, rc 0).
# perl reads it as the call, because a list operator cannot be the left operand
# of `x`.  The repair (Parser2::_repair_word_x_call) fires only when the word
# before is not a DECLARED term, which is what keeps the three inverse guards
# below reading as repetition.

test_cl('a call to a sub named x after print is a call, not repetition',
    qq{sub x { "PKG" }\nprint x(), "|\\n";}, "PKG|\n");

test_cl('the same call without parens is still a call',
    qq{sub x { "V" }\nprint x, "|\\n";}, "V|\n");

test_cl('a call to x after a FILEHANDLE word is a call',
    qq{sub x { "S" }\nprint STDOUT x(), "|\\n";}, "S|\n");

# INVERSE: a DECLARED constant IS a term, so `x` after it stays the operator —
# and this shape used to be dropped whole ("Fell through. Missing case: []")
# because PCL read every ALL-CAPS bareword after print as a filehandle.
test_cl('a constant before x keeps the repetition operator',
    qq{use constant FOO => "-";\nprint FOO x 3, "\\n";}, "---\n");

# INVERSE: same for the other binary operators after a constant — all three
# were dropped statements before #361.
test_cl('a constant before . - == is an operand, not a filehandle',
    qq{use constant N => 10;\nuse constant S => "a";\n}
  . qq{print S . "b", " ", N - 1, " ", (N == 10 ? "y" : "n"), "\\n";},
    "ab 9 y\n");

# INVERSE: a real filehandle word followed by a term is still a filehandle,
# and a string or scalar before x is still repetition.
test_cl('print STDOUT -1 is a handle plus an argument; "-" x 5 is repetition',
    qq{print STDOUT -1, "\\n"; print "-" x 5, "\\n"; my \$s = "="; print \$s x 3, "\\n";},
    "-1\n-----\n===\n");

# ── INVERSE, s407 review: a METHOD NAME before an operator is a term ────────
# `$o->name x 3` was mis-repaired into `$o->name + x(3)` (undefined function
# main::pl-x) — a regression of the #361 repair; `$o->w / $o->h / 2` was
# dropped whole by the #351 repair; and `$o->w*w()` had always been dropped
# (PPI lexes `*w` as a glob after the method-name Word — the #354 hole).  One
# rule fixes all three: a Word after `->` ENDS A TERM (Parser2::
# _is_method_name_word), and the `x` repair fires only in a document that
# DECLARES a sub named x at all.
test_cl('a method call before x / * is a term: repetition, division, multiplication',
    qq{package Foo; sub new { bless {}, shift } sub name { "ab" } sub w { 12 } sub h { 3 }\n}
  . qq{package main; sub x { "X" } my \$o = Foo->new; my \$k = 2;\n}
  . qq{print \$o->name x 3, "|", \$o->w / \$o->h / 2, "|", \$o->w*\$k, "|", \$o->w*w(), "|", Foo->new->name x 2, "\\n";\n}
  . qq{sub w { 5 }},
    "ababab|2|24|60|abab\n");

test_cl('with no `sub x` in the document, WORD x N is repetition whatever WORD is',
    qq{package Foo; sub new { bless {}, shift } sub name { "ab" }\n}
  . qq{package main; my \$o = Foo->new; print \$o->name x 2, "|", (\$o->name) x 2, "\\n";},
    "abab|abab\n");

# ── §19b: the same `x` STARTING a statement ─────────────────────────────────
# `x` is INFIX, so a statement cannot begin with it — but PPI does begin one
# with it after a sub definition's closing brace, which is exactly how a sub
# named `x` is called with neither parens nor arguments.  perl's own
# t/op/lexsub.t writes `{ my sub x {…} x }` twice (lines 448 and 836), one
# census drop each.  The discriminator is PPI's TREE: the `x` must be the FIRST
# significant child of its Statement — which is what leaves `do { … } x 3` and
# `map { … } x 3` alone, since there the `x` is in the MIDDLE of a statement.
test_cl('a bare `x` after a sub definition is a CALL, not repetition',
    qq{sub x { print "PKG\\n" }\nx\n}, "PKG\n");

test_cl('the LEXICAL-sub spelling, both `my` and `state`',
    qq{use feature 'lexical_subs', 'state'; no warnings;\n}
  . qq[{ my sub x { print "LEX\\n" }  x }\n]
  . qq[{ state sub x { print "ST\\n" } x }\n], "LEX\nST\n");

# The negatives: a `do`/`map` block's brace does NOT end a statement, so the
# `x` after it is the operator — in a document that DOES declare `sub x`.
test_cl('`do { } x N` and `map { } LIST` keep the repetition operator',
    qq{sub x { "CALL" }\n}
  . qq{print do { "d" } x 2, "|", join("", map { \$_ } ("e") x 2), "\\n";},
    "dd|ee\n");

test_cl('a mid-statement `x` after a sub definition is still the operator',
    qq{sub x { "CALL" }\nmy \$s = "f";\nprint \$s x 3, "|", x(), "\\n";},
    "fff|CALL\n");

# ── A BAREWORD ALONE AS A STATEMENT (task #1249(7), s473h) ──────────────────
# perl answers a STRING CONSTANT at compile time, so `PERL;` as a file's last
# statement is a no-op ("Useless use of a constant in void context") and
# `sub f { FOO }` returns "FOO".  PCL emitted (pl-PERL) and died "Undefined
# subroutine &main::PERL called", which killed the whole run — ir-conform
# 213-oo and 239-refs matched perl's stdout and differed only in the exit code.
#
# #266's three-valued asymmetry decides which no-op, at this new site too:
# `not-yet` (this file declares the name BELOW) is positive knowledge and emits
# the string; `no` asks the IMAGE at run time (p-bareword-value), because PCL's
# callable set is incomplete and a sub imported by a `use` the prototype scan
# could not read must still be CALLED.  Every expectation is the live perl
# answer (probed s473h).

test_cl('a trailing bareword statement is a no-op, not a call',
    qq{no strict 'refs';\nprint "one\\n";\nPERL\n}, "one\n");

test_cl('a bareword statement mid-file does not stop the program',
    qq{no strict 'refs';\nFOO;\nprint "after\\n";\n}, "after\n");

test_cl('a bareword statement inside a block, and inside a sub body',
    qq{no strict 'refs';\n\{ BAZ; print "in-block\\n" \}\n}
  . qq{sub f \{ QUX; 7 \}\nprint "f=", f(), "\\n";\n},
    "in-block\nf=7\n");

test_cl('`not-yet`: a sub declared BELOW is NOT called',
    qq{FOO;\nprint "a\\n";\nsub FOO \{ print "CALLED\\n" \}\n}, "a\n");

test_cl('`yes` stands: a sub declared ABOVE IS called',
    qq{sub gg \{ print "CALLED\\n" \}\ngg;\nprint "a\\n";\n}, "CALLED\na\n");

# `study` and `reset` are perl BUILTINS that Config's arity table does not
# carry, so the classifier answers `no` for them — the emitter's own table
# (Pl::ExprToCL::source_call_is_builtin) is what keeps their call.  Without that
# guard `study;` silently became the string "study" (measured by corpus-diff
# on perl-tests/study.t, 8 sites).
test_cl('`study` stays a BUILTIN call, not a bareword string',
    qq{my \$s = "abc";\nstudy \$s;\nstudy;\nprint "ok\\n";\n}, "ok\n");

# The `no` verdict's whole point: an imported no-arg sub whose export list the
# prototype scan cannot read must still CALL at run time.  Test::More's
# `pass`/`fail`/`done_testing` are exactly that (measured: perl-tests/pack.t,
# signatures.t, splice.t and undef.t all spell one of them bare).
test_cl('a name the compiler cannot place is CALLED when the image has it',
    qq{sub helper \{ print "helper\\n" \}\nmy \$c = \\&helper;\n}
  . qq{no strict 'refs';\nhelper;\nprint "done\\n";\n}, "helper\ndone\n");

# ── #1996: a QUALIFIED name in a package this compiler CANNOT SEE INTO ───────
#
# No table here crosses a `use`: `declared_subs` holds only this file's subs,
# and the prototype table is keyed by the BARE name (#421) and carries only
# what the export scan could read plus `()`-prototypes (#365).  So `no` for
# `Ext::yes` means "cannot see into package Ext", never "perl finds no sub
# there" — and answering the STRING made `my %h = (b => Ext::yes)` store the
# text "Ext::yes" where perl stores what the sub returned.  The question goes
# to the IMAGE (`p-bareword-value`), the same answer #266's `no` verdict
# already gives a bareword standing alone as a statement.
#
# ONLY `no strict` reaches this: under `use strict` an undeclared bareword is
# a compile error, so the call reading already wins (probed both ways).
#
# The module is written here rather than named, because the FACT under test is
# "a sub the compiler cannot see", not any one module.
my $EXTDIR = tempdir(CLEANUP => 1);
{
    open my $efh, '>', "$EXTDIR/Ext.pm" or die $!;
    print $efh "package Ext;\nsub yes { 'Y' }\nsub no_args { 'N' }\n1;\n";
    close $efh;
}
my $USE_EXT = qq{use lib "$EXTDIR";\nuse Ext ();\n};

test_cl('a qualified name from a `use`d module is CALLED inside a paren list',
    qq{$USE_EXT\nmy \@l = (Ext::yes, 1);\nprint "\@l\\n";}, "Y 1\n");

test_cl('... and as a hash value',
    qq{$USE_EXT\nmy %h = (b => Ext::yes, c => 2);\nprint "\$h{b}\$h{c}\\n";},
    "Y2\n");

# The LEFT of a fat comma quotes an IDENTIFIER only: a qualified name is a word
# like any other (toke.c; probed 5.40.3, s556s1 -- the row said `Ext::yes', the
# answer PCL gave while it did not know the module's sub).
test_cl('a qualified name LEFT of `=>` is called when the sub is known, else its text',
    qq{$USE_EXT\nmy %h = (Ext::yes => 1);\nprint join(",", keys %h), "\\n";\n%h = (Ext::nosuch => 1, yes => 2);\nprint join(",", sort keys %h), "\\n";},
    "Y\nExt::nosuch,yes\n");

# A package with no such sub: the image answers perl's string, so the rewrite
# is answer-preserving where the old one was already right.
test_cl('a qualified name with NO sub behind it is still the string',
    qq{my \@l = (No::Such::Thing, 4);\nprint "\@l\\n";},
    "No::Such::Thing 4\n");

# #4762 (s537a): the same name with NOTHING after it -- the RHS of an
# assignment, a `return` operand, the sole element of a paren list, the last
# print argument (alone after print it is the handle, #5701) -- was CALLED and died "Undefined subroutine &Foo::nob".
# The no-previous-token position takes the same run-time answer: the string
# when no sub exists, a call when one does (imported, BEGIN-installed); a sub
# the file declares BELOW stays the string (perl does not know it yet).
# INVERSE: main 4a39a1c7 dies at the first line.
test_cl('#4762: an unknown qualified name with nothing after it is the string',
    qq{no warnings;\nmy \$y = Foo::nob; print "\$y\\n";\nsub r1 { return Foo::ret } print r1(), "\\n";\n}
  . qq{my \@i = (Foo::Bar); print "\@i\\n";\nmy \$z = Foo::late; print "\$z\\n";\nsub Foo::late { "LATE" }\n}
  . qq{print "", Foo::nob;\nprint "\\n";\n\$_ = "T"; print Foo::nob; print "|\\n";},
    "Foo::nob\nFoo::ret\nFoo::Bar\nFoo::late\nFoo::nob\n|\n");
test_cl('#4762: ... and a sub that exists at run time is still CALLED',
    qq{$USE_EXT\nBEGIN { *Imp::run = sub { "IMP" } }\nsub Foo::early { "EARLY" }\n}
  . qq{my \$v = Ext::yes; my \$w = Imp::run; my \$x = Foo::early;\nprint "\$v \$w \$x\\n";},
    "Y IMP EARLY\n");
# A LEADING `::` is main's stash for every symbolic name -- the run-time answer
# #4762's `::pass;` asks (t/op/attrs.t: a sub test.pl defines at BEGIN time
# was NOT called), `&{"::hello"}` and `*{"::made"} = sub {...}` inside another
# package (one splitter, %p-split-symbolic-name).  INVERSE: main 3d524ad7
# and 23f0f917 (MAIN-READY-87, re-probed s539) die "Undefined subroutine
# &::hello"; the tree before the splitter skipped the `::hello;` call.
test_cl('#4762: a leading :: names main for a bareword, a symbolic call and a glob',
    qq{no strict;\nBEGIN { *main::hello = sub { print "H(\@_)\\n"; "h" } }\n}
  . qq{package Other;\nsub f { ::hello; }\nf();\nprint &{"::hello"}(1), "\\n";\n}
  . qq{*{"::made"} = sub { "made" }; print main::made(), "\\n";\n}
  . qq{my \$t = ::nothere; print "\$t\\n";},
    "H()\nH(1)\nh\nmade\n::nothere\n");
# A qualified name a BEGIN-time glob install defines, read in a SUB body: an
# earlier parse marked the word unplaceable and the later one built a CALL
# from the marked token, whose head was emitted as the leaf FORM --
# `(|(p-bareword-value "Foo|::|pl-hi")|)`, an undefined function at run time.
# The word is the TAIL statement of the sub (its value is parsed again).
# PRE-EXISTING on main 3d524ad7 and 23f0f917 (both die: "The function
# |(p-bareword-value \"Foo|::|pl-hi\")| is undefined"); #4762 reached it at `::hello;`.
test_cl('a call built from a word an earlier parse marked unplaceable has a NAME head',
    qq{BEGIN { *Foo::hi = sub { "HI(\@_)" } }\nsub g { my \$x = Foo::hi; }\nsub h { Foo::hi; }\n}
  . qq{print g(), " ", h(), "\\n";},
    "HI() HI()\n");
# ... but in a builtin's HANDLE slot the same word is the handle: the first
# #4762 cut spelled `open Q::A, ...` / `opendir(Q::D, ...)` / `tell Q::A` /
# `-f Q::A` as `(p-bareword-value "Q::A")` and readdir read NOTHING (s537a's
# corpus-diff: perl-tests/method.t's `open Colour::H1, ...`).  INVERSE: the
# commit 33d96dd4 prints `0 0 -1`.
test_cl('#4762: a qualified bareword in a builtin handle slot stays the handle',
    qq{no strict;\nopen Q::A, "<", "/dev/null" or die;\nmy \$t = tell Q::A; close Q::A;\n}
  . qq{opendir Q::D, "/" or die; my \@e = grep { \$_ eq "tmp" } readdir Q::D; closedir Q::D;\n}
  . qq{opendir(Q::E, "/") or die; my \@f = grep { \$_ eq "tmp" } readdir(Q::E); closedir(Q::E);\n}
  . qq{print scalar(\@e), " ", scalar(\@f), " \$t\\n";},
    "1 1 0\n");

# An UNQUALIFIED unknown keeps #266's string reading — the corpus depends on
# it (`print "x=", nosuch;`, `\@ISA = (Exporter)`).
test_cl('an UNQUALIFIED unknown name in a list is still the string',
    qq{my \@l = (nosuchname, 5);\nprint "\@l\\n";}, "nosuchname 5\n");

# A CLASS-NAME ARGUMENT POSITION is positive knowledge, so the runtime lookup
# does NOT reach it: `bless $r, Some::Class` and `tie $s, Some::Class` name a
# class, and task #142's invariant is that the bareword and the quoted
# spelling emit the SAME bytes.  The DISCRIMINATING guard is the shape, in
# Pl/t/parser2-01.t (nine rows, which is what caught the #1996 collision); this
# row is the end-to-end half and does NOT fail on the broken emission, because
# `p-bareword-value` answers the same string when no sub of that name exists.
# It is here to pin that the class slot still blesses and ties for real.
test_cl('a qualified bareword in the CLASS slot of bless/tie is the class',
    qq{package My::Thing;\nsub TIESCALAR { bless {}, shift }\nsub FETCH { "F" }\n}
  . qq{package main;\nmy \$r = {};\nbless \$r, My::Thing;\n}
  . qq{my \$s;\ntie \$s, My::Thing;\nprint ref(\$r), "|", ref(tied \$s), "|\$s\\n";},
    "My::Thing|My::Thing|F\n");

# s508a (#2664): the SOLE argument of a parenthesised sub or method call is
# perl's TEXT when no sub of that name is callable there (no strict subs) --
# with an AUTOLOAD present too, which perl does not consult for a bareword --
# and a registered filehandle name in a user call's argument list is its TEXT,
# not a handle.  INVERSE: main fee16466 called AUTOLOAD for `n` / `zz` and
# loaded the bare CL symbol STDERR (unbound variable).
test_cl('the sole argument of a sub/method call is the string when nothing is callable',
    qq{sub foo { "[" . join(",", \@_) . "]" }\n}
  . qq{sub AUTOLOAD { our \$AUTOLOAD; return if \$AUTOLOAD =~ /DESTROY/; "AL" }\n}
  . qq{my \$o = bless {}, "C"; sub C::m { "m\$_[1]" }\n}
  . qq{print foo(n), foo(STDERR), foo(STDOUT, 1), foo(Some::Class), \$o->m(zz), "\\n";},
    "[n][STDERR][STDOUT,1][Some::Class]mzz\n");

# The two readings that must NOT move: a sub declared BELOW is the string
# without parens and a call with them; an IMPORTED name (File::Spec::Functions'
# curdir) is still CALLED.
test_cl('a sub declared below: string without parens, call with them',
    qq{sub foo { "[" . join(",", \@_) . "]" }\nprint foo(later), foo(later()), "\\n";\nsub later { "L" }},
    "[later][L]\n");
test_cl('an imported name as the sole argument is still a call',
    qq{use File::Spec::Functions;\nsub foo { "[\@_]" }\nprint foo(curdir), "\\n";},
    "[.]\n");

# s510 (s508a review of its own companion run): a BUILTIN that is in no
# parameter table -- `pipe(R, W)` -- is not a "sub call", so its bareword
# operands stay HANDLES; the first #2664 cut turned `W` into the string "W"
# and io/pipe.t / op/fork.t lost their pipe (perl: "ok").  INVERSE: the
# unfixed s508a tree prints "no handle" (the write end went to a handle
# named by the string; a read would block).
test_cl('a bareword operand of pipe() is a handle, not the sole-argument string',
    qq{pipe(RDR, WTR) or die \$!;\nif (!defined fileno(WTR)) { print "no handle\\n"; exit }\n}
  . qq{print WTR "S\\n"; close WTR;\n}
  . qq{chomp(my \$s = <RDR>); print \$s eq "S" ? "ok\\n" : "bad [\$s]\\n";},
    "ok\n");

# ── #5463 (+ #246): a lone bareword as an ARRAY subscript ────────────────────
# perl autoquotes a HASH subscript only; in an ARRAY subscript the word is an
# expression, read by #266's classifier like a bare word anywhere else: a
# BUILTIN is called (on $_ where it defaults), a sub declared above is called,
# one declared below is the string (index 0), and a name nothing here can place
# asks the image (a sub that exists at run time -- the enclosing program's,
# inside eval text -- is called, else the string).  PCL quoted every builtin,
# so `$a[length]` read and wrote $a[0].  Expectations probed vs perl 5.40.3
# (scratch/s543aa/probes/m1); INVERSE: every row below fails on 9b762281
# except the last, the breaking shapes (the hash side stays the string).
test_cl('a builtin as an array subscript is called, on $_ where it defaults',
    qq{my \@b = (10, 11, 12, 13, 14); \$_ = "abc";\n}
  . qq{my \$v = \$b[length]; \$b[length] .= "x"; \$_ = 1; \$b[abs] = 77;\n}
  . qq{my \$r = \\\@b; \$_ = "ab"; print "\$v \@b \$r->[length] \$\$r[-length]\\n";},
    "13 10 77 12 13x 14 12 13x\n");
test_cl('shift and pop as array subscripts in a sub read @_',
    qq{my \@a; sub f { \$a[shift] = pop } f(2, "x");\n}
  . qq{sub g { my \@r = (5, 6, 7, 8); \$r[pop] } print scalar(\@a), " \$a[2] ", g(9, 1), "\\n";},
    "3 x 6\n");
test_cl('inside eval text a lowercase sub subscript is called, an unknown one is the string',
    qq{use constant P_FOUR => 4; sub two_idx { 2 }\n}
  . qq{my \$self = { PROPS => [] }; our \@a; our \@g = (5, 6, 7, 8);\n}
  . qq{eval q{ \$a[two_idx] = "lc"; \$self->{PROPS}->[P_FOUR] = "uc"; 1 } or print "died \$\@";\n}
  . qq{print "a2=", \$a[2] // "u", " a0=", \$a[0] // "u", " p4=", \$self->{PROPS}[4] // "u", "\\n";\n}
  . qq{\$_ = "abc"; print eval(q{ "\$g[length] " . \$g[nosuch_here] }), "\\n";},
    "a2=lc a0=u p4=uc\n8 5\n");
test_cl('an interpolated array subscript bareword: builtin, unknown, declared below',
    qq{my \@b = (10, 11, 12, 13); \$_ = "abc";\n}
  . qq{print "[\$b[length]] [\$b[nosuch]] [\$b[later]]\\n";\nsub later { 2 }\nprint "[\$b[later]]\\n";},
    "[13] [10] [10]\n[12]\n");
test_cl('a hash subscript bareword stays the string; an unknown array one is index 0',
    qq{my %h = (length => "L", shift => "S"); my \@a = (5, 6, 7); \$_ = "abcd";\n}
  . qq{print "\$h{length} \$h{shift} ", \$h{length}, \$h{shift}, " ", \$a[nosuch], " ", \$a[-nosuch], "\\n";},
    "L S LS 5 5\n");

# ── #1594: a lone unknown bareword in a BARE paren list ──────────────────────
# A paren list nothing takes as its argument list reads a bareword element as
# a TERM, exactly as a user call's argument list does (the #2664 arm, now
# asked of the bare list too): under `no strict subs` an unplaceable name is
# perl's string -- the image answers (a sub that exists is still called).
# PCL called the word and died "Undefined subroutine" (`(Word)[0]`,
# `our @ISA = (Exporter)`, `for my $x (Word)`).  The two-element list was
# already right (the separator branch).  Probed vs perl 5.40.3
# (scratch/s543aa/probes/m3); INVERSE: rows 58-60 fail on 9b762281.  Row 60 is
# the breaking shapes (each answers the same on both sides) plus one mover:
# a package with an AUTOLOAD -- perl, compiling `(nosub)`, knows no sub nosub
# and reads the string; 9b762281 called it, so AUTOLOAD answered "AL".
test_cl('a lone bareword in a bare paren list is the string: slice, assignment, @ISA',
    qq{print "", (Red)[0], " ", (Fizz, Buzz)[1], "\\n"; my \@l = (Green); my \@m = (Green, Blue);\n}
  . qq{package Foo; our \@ISA = (Exporter); package main; print "\@l | \@m | \@Foo::ISA\\n";},
    "Red Buzz\nGreen | Green Blue | Exporter\n");
test_cl('a lone bareword as return list, code-ref argument and foreach list is the string',
    qq{sub r { return (Qux) } my \$c = sub { "<\@_>" };\n}
  . qq{print r(), " ", \$c->(Arg), " ", -(Neg), "\\n"; for my \$x (Elem) { print "\$x\\n" } print "\$_\\n" for (Elm);},
    "Qux <Arg> -Neg\nElem\nElm\n");
test_cl('a bare paren list still calls a declared, imported, constant or builtin name',
    qq{use File::Spec::Functions; use constant K => 7;\n}
  . qq{sub foo { "F" } my \@a = (foo); my \@b = (later); sub later { "L" } my \@c = (later);\n}
  . qq{package P; our \$AUTOLOAD; sub AUTOLOAD { "AL" } our \@d = (nosub); package main;\n}
  . qq{my \@t = (time); print "\@a \@b \@c ", (curdir), " ", (K), " \@P::d ", scalar(\@t), "\\n";},
    "F later L . 7 nosub 1\n");

# ── s545b (#5881): `+WORD` under STRICT SUBS is a CALL ─────────────────────────
# perl refuses a bareword after `+ ! ~ \ not` under strict subs unless a sub of
# that name exists (only `-WORD` is its own string), so in a program that
# compiles it is a call.  A sub an import installs through a glob is invisible
# to this compiler (Test2::Util::HashBase's `_IS_CANON', read as
# `$self->{+_IS_CANON}'), and a name that is not ALL-CAPS-shaped read as the
# STRING -- Test2::API::Context's release() then croaked on every context.  The
# image is asked now (p-bareword-value).  Probed 5.40.3; INVERSE: on b71c3dcd
# rows 61 and 62 fail (`+_FOO` read the key "_FOO").  Row 62 holds the
# breaking shapes beside one more `+_FOO` read: `-WORD` stays the string, a
# literal `{_FOO}` key stays the key, and `+WORD` under `no strict` with no
# sub stays perl's string.
test_cl('+WORD under strict subs calls a glob-installed sub: _FOO, lowercase, exists',
    qq{use strict;\nBEGIN { no strict 'refs'; *{"main::_FOO"} = sub () { 'foo' }; *{"main::low"} = sub () { 'baz' } }\n}
  . qq{my \$h = { foo => 1, baz => 3 };\n}
  . qq{print \$h->{+_FOO}, " ", \$h->{+low}, " ", (exists \$h->{+_FOO} ? "e" : "ne"), "\\n";},
    "1 3 e\n");
test_cl('+WORD under strict subs: -WORD, a literal key and no-strict +WORD stay strings',
    qq{use strict;\nBEGIN { no strict 'refs'; *{"main::_FOO"} = sub () { 'foo' } }\n}
  . qq{my %h = (foo => 1, '-bar' => 4, _FOO => 9);\n}
  . qq{print \$h{+_FOO}, \$h{-bar}, \$h{_FOO}, "\\n";\n}
  . qq{{ no strict; my %g = (nosub => 5); print \$g{+nosub}, "\\n"; }},
    "149\n5\n");

# ── s550a (#6148, #406): a `no` word that would become a CALL asks the IMAGE ──
# Under `no strict subs` perl reads a bareword that names no sub known at that
# point as its own string.  Two guesses kept such a word a CALL that died
# "Undefined subroutine": an ALL-CAPS word (`use Class::Constant ZERO, ONE;`,
# `my @x = (FOO, BAR)`) and a word with no operator before it (`use Class::Role
# Pronk;`, `my $y = Foo;`, #406's `class Foo;`).  The image is asked now
# (p-bareword-value: the sub when one exists, else the string).  Probed 5.40.3;
# INVERSE: on 61cc4dae row 63 dies "Undefined subroutine &main::ZERO".  Row 64
# holds the shapes the change could break and passes on the base too: a
# constant / sub declared above and a builtin name in a `use` list are CALLED;
# a glob-installed sub read through the image keeps its call's context; label
# slots (`goto AGAIN`, `next OUT`) stay labels; ALL-CAPS handles of `pipe` /
# `opendir` / an eval's `-e NOPE_FH` stay handles.
test_cl('a no-strict bareword in a use list, a bare list, an assignment, a call argument is its string',
    qq{BEGIN { package Cc; sub import { shift; print "import: \@_\\n" } \$INC{"Cc.pm"} = 1 }\n}
  . qq{use Cc ZERO, ONE;\npackage Spoole { use Cc Pronk; }\n}
  . qq{my \@x = (FOO, BAR); my \$y = Foo; my \@z = (1, BAZ);\n}
  . qq{sub class { "class(\@_)" } my \$c = class Qux;\nprint "\@x \$y \@z \$c\\n";},
    "import: ZERO ONE\nimport: Pronk\nFOO BAR Foo 1 BAZ class(Qux)\n");
test_cl('the image keeps calls, contexts, labels and handles',
    qq{BEGIN { package Cc; sub import { shift; print "import: \@_\\n" } \$INC{"Cc.pm"} = 1 }\n}
  . qq{use constant K => 7; sub ABOVE { "above" }\nuse Cc K, ABOVE, time > 0 ? "t" : "f";\n}
  . qq{BEGIN { my \$n = "GLOBBED"; *{"main::\$n"} = sub { wantarray ? "list" : "scalar" } }\n}
  . qq{my \$s = GLOBBED; my \@l = (GLOBBED); print "\$s \@l\\n";\n}
  . qq{my \$n = 0; AGAIN: \$n++; goto AGAIN if \$n < 3;\n}
  . qq{OUT: for my \$i (1 .. 3) { for my \$j (1 .. 3) { next OUT if \$j == 2; last OUT if \$i == 3 } }\n}
  . qq{pipe(RD, WR) or die; print WR "piped\\n"; close WR; my \$p = <RD>; close RD;\n}
  . qq{opendir(DH, ".") or die; my \@e = readdir(DH); closedir(DH);\n}
  . qq{print "n=\$n \$p", (\@e > 1 ? "dir" : "nodir"), " ", eval q{ (-e NOPE_FH) ? 1 : 0 }, "\\n";},
    "import: 7 above t\nscalar list\nn=3 piped\ndir 0\n");

# ── s552c (#6695): an unplaceable LOWER- / mixed-case bareword in a VALUE position asks the IMAGE too ──
# Under `no strict subs` a sub that an import installs at BEGIN through a glob
# with a computed name (Types::Standard's `Bool`) is invisible to every table
# here; the lone scalar (`my $s = Bool`, #6148) and `(Bool)` alone already asked
# the image, every other value position -- a list element, a hash / anon
# constructor value, a call argument, `return`'s list, a binary operand --
# emitted the STRING (`has x => (isa => Bool)` under a `use Moo` gave Moo
# "Bool").  ONE place: PExpr::_uncalled_word_token, which both value sites of
# handle_subcalls pass.  Probed 5.40.3; INVERSE: on 928daf3d row 65 prints the
# names ("isa Bool Str ...", "a Pair").  Row 66 holds what it could break: a word
# no sub names stays its text (`Nosuch`, `-Nosuch2`, `lc_word`), the left of
# `=>` and a hash subscript are never calls, a sub defined LATER is the string,
# constants stay calls, a label stays a label; its lowercase `pipe(rd, wr)`
# also fails on the base (the handle slots got literal strings and read
# nothing; the image form reaches the handle reader as the strict call form does).
test_cl('a BEGIN-installed sub in a no-strict list element, hash value, call argument, return list, operand is called (#6695)',
    <<'PROG', "isa T<Bool> T<Str> T<Bool> T<Bool> T<Bool> T<Str> T<Bool> T<Str> a 1 2\ncall: T<Bool>|T<Str> ret: T<Bool>|2 op: T<Str>!\n");
BEGIN { for my $n (qw(Bool Str)) { my $v = "T<$n>"; *{"main::$n"} = sub () { $v } } }
BEGIN { my $n = "Pair"; *{"main::$n"} = sub { (1, 2) } }
sub f { join "|", @_ }
my @x = (isa => Bool); my %h = (isa => Bool, is => 'ro'); my $r = { isa => Bool }; my $a = [Bool, Str];
my ($p, $q) = (Bool, Str); push @x, Str; my @l = (a => Pair);
print "@x $h{isa} $r->{isa} @$a $p $q @l\n";
print "call: ", f(Bool, Str), " ret: ", f(sub { return (Bool, 2) }->()), " op: ", Str . "!", "\n";
PROG
test_cl('no-strict words no sub names, fat-comma keys, subscripts, later subs, constants, labels keep their readings (#6695)',
    <<'PROG', "Nosuch|1|-Nosuch2 Bool 5 1|later 1|5|6 p\nn=2 lc_word|Other\n");
BEGIN { my $n = "Bool"; *{"main::$n"} = sub () { "T" } }
sub f { join "|", @_ }
my @a = (Nosuch, 1, -Nosuch2); my %k = (Bool => 1); my %s = (Bool => 5);
my @d = (1, later); sub later { "L" }
use constant K => 5; sub K2 () { 6 }
pipe(rd, wr) or die; syswrite(wr, "p\n"); close(wr); my $got = <rd>; close(rd);
my $n = 0; OUT: for my $i (1, 2) { $n++; next OUT }
print f(@a), " ", join(",", keys %k), " $s{Bool} ", f(@d), " ", f(1, K, K2), " $got";
print "n=$n ", f(lc_word, Other), "\n";
PROG
# Row 67 (s552c, the gate's transpile-test-01b row 91): the image answers when
# the word RUNS, perl answered when it was COMPILED -- a glob the unit itself
# assigns at RUN time (`*rt = \&real2;` / `*{"main::zz"} = …` / `*{"${pkg}::yy"} = …` outside every
# BEGIN block and sub body) stays the string in every value position
# (Parser::run_time_glob_names), while an install made by a sub that a BEGIN
# calls, and an eval text compiled after the assignment, still call it.
# Probed 5.40.3; INVERSE: on 928daf3d the eval text and the BEGIN-time install
# print "rte" and "sss".
test_cl('a glob the unit assigns at run time keeps the string; BEGIN-time and eval-time readers call (#6695)',
    <<'PROG', "rt!\n1 rt rt Qe\nQs zzz yyy\n");
sub real2 { "Q" }
sub show { print rt . "!", "\n" }
*rt = \&real2;
my @l = (1, rt); my %h = (k => rt);
show();
print "@l $h{k} ", eval 'rt . "e"', "\n";
sub init { *ss = \&real2 }
BEGIN { init() }
*{"main::zz"} = \&real2; my $pkg = "main"; *{"${pkg}::yy"} = \&real2;
print ss . "s ", zz . "z ", yy . "y\n";
PROG
# Rows 68-70 (s553e, #6621 #6623): THE BAREWORD RULE READS SOURCE POSITION
# UNDER `use strict` TOO.  strict is LEXICAL: a word above the statement (or
# outside its block) is read without it -- a `use strict` further down made
# `@ISA = (Exporter);` a call -- and a sub declared only BELOW an invocant is no
# sub there (Module::Metadata's `version->new`): the class.  Probed 5.40.3;
# INVERSE: 620b4bb9 fails all three (68 and 69 "Undefined subroutine", 70 dies
# in the sub).
test_cl('a `use strict` further down the file leaves the barewords above it strings (#6621)',
    <<'PROG', "Exporter\nThing 1 Some::Name\n");
package Foo;
require Exporter;
@ISA = (Exporter);
package main;
my $M = 'Foo::';
*{$M.Object::new} = sub { my $c = shift; return bless {@_}, $c };
my $o = Foo::Object::new('Thing', a => 1);
print "@Foo::ISA\n", ref($o), " ", $o->{a}, " ", Some::Name, "\n";
use strict;
PROG
test_cl('strict subs is on only inside its block, and `use strict "refs"` / "vars" is not it (#6621)',
    <<'PROG', "Bare! t2!x Barex\nEps Zeta! eta 1\nKap\n");
print Bare . "! ";
{ use strict; use constant TWO => "t2"; print TWO . "!x " }
print Bare . "x", "\n";
use strict 'refs';
{ use strict qw(vars); sub f { return Eps } sub g { my @l = (eta, 1); "@l" } print f(), " ", Zeta . "!", " ", g(), "\n" }
use strict;
{ no strict 'subs'; my %h = (a => Kap); print "$h{a}\n" }
PROG
test_cl('under strict an invocant whose sub is declared only below is the class; above, the call (#6623)',
    <<'PROG', "1.54 o:Obj 1.5\n");
use strict; use version;
package Obj; sub new { bless {}, shift } sub who { "o:" . ref $_[0] }
package main;
sub parse { return "" . version->new("1.54") }
print parse(), " ";
sub version { return Obj->new }
print version->who, " ", version::->new("1.5"), "\n";
PROG
# Row 71 (s553e, the next line of #6621's YAML::Mo): a glob named by a bareword
# joined on with `.` -- `*{$M.import} = sub ...` -- assigns `import` at run
# time, so the SECOND such statement's word is still its text, not a call of
# the sub the first one made (Parser::_glob_block_tail_name).  Probed 5.40.3;
# INVERSE: 620b4bb9 calls the first sub there ("one" printed, `two` never set).
test_cl('*{$M.NAME} = sub: the joined bareword names a glob assigned at run time and stays a string (#6621)',
    <<'PROG', "two a | one a\n");
package YM; my $M = __PACKAGE__ . '::';
*{$M.greet} = sub { print "one @_\n" };
my $i = \&greet;
{ no warnings; *{$M.greet} = sub { print "two @_ | "; goto &$i } }
package main; YM::greet("a");
PROG
# Rows 72-73 (s553h): the invocant's class-or-call question is asked with the
# QUALIFIED name split into package and sub, by position, as the single-segment
# spelling always was (#7014; before it a qualified name went to the load-time
# snapshot, which already holds the hoisted sub: "Foo-n").  #7000 (a sub named
# like the class's LAST part) was right already since #6707: pinned.
# Probed 5.40.3.
test_cl('X::Late->m above a qualified sub X::Late is the class; below it, the call (#7014)',
    <<'PROG', "XLate-n Foo-n XLate-n\n");
use strict;
print X::Late->n, " ";
sub X::Late { "Foo" }
print X::Late->n, " ", X::Late::->n, "\n";
{ package X::Late; sub n { "XLate-n" } }
{ package Foo; sub n { "Foo-n" } }
PROG
test_cl('A::B->m with a sub named like the last part of the class is the class (#7000)',
    <<'PROG', "Pw::Un cls:Pw::Un 5\n");
use strict;
{ package Pw::Un; sub new { bless {}, shift } sub nm { "cls:$_[0]" } }
print ref(Pw::Un->new), " ";
sub Un { 5 }
print Pw::Un->nm, " ", Un, "\n";
PROG

# #7428 (with #381 #1479): `NAME CLASS LIST` where NAME is a sub HERE and CLASS
# a package perl knows here that is no sub is CLASS->NAME(LIST) (toke.c
# S_intuit_method).  The class name was called as a sub, or (no list) handed to
# NAME as a string.
test_cl('METHOD CLASS LIST is the method call though the file has a sub METHOD (#7428)',
    <<'PROG', "IW::M(a) IW::M(b) IW::M(c d) IW::M(1 2) IW::M()\nK(open close) K(z)t\nK(4 5) K(1) K(2)\n");
use strict;
package IW::M; sub Pre { my $c = shift; "$c(@_)" }
print join(" ", (Pre IW::M 'a'), (Pre IW::M ('b')), (Pre IW::M qw(c d)), (Pre IW::M 1, 2), (Pre IW::M)), "\n";
package K; sub PRELOAD { my $c = shift; "$c(@_)" }
my $r = PRELOAD K qw(open close); print "$r "; $r = PRELOAD K ('z') . "t"; print "$r\n";
sub t { return PRELOAD K 4, 5 } print t(), " ", join(" ", map { PRELOAD K $_ } 1, 2), "\n";
PROG
test_cl('METHOD CLASS from another package, a lower-case class, a class made by sub F::h (#381 #1479)',
    <<'PROG', "kn(Kn 1) kn(Kn) 7\nlc(peen 1)\nF::h(F)\n");
{ package Kn; sub show { "kn(@_)" } } { package peen; sub pling { "lc(@_)" } }
sub show { "main(@_)" } sub F::h { "F::h(@_)" } sub h { "main::h(@_)" }
print join(" ", (show Kn 1), show Kn, 7), "\n";
print pling peen 1; print "\n"; print h F; print "\n";
PROG
test_cl('... and what stays the call: an unknown name, a sub, `=>`, a string, a `*` prototype, parentheses',
    <<'PROG', "main(Unk) main(KSUB()) main(KSUB(2)) main(Kn 1)\nmain(Kn 2) star(Kn) is(1 Q) x\n");
{ package Kn; sub show { "kn(@_)" } sub star { "no" } sub m1 { 1 } }
{ package Ks; sub show { "ks(@_)" } } sub Ks { "KSUB(@_)" }
sub show { "main(@_)" } sub star (*) { "star(@_)" } sub is { "is(@_)" }
print join(" ", show(Unk), show(Ks), (show Ks (2)), (show Kn => 1)), "\n";
print join(" ", show('Kn', 2), (star Kn), is(Kn->m1, 'Q')), " x\n";
PROG

# #7431: a lone word behind a unary minus is the string "-word" under strict
# too, also where the minus is a token of its own -- after the VERSION of a
# `use` line PPI lexes `-base` so, and the word before a comma was a call.
test_cl('use MODULE VERSION -word, LIST under strict: the words are strings (#7431)',
    <<'PROG', "M(-base|-declare|A|B)\nM(-a|x|-Foo::Bar)\nM(-a|1|-ALL)\nno(-a|c)\nM(-a)\nM(-base|c)\n");
use strict;
BEGIN { package M; $INC{'M.pm'} = 1; our $VERSION = 2;
        sub import { shift; print "M(", join("|", @_), ")\n" }
        sub unimport { shift; print "no(", join("|", @_), ")\n" } }
use M 0.008 -base, -declare => qw(A B);
use M v1.0.0 -a, "x", -Foo::Bar;
use M 1.0 -a => 1, -ALL;
no M 1.0 -a, "c";
use M 1.0 -a;
use M -base, "c";
PROG
test_cl('- word before a comma: the string, but a sub known here, or installed through a glob, is called (#7431)',
    <<'PROG', "-base|1|-ALL|2|-x\n-7|-5|-6|3\n");
use strict;
BEGIN { no strict 'refs'; my $n = "dyn"; *{"main::$n"} = sub { 5 }; *{"main::DYN"} = sub () { 6 } }
sub kn { 7 }
print join("|", - base, 1, - ALL, 2, - x), "\n";
print join("|", - kn, - dyn, - DYN, 3), "\n";
PROG
test_cl('import CLASS::NAME(LIST), a class that only the run time loads (#7410)',
    <<'PROG', "imp(0) imp(1 2) imp(3) \n");
use strict;
eval q{package Zz::Yy; sub import { my $c = shift; print "imp(", ("@_" || 0), ") " } 1} or die;
import Zz::Yy(); import Zz::Yy(1, 2); import Zz::Yy 3; print "\n";
PROG
test_cl('a builtin\'s and print\'s handle slot CALL a sub known there (#7073 #640 #1291 #5400)',
    <<'PROG', "main::STDOUT|2|1|closed|99|0\n");
sub HN { "STDERR" } my $o = select(HN); select($o); print "$o|", fileno(HN), "|";
open(YY, "<", $0); use constant C1 => "YY"; my $l = <YY>; print tell(C1) > 0 ? 1 : 0, "|"; close(C1);
print defined fileno(YY) ? "open" : "closed", "|";
sub G { 99 } open(G, "<", $0); print G "x"; print "|"; $l = <G>; print defined $l ? 1 : 0, "\n";
PROG
test_cl('print T + 1, print Z LIST, bless\'s class word, sort\'s word, a METHOD called open, require(WORD) (#6500 #2015 #8537 #2782)',
    <<'PROG', "t(1 \n)|85|85|Foo|k1,3,k3,1\nzz,yy|b\n");
sub T { "t(@_)" } print T + 1, "\n"; print "|"; sub ZZ ($) { $_[0] * 2 } print ZZ 4, 5; print "|";
BEGIN { *Z = sub ($) { $_[0] * 2 } } print Z 4, 5; print "|";
sub Kl { "Foo" } print ref(bless [], Kl), "|";
sub k { $b cmp $a } my @l = (3, 1); print join(",", sort k), join(",", sort(k, @l)), join(",", sort k @l), "\n";
package C; sub open { shift; join ",", @_ } package main; my $c = bless {}, "C"; print $c->open(zz, yy), "|";
require(File::Basename); print File::Basename::basename("/a/b"), "\n";
PROG
test_cl('a symbolic NAME->@*, defined NAME, a handle word as a value, SUB HANDLE, a class word a sub of ITSELF is running, another package\'s sub (#1436 #398 #530 #7264 #5124)',
    <<'PROG', "7 8 9 8 3|1|FxF|method|inst of A::None\nQQ\n");
no strict 'refs'; our @foo = (7, 8, 9); print join(" ", foo->@*), " ", foo->[1], " ", scalar(foo->@*), "|";
print defined NOPE ? 1 : 0, "|"; open(F, "<", $0); my $s = F; print $s, "x" . F, "|";
sub lst { "lst(@_)" } print eval { my $r = lst F; 1 } ? "sub" : "method", "|";
package A; sub None { A::None->inst } package A::None; sub inst { "inst of $_[0]" } package main; print A->None, "\n";
package Bar; sub QQ { "barsub" } package main; my $v = QQ; print "$v\n";
PROG
test_cl(q{open / close of a handle a VALUE names; `goto &each' is the user's sub (#8604 #7443)},
    <<'PROG', "11|111|mine 1 2\n");
open("SN", "<", $0) or print "no"; my $l = <SN>; print defined $l ? 1 : 0, close("SN") ? 1 : 0, "|";
sub G { 99 } open(G, "<", $0); print defined fileno(G) ? 1 : 0, defined fileno("99") ? 1 : 0, close(G) ? 1 : 0, "|";
package H; sub each { "mine @_" } sub f { goto &each } package main; print H::f(1, 2), "\n";
PROG
# #5701 (s556j): a word alone after print / printf / say, with or without
# parentheses, is the HANDLE unless a sub of that name exists -- never its own
# text.  Probed 5.40.3.  INVERSE: both rows fail on 2609b018d.
test_cl('print WORD / print(WORD) of a word nothing knows prints $_ to the unopened handle WORD (#5701)',
    <<'PROG', "||||||fail|topic|\n");
$_ = "topic"; print(NOSUCH); print "|"; print(nosuch); print "|"; print Hello; print "|"; printf(NOSUCH); print "|";
printf Hello; print "|"; print(Foo::Bar); print "|"; print "fail" if !print(NOSUCH); print "|";
open(OUT, ">&", \*STDOUT); select((select(OUT), $| = 1)[0]); $| = 1; print(OUT); print "|\n";
PROG
test_cl('print(CONST) / print CONST of a constant installed out of the compiler\'s sight prints its value (#5701)',
    <<'PROG', "val|val|val|hi\n");
BEGIN { no strict 'refs'; my $n = "VAL"; *{"main::$n"} = sub () { "val" }; $n = "Greet"; *{"main::$n"} = sub { "hi" } }
$_ = "topic"; print(VAL); print "|"; print VAL; print "|"; printf(VAL); print "|"; print Greet; print "\n";
PROG

# s557w (the rows leg): #495's two halves, #5814, and the class words of #6628 / #6629.
test_cl('a bareword operand of a prototyped user sub is its text; `close G ? :\'; an operator in the handle slot of pipe / select (#495 #5814)',
    <<'PROG', "fh(FOO) fh(FOO) one(BAR) one(BAR) one(Foo::BAR) a|1|main::STDOUT\n");
sub fh (*) { "fh(@_)" } sub one ($) { "one(@_)" }
print fh FOO; print " ", fh(FOO), " "; print one BAR; print " ", one(BAR), " ", one(Foo::BAR), " ";
open(G, "<", $0); print close G ? "a" : "b"; print "|"; print pipe(PR, PW . "Z"), "|", select(STDOUT || 9), "\n";
PROG
test_cl('NAME->method where the package imported a sub NAME, or another package being loaded defines one, is the class (#6628 #6629)',
    <<'PROG', "plug via Alg::Check check\nTgt\n");
BEGIN { package Alg::Check; sub Check { 'check' } sub plug { "plug via $_[0]" } *main::Check = \&Check; }
print Alg::Check->plug, " ", Check(), "\n";
package Tgt; sub name { $_[0] } package Setup; sub go { Tgt->name } package Mine; sub Tgt { 'Mine' } sub name { 'bad' } print Setup::go(), "\n";
PROG
