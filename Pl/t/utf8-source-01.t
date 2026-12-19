#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Regression: `use utf8` must decode the *source* as UTF-8, so multi-byte
# sequences in string literals and identifiers are single CHARACTERS (length /
# substr / index / regex see chars, not bytes).  Without the pragma, high bytes
# stay Latin-1 (byte semantics), matching Perl.
#
# This file is written with raw UTF-8 bytes on purpose (é = 0xC3 0xA9, etc.).

use v5.30;
use strict;
use warnings;
use utf8;                       # so the literals below are UTF-8 in THIS file too

use Test::More;
use File::Temp qw(tempfile);
use Encode qw(encode_utf8 decode_utf8);

use lib ".";
use Pl::Parser2;
use FindBin;
use lib "$FindBin::Bin";
use PCLCore;

# The sbcl command line comes from the ONE builder every runner shares
# (tools/lib/PCLSbcl.pm via PCLCore::sbcl_prefix, task #344): the saved core
# with the runtime already compiled in, and the 512 MB control stack.  This
# file used to spell `sbcl --noinform --non-interactive --load
# cl/pcl-runtime.lisp` itself, which recompiles the whole runtime on EVERY row
# -- 2.89 CPU-s a row against 0.007 s from the core (measured s473u, #1544) --
# and ran on the default 2 MB stack, which is exactly the drift #344 exists to
# stop.
my @sbcl_rt = PCLCore::sbcl_prefix("$FindBin::Bin/../../cl/pcl-runtime.lisp");

sub run_bytes {
    # CODE is a *byte* string (as PCL reads a source file); transpile + run.
    my $code = shift;
        my $cl_code = Pl::Parser2->parse_code($code);
    my ($fh, $filename) = tempfile(SUFFIX => '.lisp');
    binmode($fh, ':encoding(utf-8)');   # pl2cl binmodes its output to utf8 too
    print $fh $cl_code;
    close $fh;
    my $output = `sbcl @sbcl_rt --load "$filename" 2>&1`;
    unlink $filename;
    $output =~ s/^;.*\n//gm;
    $output =~ s/PCL Runtime loaded\n?//g;
    $output =~ s/^\s*\n//gm;
    $output =~ s/^\s+//;
    # sbcl output is UTF-8 bytes; decode so it compares against this file's
    # `use utf8` character literals.
    return decode_utf8($output);
}

sub run_bytes_raw {
    # Like run_bytes, but hands back the OCTETS the program wrote.
    #
    # Needed since task #1115: a PCL program's STDOUT is a BYTE handle, exactly
    # as perl's is, so a printed character BELOW 256 arrives as ONE octet and
    # `decode_utf8` on it is not merely unnecessary but wrong (0xE9 alone is not
    # valid UTF-8).  Only the rows whose output is such a character use this;
    # everything above U+00FF still comes out UTF-8 (perl upgrades the whole
    # string and warns), so those rows keep run_bytes.
    my $out = run_bytes_octets(shift);
    return $out;
}

sub run_bytes_octets {
    my $code = shift;
    my $cl_code = Pl::Parser2->parse_code($code);
    my ($fh, $filename) = tempfile(SUFFIX => '.lisp');
    binmode($fh, ':encoding(utf-8)');
    print $fh $cl_code;
    close $fh;
    my $output = `sbcl @sbcl_rt --load "$filename" 2>&1`;
    unlink $filename;
    $output =~ s/^;.*\n//gm;
    $output =~ s/PCL Runtime loaded\n?//g;
    $output =~ s/^\s*\n//gm;
    $output =~ s/^\s+//;
    return $output;
}

sub transpile_bytes { return Pl::Parser2->parse_code($_[0]) }

sub run_file_bytes {
    # Same as run_bytes but through the REAL driver.  Pl::Parser2->parse_code
    # omits the `(p-defpackage :main)` pl2cl emits, so a program that opens a
    # non-main `package` and later switches back dies "package MAIN does not
    # exist" under the parse_code harness (docs/DECIDED.md) — a multi-package
    # row has to go through pl2cl/runpcl.
    my ($fh, $plfile) = tempfile(SUFFIX => '.pl');
    binmode($fh);
    print $fh $_[0];
    close $fh;
    my $out = `./runpcl "$plfile" 2>&1`;
    unlink $plfile;
    return decode_utf8($out);
}

plan tests => 63;

# café = 4 chars under use utf8 (é is one char), 5 bytes without it.
is(run_bytes(encode_utf8('use utf8; my $s = "café"; print length($s), "\n";')),
   "4\n", 'use utf8: length("café") == 4 (chars)');

is(run_bytes(encode_utf8('my $s = "café"; print length($s), "\n";')),
   "5\n", 'no use utf8: length("café") == 5 (bytes)');

# substr on a decoded string indexes by character.  The ASSERTION is on the
# OCTETS, and that is perl's answer, not a weakening: probed 5.40.3, `use utf8;
# print substr("héllo",1,1)` writes the single octet 0xE9 — the string is
# UTF8-flagged but every character fits in a byte, so perl downgrades it for a
# handle with no :utf8 layer (task #1115; before it, PCL wrote 0xC3 0xA9 and
# this row's decode_utf8 hid the divergence).  A BYTE-indexed substr would have
# written 0xC3, so the row still tests exactly what it says it does.
is(run_bytes_raw(encode_utf8('use utf8; my $s = "héllo"; print substr($s,1,1), "\n";')),
   "\xe9\n", 'use utf8: substr indexes by character (one octet, as perl writes it)');

# UTF-8 identifiers parse and round-trip under use utf8.
is(run_bytes(encode_utf8("use utf8;\nmy \$café = 42;\nprint \$café, \"\\n\";")),
   "42\n", 'use utf8: UTF-8 identifier');

# index() is character-based under use utf8.
is(run_bytes(encode_utf8('use utf8; my $s = "axé"; print index($s,"é"), "\n";')),
   "2\n", 'use utf8: index() is character-based');

# ---------------------------------------------------------------------------
# Task #1736: the INDIRECT-OBJECT invocant slot.  perl reads `nèw Àlìcè` as
# `Àlìcè->nèw` — its own heuristic never consults case — and PCL narrows that
# to "the invocant looks like a class name", which was spelled /^[A-Z]/, i.e.
# ASCII only.  So the ASCII twin `new Alice` worked and every non-ASCII class
# name became `nèw(Àlìcè())`, an undefined-subroutine death that took the whole
# top-level form (t/uni/universal.t's abort, 60 fail rows + 10 never produced).
# The shape is now Pl::Environment::class_bareword_shape (a NOT-LOWERCASE
# initial letter), the third member of the all_caps_shape / fh_bareword_shape
# family; on an ASCII name \p{Lu} IS [A-Z], so every ASCII answer is unchanged
# by construction (corpus-diff IDENTICAL over 111, emission A/B 571 files
# 2 DIFF = exactly the two files these rows are taken from).
#
# All four answers below are perl 5.40.3's, probed.  Rows 3 and 4 are the
# NEGATIVES the widening must not swallow: a lowercase non-ASCII bareword stays
# an ordinary function call, and an ALL-CAPS-shaped non-ASCII invocant is
# admitted only because `package ÀÉÎ` declared it (all_caps_shape's own rule
# still applies on top).
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\n"
   . "package Àlìcè;\nsub nèw { bless {}, shift }\nsub nàme { \"alice\" }\n"
   . "package ÀÉÎ;\nsub nèw { bless {}, shift }\n"
   . "package main;\n"
   . "sub ärg { \"arg(\@_)\" }\nsub cäll { \"call(\@_)\" }\n"
   . "my \$a = nèw Àlìcè;\nprint \"1:\", ref(\$a), \"/\", \$a->nàme, \"\\n\";\n"
   . "my \$c = nèw ÀÉÎ;\nprint \"2:\", ref(\$c), \"\\n\";\n"
   . "print \"3:\", cäll(ärg(7)), \"\\n\";\n"
   . "my \$d = nèw Àlìcè(1,2);\nprint \"4:\", ref(\$d), \"\\n\";\n")),
   "1:Àlìcè/alice\n2:ÀÉÎ\n3:call(arg(7))\n4:Àlìcè\n",
   'indirect object with a non-ASCII class name (#1736)');

# …and the shape is NOT-LOWERCASE, not UPPERCASE: in a CASELESS script there is
# no uppercase to require, and perl reads `ニュー クラス` as `クラス->ニュー`
# exactly as it reads `new Alice` (probed 5.40.3; t/uni/method.t:165 is the live
# site).  Row 3 is the negative that keeps the widening honest — a declared sub
# with a parenthesised argument is still a call.
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\n"
   . "package クラス;\nsub ニュー { bless {}, shift }\n"
   . "package אבג;\nsub חדש { bless {}, shift }\n"
   . "package main;\nsub よぶ { \"yobu(\@_)\" }\n"
   . "print \"1:\", ref(ニュー クラス), \"\\n\";\n"
   . "print \"2:\", ref(חדש אבג), \"\\n\";\n"
   . "print \"3:\", よぶ(\"x\"), \"\\n\";\n"
   . "print \"4:\", ref(クラス->ニュー), \"\\n\";\n")),
   "1:クラス\n2:אבג\n3:yobu(x)\n4:クラス\n",
   'indirect object with a CASELESS class name (#1736)');

# Task #313 (LOAD-TIME CRASH, found by the s392 companion-suite audit): a
# package whose name STARTS with a non-ASCII letter must land in the ORDINARY
# global partition like any other user package.  Pl::GlobalPartition matched a
# segment's first character ASCII-only, so `બʑ::@ISA` was misread as "not
# word-shaped" = EXCEPTION and declared `defvar` — while p-defpackage had
# already made that package's @ISA a symbol-macro cell.  SBCL then refused the
# file outright ("Cannot proclaim a macro variable special").  The nested-block
# shape is required: it is what makes the declaration come out QUALIFIED.
is(run_bytes(encode_utf8(
     "use utf8;\nuse strict; use warnings;\n"
   . "{\n"
   . "    { package Ascii; our \@ISA = ('X'); }\n"
   . "    { package બʑ;    our \@ISA = ('X'); }\n"
   . "}\n"
   . "print \"ok\\n\";\n")),
   "ok\n", 'utf8 package name in a nested block: @ISA is an ordinary cell (#313)');

# Task #1741, #313's sibling on the other axis: a non-ASCII VARIABLE name
# written inside a `{ package X; … }` nested block.  `in-package` is read-time
# and cannot re-home a symbol inside a nested form, so the WRITE has to come
# out QUALIFIED — and `_requalify_region`'s word-shaped name class was
# `[A-Za-z_]\w*`, ASCII only, so it emitted the bare `|$ㄅĽuṞfⳐ|` while every
# READ of the same global came out `압Ƈ::|$ㄅĽuṞfⳐ|`.  A SILENT WRONG: the
# assignment simply went somewhere else.  Measured: 3 of t/uni/package.t's
# rows.  Rows 1-3 cover all three container sigils; row 5 is the negative — a
# `my` inside the same shape is still a LEXICAL, not a package global.
# All five answers are perl 5.40.3's, probed.
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\nno strict;\n"
   . "{\n"
   . "    package ꑭʑ;\n"
   . "    { package 압Ƈ; \$ㄅĽuṞfⳐ = 5; \@ᕘ = (1,2); \%ᑫ = (k => 3); }\n"
   . "    print \"1:\", (defined \$압Ƈ::ㄅĽuṞfⳐ ? \$압Ƈ::ㄅĽuṞfⳐ : 'undef'), \"\\n\";\n"
   . "    print \"2:\", scalar(\@압Ƈ::ᕘ), \"\\n\";\n"
   . "    print \"3:\", (defined \$압Ƈ::ᑫ{k} ? \$압Ƈ::ᑫ{k} : 'undef'), \"\\n\";\n"
   . "    package 압Ƈ;\n"
   . "    print \"4:[\", (defined \$ㄅĽuṞfⳐ ? \$ㄅĽuṞfⳐ : 'undef'), \"]\\n\";\n"
   . "    package main;\n"
   . "    { package Абв; my \$ㄅĽuṞfⳐ = 9; print \"5:\", \$ㄅĽuṞfⳐ, \"/\",\n"
   . "        (defined \$Абв::ㄅĽuṞfⳐ ? 'set' : 'unset'), \"\\n\"; }\n"
   . "}\n")),
   "1:5\n2:2\n3:3\n4:[5]\n5:9/unset\n",
   'a non-ASCII global written in a nested package block requalifies (#1741)');

# Task #410 (21 census drops across uni/gv.t, uni/stash.t, uni/caller.t,
# uni/method.t, uni/readline.t and the two mro utf8 files).  PPI's `$` branch
# tests /[a-z_]/i where its `%`/`@`/`*`/`&` siblings test /[\w:]/, so `$Ｘ`
# alone splits into Cast + Word (docs/ppi-upstream-bugs.md §23).  Merging the
# two tokens back was not enough: the LEXER had already decided what the
# following `{…}`/`[…]` was from the bareword it saw, making `$Ｘ{a}` a BLOCK
# and `$Ｖ[0]` an anonymous-array CONSTRUCTOR — so the statement was dropped.
# The postfix chain after a repaired symbol is re-classed now.
is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "our %\x{ff38}; our \@\x{ff36};\n"
   . "\$\x{ff38}{a} = 1;\n"
   . "\$\x{ff36}[0] = 7;\n"
   . "my %\x{ff44} = (k => { x => [9] });\n"
   . "my \$ref = \\%\x{ff38};\n"
   . "print \$\x{ff38}{a}, \$\x{ff36}[0], \$\x{ff44}{k}{x}[0], \$ref->{a}, \"\\n\";\n")),
   "1791\n", 'non-ASCII scalar name: hash, array and chained subscripts (#410)');

# ---------------------------------------------------------------------------
# Task #418 (widened s421): SBCL's reader NFKC-normalizes a BARE token and then
# applies :invert to its case, so the fullwidth Ｘ (U+FF38) folds to an ASCII X
# and `%Ｘ` / `%X` became ONE symbol — a SILENT WRONG (perl 1256, PCL 2266).
# The rule is now: any emitted symbol whose name carries a non-ASCII character
# is pipe-quoted (Pl::CLForm::cl_sym), and the runtime's %pcl-invert-case is
# the identity on such a name so the two sides of the seam agree.

is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "our %\x{ff38} = (a=>1); our %X = (a=>2);\n"
   . "our \$\x{ff38} = 5;     our \$X = 6;\n"
   . "our \@\x{ff38} = (7);   our \@X = (8);\n"
   . "print \$\x{ff38}{a}, \$X{a}, \$\x{ff38}, \$X, \$\x{ff38}[0], \$X[0], \"\\n\";\n")),
   "125678\n", 'GLOBAL: a fullwidth name and its ASCII twin are distinct (#418)');

is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "my %\x{ff38} = (a=>1); my %X = (a=>2);\n"
   . "my \$\x{ff38} = 5;     my \$X = 6;\n"
   . "my \@\x{ff38} = (7);   my \@X = (8);\n"
   . "print \$\x{ff38}{a}, \$X{a}, \$\x{ff38}, \$X, \$\x{ff38}[0], \$X[0], \"\\n\";\n")),
   "125678\n", 'LEXICAL: the same twins in one scope are distinct lets (#418)');

is(run_bytes(encode_utf8(
     "use utf8;\nsub \x{ff26} {1} sub F {2}\nprint \x{ff26}(), F(), \"\\n\";\n")),
   "12\n", 'SUB NAME: a fullwidth sub name and its ASCII twin are distinct (#418)');

# The package designator and the runtime STRING must name the same package:
# `(p-defpackage :ＦＯＯ)` read as "foo" while `(p-stash "ＦＯＯ")` looked for
# the perl characters, so `exists $ＦＯＯ::{bar}` answered 0 where perl says 1.
is(run_file_bytes(encode_utf8(
     "use utf8;\n"
   . "{ package \x{ff26}\x{ff2f}\x{ff2f}; our \$z = 5; sub bar { 1 } }\n"
   . "print exists \$\x{ff26}\x{ff2f}\x{ff2f}::{bar} ? 1 : 0,\n"
   . "      \$\x{ff26}\x{ff2f}\x{ff2f}::z, \x{ff26}\x{ff2f}\x{ff2f}::bar(), \"\\n\";\n")),
   "151\n", 'PACKAGE: p-defpackage and p-stash agree on a fullwidth name (#418)');

# A LOOP LABEL is a symbol too, and `p-last-dynamic` builds its tag from a
# runtime string — so the fullwidth label must not fold onto its ASCII twin.
is(run_bytes(encode_utf8(
     "use utf8;\nmy \$out = '';\n"
   . "\x{ff2c}\x{ff2f}\x{ff2f}\x{ff30}: for my \$i (1..3) {\n"
   . "  LOOP: for my \$j (1..3) {\n"
   . "    next \x{ff2c}\x{ff2f}\x{ff2f}\x{ff30} if \$j == 2;\n"
   . "    \$out .= \"\$i\$j,\";\n"
   . "  }\n}\nprint \"\$out\\n\";\n")),
   "11,21,31,\n", 'LABEL: a fullwidth label and its ASCII twin are distinct (#418)');

# #422 item 3 (closed s543c; the vendored PPI `pcl` branch fixed the lexer --
# docs/ppi-upstream-bugs.md §23 addendum; verified on 7ea827a6): a non-ASCII
# FOREACH loop variable made PPI's lexer fail the WHOLE document ("Illegal
# state in 'foreach' compound statement"), so the file was lost.
is(run_bytes(encode_utf8(
     "use utf8;\nmy \@o;\n"
   . "for my \$\x{ff29} (1,2) { push \@o, \$\x{ff29} }\n"
   . "foreach my \$\x{ff29} (3) { push \@o, \$\x{ff29} }\n"
   . "my \@a = (5,6); for my \$\x{ff29}(\@a) { push \@o, \$\x{ff29} }\n"
   . "our \$\x{ff2a}; for \$\x{ff2a} (7) { push \@o, \$\x{ff2a} }\n"
   . "print \"\@o\\n\";\n")),
   "1 2 3 5 6 7\n", 'FOREACH: a fullwidth loop variable lexes and iterates (#422 item 3)');

# THE INVERSE GUARD, in emission: an ASCII name must stay BARE.  Under :invert
# a bare `$x` reads as the symbol `$X` while `|$x|` reads as `$x`, so quoting an
# ASCII name would silently rename it — which is why cl_sym is the identity on
# ASCII and why the population-wide acceptance bar for #418 is byte-identical
# emission over every ASCII file.
{
  my $ascii = transpile_bytes("our \$x = 1; our \@y = (1); sub f {1}\n");
  my $wide  = transpile_bytes(encode_utf8(
      "use utf8;\nour \$\x{ff38} = 1; our \@\x{ff39} = (1); sub \x{ff26} {1}\n"));
  like($ascii, qr/\(p-defcell \$x /,  'ASCII scalar stays a BARE token (#418 inverse)');
  unlike($ascii, qr/\|\$x\|/,         'ASCII scalar is never pipe-quoted (#418 inverse)');
  like($wide, qr/\(p-defcell \|\$\x{ff38}\| /, 'non-ASCII scalar is pipe-quoted (#418)');
  like($wide, qr/\(p-sub \|pl-\x{ff26}\|/,     'non-ASCII sub name is pipe-quoted (#418)');
}

# The three sites the #418 rule reached that its first pass did not (s423).
# Each is a place where ONE side of a seam spelled the name and the other did
# not, so the two named different symbols and the program ran on the wrong one.

# (1) THE EVAL PREAMBLE.  pl2cl's build_eval_preamble had its own copy of the
# package-designator rule, so a string eval compiled inside `package <wide>`
# opened the reader's NFKC-folded package while the FILE used the quoted one:
# the eval's free `$z` resolved in a different package and read back undef.
is(run_file_bytes(encode_utf8(
     "use utf8;\n"
   . "package \x{ff26}\x{ff2f}\x{ff2f};\n"
   . "our \$z = 5;\n"
   . "sub f { my \$v = 7; return eval 'q(x) . \$v . \$z' }\n"
   . "package main;\n"
   . "print \x{ff26}\x{ff2f}\x{ff2f}::f(), \"\\n\";\n")),
   "x75\n", 'EVAL PREAMBLE: a string eval resolves globals in the SAME package (#418)');

# (2) A BAREWORD FILEHANDLE.  `print FH`/`<FH>` quoted the name, `open`/`close`
# did not — so the program wrote to one handle and read from another and
# printed NOTHING.  The `is_filehandle` registry is what tells the leaf
# emitter that this bareword is a symbol.
{
  my ($tfh, $tmp) = tempfile(SUFFIX => '.txt');  close $tfh;  unlink $tmp;
  is(run_bytes(encode_utf8(
       "use utf8;\n"
     . "open(\x{ff26}\x{ff28}, '>', '$tmp') or die;\n"
     . "print \x{ff26}\x{ff28} \"ok\\n\";\n"
     . "close(\x{ff26}\x{ff28});\n"
     . "open(\x{ff26}\x{ff28}, '<', '$tmp') or die;\n"
     . "my \$l = <\x{ff26}\x{ff28}>;\n"
     . "close \x{ff26}\x{ff28};\n"
     . "print \$l;\n")),
     "ok\n", 'BAREWORD FH: open/print/readline/close agree on the name (#418)');
  unlink $tmp;
}

# (3) THE ELEMENT SIGIL SWAP.  `$Pkg::A[0]` names the ARRAY @A, and the swap
# that turns `$` into `@` reads the EMITTED token — which for a non-ASCII name
# is `Pkg::|$A|`.  The old two-alternative pattern knew the bare and the
# whole-token quoted spellings but not the QUALIFIED quoted one, so p-aref got
# the SCALAR and died in gethash.
is(run_file_bytes(encode_utf8(
     "use utf8;\n"
   . "our \@\x{ff2c} = (1,2); our %\x{ff2d} = (a=>3);\n"
   . "print \"\$main::\x{ff2c}\[0]|\$main::\x{ff2d}{a}|\$\x{ff2c}\[1]\\n\";\n")),
   "1|3|2\n", 'QUALIFIED ELEMENT: the sigil swap sees through the pipes (#418)');

# The inverse for (2): an ASCII bareword filehandle stays a BARE token on both
# sides.  cl_sym is the identity on ASCII, and the registry lookup that gates
# the leaf emitter must not change that.
{
  my $ascii = transpile_bytes("open(FH, '<', '/dev/null'); my \$l = <FH>; close FH;\n");
  like($ascii,   qr/\(p-open FH /,  'ASCII bareword FH stays bare at open (#418 inverse)');
  unlike($ascii, qr/\|FH\|/,        'ASCII bareword FH is never pipe-quoted (#418 inverse)');
}

# (4) A NON-ASCII bareword HASH KEY inside a dq string autoquotes like its ASCII
# twin (s425 review probe): the interpolation autoquote predicate had an
# ASCII-only head class, so `"$ｈ{ｋ}"` went to the expression path and called
# sub ｋ (undefined-function crash) while `$ｈ{ｋ}` in code was right.
is(run_bytes(encode_utf8('use utf8; my %ｈ = (ｋ => "v", k => "w"); print "$ｈ{ｋ}$ｈ{k}|", $ｈ{ｋ}, "\n";')),
   "vw|v\n", 'INTERPOLATED non-ASCII hash key autoquotes like its ASCII twin (#418 residue)');

# (5) $#NAME — the ArrayIndex emitter built the array token BARE, bypassing the
# #418 spelling (s425 review probe): `$#Ｘ` read back as the NFKC-folded `@X`
# ("unbound") in code and in strings alike; and the same site emitted a
# MULTI-segment package as `Foo::Bar::@x`, which SBCL cannot read (ASCII,
# pre-existing: the whole file died at load).  Both halves now go through
# cl_pkg/cl_sym like every other emitter.
is(run_bytes(encode_utf8('use utf8; our @Ｘ = (1,2,3); print $#Ｘ, " ", $#{Ｘ}, " ", "$#Ｘ $#{Ｘ}\n";')),
   "2 2 2 2\n", '$#NAME with a non-ASCII name, code and string (#418 residue)');
is(run_bytes('package Foo::Bar; our @x=(1,2); package Foo; our @x=(1,2,3); our @z=(1,2,3,4); print $#Foo::Bar::x, " ", $#Foo::x, " ", $#z, " ", $#Foo::z, " ", "$#Foo::Bar::x $#Foo::x $#z $#Foo::z\n";'),
   "1 2 3 3 1 2 3 3\n", '$#Pkg::Seg::name (multi-segment package) is readable; single-segment and bare unchanged (ASCII inverse)');

# Task #422 item 2 (s427): WHITESPACE between a repaired non-ASCII symbol and
# its subscript.  `_reclass_subscripts_after` walked with `next_sibling`, so it
# stopped at the Whitespace token and left `{…}`/`[…]` as the LEXER had built
# them — `print $Ｘ {a}` became a block-form FILEHANDLE spec and `print $Ｖ [1]`
# an anonymous array.  PPI itself steps over whitespace here (the ASCII
# `$h {a}` and `@h {qw(a b)}` dump as Subscripts, PPI 1.291), so the repair
# mirrors it with `snext_sibling`.  The last two statements are the control: a
# `{` that really is a BLOCK must stay one.
is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "my %\x{ff38} = (a => 1, b => 2); my \@\x{ff36} = (5, 6, 7);\n"
   . "print \$\x{ff38} {a}, \$\x{ff36} [1], \"\\n\";\n"
   . "my \@sl = \@\x{ff38} {qw(a b)};\n"
   . "print \"\@sl\\n\";\n"
   . "if (\$\x{ff36} [0]) { print \"blk\\n\" }\n"
   . "my \@ms = map { \$_ } \@\x{ff36};\n"
   . "print scalar(\@ms), \"\\n\";\n")),
   "16\n1 2\nblk\n3\n",
   'a space before the subscript of a repaired non-ASCII symbol (#422.2)');

# Task #435 (s438f): EVERY FRAGMENT RE-PARSE now runs the in-place token
# repairs, via Pl::Parser::fragment_doc.  The document-level repair
# (_merge_unicode_symbols, #410) shipped in s420 and put `$ｉ` — which PPI
# splits into Cast + Word, ppi-upstream-bugs.md §23 — back together for a whole
# FILE; every interpolated subscript, `@{[ … ]}` block and spliced prologue
# built its own PPI::Document and got none of it.  So a non-ASCII name INSIDE
# a re-parsed fragment read as the symbolic reference ${"ｉ"} (undef → index 0,
# a SILENT WRONG) or died calling an undefined sub of that name.
#
# The last two rows are the ASCII inverse: the repairs preserve text exactly
# and are no-ops on ASCII, so the same shapes must be untouched.
is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "our \@\x{ff38} = (1,2,3); our %\x{ff28} = (k => 8); our \$\x{ff36} = 1;\n"
   . "my \$\x{ff49} = 1; my \$\x{ff4b} = 'k';\n"
   . "print \"\$\x{ff38}\[\$\x{ff49}]\", \" \", \"\$\x{ff28}\{\$\x{ff4b}}\", \"\\n\";\n")),
   "2 8\n",
   'a non-ASCII name as the SUBSCRIPT of an interpolated element (#435)');

is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "our \@\x{ff38} = (1,2,3); our \$\x{ff36} = 1;\n"
   . "my \$\x{ff49} = 1;\n"
   . "print \"\$\x{ff38}\[\$\x{ff49}+1]\", \" \", \"\@\{[ \$\x{ff38}\[0] + \$\x{ff36} ]}\", \"\\n\";\n")),
   "3 2\n",
   '... in an expression subscript and inside an embedded block (#435: both used to die)');

is(run_bytes('our @X = (1,2,3); our %H = (k => 8); my $i = 1; my $k = "k";'
           . ' print "$X[$i] $H{$k} $X[$i+1] @{[ $X[0] + 1 ]}\n";'),
   "2 8 3 2\n",
   'the ASCII inverse: identical shapes, untouched by the fragment repairs');

# Task #492 (s443g): the s/// REPLACEMENT side.  Deciding whether a
# replacement interpolates was a PRIVATE `(?<!\\)[\$\@][a-zA-Z_{]` class in
# ExprToCL, ASCII where the rest of the pipeline is Unicode-aware — so with
# `use utf8` in force `s/Ｘ/$ｉ/` answered NO and the replacement went out as
# the LITERAL text `$ｉ`.  Silent wrong, and inconsistent three ways: the
# braced `${ｉ}` spelling was right (the `{` was in the class), the identical
# dq string `"$ｉ"` was right (the rows above), and the PATTERN side was right
# (it already asked Pl::InterpScan).  The replacement text reaches that site
# DECODED — measured, utf8 flag on and ord 65353 — so the class was the whole
# bug; the gate now asks the same one scanner.
is(run_bytes(encode_utf8(
     "use utf8;\n"
   . "my \@\x{ff38} = (10,20,30); my \$\x{ff49} = 1;\n"
   . "my \$u = \"a\x{ff38}b\"; \$u =~ s/\x{ff38}/\$\x{ff49}/;\n"
   . "my \$t = \"a\x{ff38}b\"; \$t =~ s/\x{ff38}/\$\x{ff38}[1]/;\n"
   . "my \$v = \"a\x{ff38}b\"; \$v =~ s/\x{ff38}/\$\{\x{ff49}}/;\n"
   . "my \$w = \"a\x{ff38}b\"; \$w =~ s/\x{ff38}/\@\x{ff38}/;\n"
   . "print \"\$u \$t \$v \$w\\n\";\n")),
   "a1b a20b a1b a10 20 30b\n",
   'a non-ASCII name in an s/// REPLACEMENT interpolates (#492)');

is(run_bytes('my @X = (10,20,30); my $i = 1;'
           . ' my $s = "aXb"; $s =~ s/X/$X[$i]/;'
           . ' my $r = "aXb"; $r =~ s/X/${i}/;'
           . ' my $q = "aXb"; $q =~ s/X/@X/;'
           . ' print "$s $r $q\n";'),
   "a20b a1b a10 20 30b\n",
   'the ASCII inverse: the same three s/// replacement spellings, unchanged');

# s456ag: a non-ASCII bareword FILEHANDLE inside a READLINE that PPI split.
# PPI hands `<Ạ>` over as one Readline token after `=`, and as `< Ạ >` — three
# tokens — after `.=` and in most other term positions (PPI bug §14).
# `Pl::PExpr::_fix_ppi_glob_after_block` rebuilds the token, and ITS name test
# was ASCII-only while the readline/glob decision in `parse` had already been
# made Unicode-aware, so the SAME handle compiled at one site and DROPPED the
# whole statement at the other (perl's own t/uni/readline.t, two census drops).
# Both sites now ask `_readline_bareword_name_p` / `_readline_scalar_name_p`.
# This row uses the PARENTHESISED `open(Ạ, …)` because when it was written the
# paren-LESS spelling was still broken (#820, fixed in s457aj — the rows below
# are its guards); it is kept in the paren form so it keeps testing the
# READLINE rebuild and nothing else.
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\n"
   . "my \$f = \"/tmp/pcl_utf8_rl_\$\$.txt\";\n"
   . "open(my \$w, '>', \$f) or die; print \$w \"L1\\n\"; close \$w;\n"
   . "open(\x{1ea0}, '<', \$f) or die; my \$a = 'x'; \$a .= <\x{1ea0}>; close(\x{1ea0});\n"
   . "open(BEE, '<', \$f) or die; my \$b = 'y'; \$b .= <BEE>; close(BEE);\n"
   . "print \"\$a|\$b\"; unlink \$f;\n")),
   "xL1\n|yL1\n",
   'a non-ASCII bareword handle in a REBUILT readline (`$a .= <Ạ>`)');

# The negative the widening could have broken: `<` is still less-than.
is(run_bytes('my ($p,$q) = (1,2); my %h = (k=>1);'
           . ' print(($p < $q ? "lt" : "ge"), (2 < 1 ? "lt" : "ge"),'
           . ' ($h{k} < 5 ? "lt" : "ge"), "\n");'),
   "ltgelt\n",
   'inverse: a `<` after a value is still the comparison, not a readline');

# Task #820 (s457aj): the ALL-CAPS bareword-handle convention is UNICODE.
# `Pl::Environment::fh_bareword_shape` — THE shape test for "this word I have
# not seen opened is a filehandle" — read `[A-Z][A-Z0-9_]*`, so under `use
# utf8` one name got THREE answers in one statement: `open Ạ, …` emitted the
# STRING "Ạ", `close Ạ` a CALL to a sub of that name, and `<Ạ>` the handle
# (the readline path was already Unicode-aware).  The shape now asks
# `all_caps_shape` (`\p{Lu}[\p{Lu}\p{Nd}_]*`), a strict superset of the old
# pattern on ASCII input, and six hand-written copies of that regex are gone.
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\n"
   . "my \$f = \"/tmp/pcl_utf8_820a_\$\$.txt\";\n"
   . "open(my \$w, '>', \$f) or die; print \$w \"L1\\n\"; close \$w;\n"
   . "open \x{1ea0}, '<', \$f or die; my \$a = <\x{1ea0}>; close \x{1ea0};\n"
   . "print \"a=\$a\"; unlink \$f;\n")),
   "a=L1\n",
   'paren-LESS `open Ạ, …` / `close Ạ` reach the handle slots as the handle (#820)');

# The print `:fh` slot and the `*`-prototype slot are the same predicate, and
# they were wrong even in a `use strict` file (where `%p-fh-arg`'s macro-time
# rescue of a `(pl-NAME)` call had been covering the open/close half).
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\nuse strict; use warnings;\n"
   . "my \$f = \"/tmp/pcl_utf8_820b_\$\$.txt\";\n"
   . "open \x{1ecc}, '>', \$f or die;\n"
   . "binmode \x{1ecc};\n"
   . "print \x{1ecc} \"one\\n\"; printf \x{1ecc} \"%s\\n\", 'two';\n"
   . "close \x{1ecc};\n"
   . "open main::\x{1ecc}, '<', \$f or die; my \@l = <main::\x{1ecc}>; close main::\x{1ecc};\n"
   . "print 'n=', scalar(\@l), ' ', join('/', map { my \$x = \$_; chomp \$x; \$x } \@l), \"\\n\";\n"
   . "unlink \$f;\n")),
   "n=2 one/two\n",
   '… and so do print/printf/binmode and the package-QUALIFIED spelling (#820)');

is(run_file_bytes(
     "use strict; use warnings;\n"
   . "my \$f = \"/tmp/pcl_utf8_820c_\$\$.txt\";\n"
   . "open BEE, '>', \$f or die; print BEE \"one\\n\"; close BEE;\n"
   . "open BEE, '<', \$f or die; my \@l = <BEE>; close BEE;\n"
   . "print 'n=', scalar(\@l), \"\\n\"; unlink \$f;\n"),
   "n=1\n",
   'the ASCII inverse: the same handle slots with an ASCII name, unchanged');

# The case the widening MUST NOT reach.  The same ALL-CAPS convention is asked
# for the opposite purpose in `handle_subcalls` — "keep an unplaceable bareword
# a CALL rather than read it as a no-strict bareword string" — and there a
# wrong yes turns a value perl PRINTS into an undefined-subroutine death.  That
# site keeps the ASCII spelling (`all_caps_call_guess`); widening it was
# measured and cost exactly this row.
is(run_file_bytes(encode_utf8(
     "use utf8;\nuse open qw( :utf8 :std );\nno strict;\n"
   . "print \"uni:\", \x{1eb8}, \"|lc:\", \x{1eb9}, \"\\n\";\n")),
   "uni:\x{1eb8}|lc:\x{1eb9}\n",
   'inverse: a non-ASCII bareword in no-strict operand position is still a STRING (#820)');

# ---------------------------------------------------------------- #1084 -----
# `do FILE` reads a file as SOURCE TEXT, and must read it exactly the way
# `require FILE` and `pl2cl FILE` do.  It did not, in two independent and
# silent ways, and ONE U+2019 in a COMMENT was enough to hit both:
#
#   * `p-do` sized its buffer with FILE-LENGTH (OCTETS) but filled it with the
#     DECODED characters and DISCARDED read-sequence's count, so every
#     multi-byte character left junk past the end of the text.  PPI then failed
#     to tokenize the trailing rubbish and the whole `do` died with
#     "PCL: cannot parse (inline code)" — where `require` on the same file, and
#     `pl2cl` on the same file, are fine.  t/op/closure.t:721 is the pay-off row.
#   * the read used the DEFAULT external format (UTF-8) where perl reads source
#     as octets and lets `use utf8` decide, so a do-ne file measured
#     length("’") as 1 where perl — and PCL's own `require` — answer 3.
#
# The three spellings (`do`, `require`, a string eval of the same text) must
# agree, and they must agree with perl.  Two files, not one, because perl's
# `do FILE` populates %INC and a `require` of the SAME path would then be a
# no-op (a divergence of its own — filed separately, not baked in here).
sub write_src_file {
    my ($tag, $chars) = @_;
    my $p = "/tmp/pcl_do_utf8_${tag}_$$.pl";
    open my $w, '>', $p or die "open $p: $!";
    binmode $w;
    print $w encode_utf8($chars);
    close $w;
    return $p;
}

my $src_body = "# a curly quote \x{2019} in a comment\n"
             . "\$main::v = 42;\n"
             . "\$main::len = length(\"\x{2019}\");\n"
             . "1;\n";

{
    my $t1 = write_src_file('t1', $src_body);
    my $t2 = write_src_file('t2', $src_body);
    my $prog = <<'PROG';
do "__T1__" or die "do: " . ($@ || $!);
print "do: v=$main::v len=$main::len\n";
$main::v = 0; $main::len = -1;
require "__T2__";
print "req: v=$main::v len=$main::len\n";
$main::v = 0; $main::len = -1;
my $src = <<'SRC';
__BODY__
SRC
eval $src or die "eval: $@";
print "eval: v=$main::v len=$main::len\n";
PROG
    $prog =~ s/__T1__/$t1/;
    $prog =~ s/__T2__/$t2/;
    $prog =~ s/^__BODY__\n/$src_body/m;
    is(run_file_bytes(encode_utf8($prog)),
       "do: v=42 len=3\nreq: v=42 len=3\neval: v=42 len=3\n",
       'do FILE / require FILE / string eval agree on a U+2019 in a comment (#1084)');
    unlink $t1, $t2;
}

# The `use utf8` variant: the pragma is the file's OWN decision, so the octets
# the reader hands the compiler are what lets _maybe_decode_utf8 make it.  Both
# spellings must now say ONE character, as perl does.
{
    my $ubody = "use utf8;\n" . $src_body;
    my $u1 = write_src_file('u1', $ubody);
    my $u2 = write_src_file('u2', $ubody);
    my $prog = <<'PROG';
do "__U1__" or die "do: " . ($@ || $!);
print "do: v=$main::v len=$main::len\n";
$main::v = 0; $main::len = -1;
require "__U2__";
print "req: v=$main::v len=$main::len\n";
PROG
    $prog =~ s/__U1__/$u1/;
    $prog =~ s/__U2__/$u2/;
    is(run_file_bytes(encode_utf8($prog)),
       "do: v=42 len=1\nreq: v=42 len=1\n",
       'a `use utf8` file reaches the pragma through do FILE too (#1084)');
    unlink $u1, $u2;
}

# #2192 (s494u): `use utf8` is found as a STATEMENT, never as a mention.  A
# comment, a POD synopsis, a string and text after __END__ that merely say
# "use utf8" used to decode the whole file, so the literal's UTF-8 bytes C3 A9
# became ONE char (printed as the single byte E9).  Written with \x escapes so
# the rows do not depend on how THIS file is decoded.
{
    my $lit = "print \"lit \xC3\xA9\\n\";\n";
    for my $case (["# this file does not use utf8;\n", 'a comment', 0],
                  ["my \$s = \"x\"; # use utf8;\n", 'a trailing comment', 0],
                  ["\n=head1 SYNOPSIS\n\n  use utf8;\n\n=cut\n\n", 'a POD block', 0],
                  ["__END__\nuse utf8;\n", 'text after __END__', 1]) {
        my ($text, $what, $after) = @$case;
        my $src = $after ? $lit . $text : $text . $lit;
        like(transpile_bytes($src), qr/"lit \x{C3}\x{A9}/,
             "a mention of `use utf8` in $what does not decode the source (#2192)");
    }
    like(transpile_bytes("# a comment first\nuse strict; use utf8;\n" . $lit), qr/"lit \x{E9}/,
         'a real `use utf8;` statement still decodes, after a comment and a `;` (#2192)');
}

# #5514 (s543y): ONE function spells a variable's Lisp symbol at every site.
# A non-ASCII lexical's binding and reads were `|$é|` while its RAW-SLOT write
# forms (`p-incf-raw`, `p-decf-raw`, the `setf` of `$x = ...`, the `.=` twin),
# a promoted file lexical's cell and a self-referenced list declaration's copy
# spelled the name BARE -- under the reader's :invert case an unescaped
# all-one-case name is ANOTHER symbol (`$é` reads `$É`): an unbound-variable
# crash, a write that went elsewhere, or an endless loop (Rosetta 1497, 0313).
# The source is built byte by byte (\x escapes), so the rows do not depend on
# how THIS file is decoded.
{
    my $src = "use utf8;\n"
      . "my \$\xc3\x89 = 1; \$\xc3\x89++; my \$\xc3\xa9 = 5; \$\xc3\xa9++; \$\xc3\xa9 += 2;\n"
      . "my \$\xc3\xbc = 1; \$\xc3\xbc = \$\xc3\xbc + 1; my \$\xc3\xb6 = 1; \$\xc3\xb6--;\n"
      . "my \$\xce\xbb = 1; my \$n = 0; while (\$\xce\xbb != 8) { \$\xce\xbb += \$\xce\xbb; \$n++ }\n"
      . "my \$\xc3\xa7 = 3; sub bump { \$\xc3\xa7 *= 2; \$\xc3\xa7 } bump();\n"
      . "sub f { my \$\xc3\xa5 = 1; { my (\$\xc3\xa5, \$k) = (\$\xc3\xa5 + 1, 2); return \$\xc3\xa5 } }\n"
      . "print \"\$\xc3\x89 \$\xc3\xa9 \$\xc3\xbc \$\xc3\xb6 \$\xce\xbb \$n \", bump(), \" \", f(), \"\\n\";\n";
    is(run_file_bytes($src), "2 8 2 0 8 3 12 2\n",
       'a non-ASCII lexical: ++ -- += = *= on raw slots, a promoted cell, a self-referenced list decl (#5514)');
    # The emission: every token naming such a variable is the pipe-quoted
    # spelling -- the binding, the reads and every write form alike.
    my $cl = transpile_bytes($src);
    my @bare = $cl =~ /(?<![|\\"])([\$\@%](?:\x{C9}|\x{E9}|\x{FC}|\x{F6}|\x{3BB}|\x{E7}|\x{E5}))(?![^\s()])/g;
    is(scalar(@bare), 0, 'no non-ASCII variable is spelled BARE in the emission (#5514)')
        or diag("bare: @bare");
}

# #5470 (s543y): an interpolated NAME ends where perl's does -- at the first
# byte >= 0x80 of a source WITHOUT `use utf8` (identifiers are ASCII there),
# by perl's identifier rule with it.  `"$x²"` in a UTF-8 file without the
# pragma interpolated the undeclared `$xÂ` and printed a lone B2 (Rosetta
# 1336).  Sources built byte by byte; the outputs compared as OCTETS.
{
    my $hd = "my \$x = 5; my \@a = (1, 2);\n";
    is(run_bytes_octets($hd . "print \"\$x\xc2\xb2|\$x\xc2\xb0C|\@a\xc2\xb2|\"; my \$s = \"\$x\xc3\xa9\"; print length(\$s), \"\\n\";\n"),
       "5\xc2\xb2|5\xc2\xb0C|1 2\xc2\xb2|3\n",
       'no use utf8, a UTF-8 source: a high byte after "$x" / "@a" ends the name (#5470)');
    is(run_bytes_octets($hd . "print \"\$x\xe9|\", qq{\$x\xb2|}, (\"5\xb2\" =~ /^\$x\xb2\$/ ? 1 : 0), \"\\n\";\n"),
       "5\xe9|5\xb2|1\n",
       'no use utf8, a Latin-1 source: a letter byte after "$x" ends the name, in qq{} and a pattern too (#5470)');
    is(run_bytes_octets("sub outer { my \$q = 3; my \$in = sub { my \$q = \$q + 1; \"\$q\xc2\xb2\" }; \$in->() }\nprint outer(), \"\\n\";\n"),
       "4\xc2\xb2\n",
       'no use utf8: a RENAMED (shadowed) lexical reaches "$q" before a high byte (#5470)');
    is(run_bytes_octets("use utf8;\nmy \$x = 5; my \$x\xc3\xa9 = 9;\nprint \"\$x\xc3\xa9|\$x\xc2\xb2|\", \"\\n\";\n"),
       "9|5\xb2|\n",
       'use utf8: "$xé" names $xé, "$x²" names $x (perl prints the U+00B2 as one octet) (#5470)');
}

# #5645 (s543y): a string-eval unit is under `use utf8` when its TEXT says so
# OR its SITE does -- perl compiles the text with the site's hints (HINT_UTF8:
# the text's octets are UTF-8, its names Unicode identifiers); the site sends
# the pseudo-feature `utf8` (Parser2::_scan_eval_site_features) and parse()
# asks ONE answer for the decode and the name regime.  evalbytes ignores the
# site's pragma (perl: LEX_IGNORE_UTF8_HINTS).  Expectations probed on perl
# 5.40.3; every source built byte by byte (<e> = the UTF-8 octets of U+00E9 ...).
{
    my %u8 = (e => "\xc3\xa9", a => "\xc3\xa4", o => "\xc3\xb6", u => "\xc3\xbc", l => "\xce\xbb");
    my $u8 = sub { my $s = shift; $s =~ s/<(\w)>/$u8{$1}/g; $s };
    # The OUTER shape: the site's non-ASCII lexicals read from an eval text by
    # interpolation.  Wrong on the base f9c1e453 too (inverse there): the eval
    # unit looked the capture up under its CL spelling "|$é|" (the alist keys
    # "$é"; _assemble_eval_mode's lookup-name map).
    is(run_file_bytes($u8->(<<'P')), "e=5|2 3 2|7|c=5|5x\n",
use utf8;
my $<e> = 5; my @<a> = (1, 2, 3); my %<o> = (k => 7);
print eval('"e=$<e>"'), "|", eval(q{ "@<a>[1,2] $#<a>" }), "|", eval(q{ "$<o>{k}" }), "|",
      eval(q{ my $f = sub { "c=$<e>" }; $f->() }), "|", eval(q{ "${<e>}x" }), "\n";
P
       'use utf8 site: an outer non-ASCII lexical interpolated in an eval text is found (#5645)');
    # The REGRESSION rows: a non-ASCII lexical declared AND interpolated in the
    # eval text (string, pattern, s/// replacement, a nested eval).  Right on
    # the base f9c1e453, wrong on s543y's 9b9f3a43 (inverse THERE): member 2
    # (#5470) took the regime from the eval text alone.
    is(run_file_bytes($u8->(<<'P')), "u=7|m|[9]|n=4\n",
use utf8;
print eval(q{ my $<u> = 7; "u=$<u>" }), "|", eval(q{ my $<u> = "b"; "abc" =~ /$<u>/ ? "m" : "n" }), "|",
      eval(q{ my $<u> = 9; my $s = "z"; $s =~ s/z/[$<u>]/; $s }), "|", eval(q{ eval q{ my $<l> = 4; "n=$<l>" } }), "\n";
P
       'use utf8 site: a non-ASCII lexical of the eval text interpolates, nested eval too (#5645)');
    # A site WITHOUT the pragma keeps ASCII names: a high byte after "$x" in the
    # eval text ends the name (#5470's rule, unchanged by #5645).
    is(run_file_bytes(<<'P'), "35,C2,B2,7C,35,E9,7C\n",
my $t = "my \$x = 5; \"\$x\xC2\xB2|\$x\xE9|\"";
print join(",", map { sprintf "%X", ord } split //, eval $t), "\n";
P
       'no use utf8 at the site: a high byte after a name in the eval text ends it (#5645)');
    # evalbytes ignores the site's `use utf8`; eval of a BYTE text at the site
    # reads its octets as UTF-8 (`$\xC3\xBC` is `$ü`).
    is(run_file_bytes(<<'P'), "35,E9,7C u=8\n",
use utf8; use feature 'evalbytes';
my $t = "my \$x = 5; \"\$x\xE9|\""; my $t2 = "my \$\xC3\xBC = 8; \"u=\$\xC3\xBC\"";
my $r = evalbytes $t; my $u = eval $t2;
print join(",", map { sprintf "%X", ord } split //, $r), " $u\n";
P
       'use utf8 site: evalbytes keeps bytes, eval decodes a byte text (#5645)');
    # The SAME text at two sites in one run -- a `use utf8` module's and a
    # plain main's -- each gets its own answer, and again on a WARM eval cache
    # (the site's `utf8` is part of the feature list that keys it).
    my ($mfh, $mfile) = tempfile(SUFFIX => '.pm');
    binmode($mfh);
    print $mfh "use utf8;\npackage R5645;\nsub ev { my \$r = eval \$_[0]; defined \$r ? \$r : 'undef' }\n1;\n";
    close $mfh;
    my $main = "require '$mfile';\n" . <<'P';
my $t = q{my $x = 5; my $s = "$x} . "\xC3\xBC" . q{|"; join ",", map { sprintf "%X", ord } split //, $s};
print eval($t), " ", R5645::ev($t), " ", eval($t), "\n";
P
    my @runs = map { run_file_bytes($main) } 1 .. 2;
    is("@runs", "35,C3,BC,7C 7C 35,C3,BC,7C\n 35,C3,BC,7C 7C 35,C3,BC,7C\n",
       'one text at a use-utf8 site and a plain site: two answers, cold and warm (#5645)');
    unlink $mfile;
}

# #5860 (s545a): the decode of a text of octets is OFF under the site's
# `unicode_eval` (every `use v5.16`+ bundle; perl reads the text as characters
# and ignores the utf8 hint -- the site's and the text's own) and OFF in a
# `no utf8` block (the site's `use utf8` is the LEXICAL region now, not the
# file-wide test).  All three rows FAIL on the base 98937d05 (s543y decoded
# every byte text of a use-utf8 file); expectations probed on perl 5.40.3.
{
    # One text at seven sites: v5.16 / the feature / 5.036 / :5.16 (characters),
    # the feature turned off again (decodes), a `no utf8` block, the plain site
    # -- and again on a WARM eval cache (the site's features key it).
    my $src = <<'P';
use utf8;
my $t = "q!\303\251!";
my @r;
{ use v5.16; push @r, length(eval $t); }
{ use feature 'unicode_eval'; push @r, length(eval $t); }
{ use 5.036; push @r, length(eval $t); }
{ use feature ':5.16'; push @r, length(eval $t); }
{ use v5.16; no feature 'unicode_eval'; push @r, length(eval $t); }
{ no utf8; push @r, length(eval $t); }
push @r, length(eval $t);
print "@r\n";
P
    my @runs = map { run_file_bytes($src) } 1 .. 2;
    is("@runs", "2 2 2 2 1 2 1\n 2 2 2 2 1 2 1\n",
       'unicode_eval / no utf8 at the site: a byte text is not decoded, cold and warm (#5860)');
    # The Data::Dumper round trip of octets under `use v5.16; use utf8`; a nested
    # eval inherits the site's state; the text's own `use utf8` is ignored under
    # the feature; evalbytes is never a unicode eval (its text's `use utf8`
    # decodes).  Second line: the feature off -- a nested eval decodes, its own
    # `use v5.16` stops it, the text's `use utf8` decodes.
    is(run_file_bytes(<<'P'), "5 same 2 2 1 2\n1 2 1\n",
use v5.16; use utf8;
use Data::Dumper; $Data::Dumper::Terse = 1;
my $bytes = "caf\xc3\xa9"; my $copy = eval Dumper($bytes);
my $t = "q!\303\251!";
print length($copy), " ", ($bytes eq $copy ? "same" : "DIFFERENT"), " ",
  length(eval q{eval $t}), " ", length(eval "use utf8; $t"), " ",
  length(evalbytes "use utf8; $t"), " ", length(evalbytes $t), "\n";
{ no feature 'unicode_eval'; print length(eval q{eval $t}), " ", length(eval q{use v5.16; eval $t}), " ", length(eval "use utf8; $t"), "\n"; }
P
       'use v5.16 + use utf8: Dumper octets round-trip, nested eval, evalbytes (#5860)');
    # An eval AFTER a nested block in its own statement keeps its site's
    # features: the block's statement no longer overwrites them (base: the
    # byte text was not decoded and `strict refs` was lost).
    is(run_file_bytes(<<'P'), "1 strict\n",
use strict; use utf8;
my $t = "q!\303\251!";
my @r = map { $_ } eval $t;
my @s = map { $_ } eval q{ my $n = "x"; no warnings; $$n };
print length($r[0]), " ", ($@ =~ /strict refs/ ? "strict" : "lax"), "\n";
P
       '`map { ... } eval $t`: the eval keeps its site features (#5860)');
}

# #6638 (s552b): a `use MODULE` whose import turns the utf8 pragma on for its
# caller (`require utf8; utf8->import`, a no-argument delegate's, Mojo::Base's
# `$_->import for qw(strict warnings utf8)`; Test2::V0 through
# Test2::Plugin::UTF8) makes the caller's source UTF-8, as a `use utf8` there
# does.  The oracle is perl on the same file.
{
    use File::Temp qw(tempdir);
    my $dir = tempdir(CLEANUP => 1);
    my %mod = (
        U8On    => 'sub import { require utf8; utf8->import; 1 }',
        U8Quote => q{sub import { require utf8; 'utf8'->import }},
        U8Fn    => 'require utf8; sub import { utf8::import() }',
        U8Deleg => 'use U8On (); sub import { U8On->import() }',
        U8Loop  => 'use utf8; sub import { $_->import for qw(strict warnings utf8) }',
        U8None  => 'sub import { 1 }',
        U8Req   => 'sub import { require utf8; 1 }',
        U8NoLd  => 'sub import { $_->import for qw(strict warnings utf8) }',
        U8Self  => 'use utf8; sub import { 1 }',
        U8Out   => 'sub import { require utf8; utf8->import; binmode STDOUT, ":encoding(UTF-8)" }',
    );
    for my $m (keys %mod) {
        open my $w, '>', "$dir/$m.pm" or die "$dir/$m.pm: $!";
        print $w "package $m;\n$mod{$m}\n1;\n";
        close $w;
    }
    my $perl_of = sub {        # perl's output for the octet program $src
        my ($fh, $pl) = tempfile(SUFFIX => '.pl');
        binmode $fh;
        print $fh $_[0];
        close $fh;
        my $out = `$^X "$pl" 2>&1`;
        unlink $pl;
        return decode_utf8($out);
    };
    # Mechanism: the two-octet literal is ONE character in the emitted code
    # exactly where perl's length says 1 (an empty import list calls no import).
    my (@perl, @pcl);
    for my $use ((sort keys %mod), 'U8On ()') {
        my $src = "use lib '$dir'; use $use; my \$s = \"\xc3\xa9\"; print length(\$s);";
        push @perl, "$use=" . $perl_of->($src);
        my $cl = eval { transpile_bytes($src) } // "DIED: $@";
        push @pcl, "$use=" . ($cl =~ /"(\x{e9}|\x{c3}\x{a9})"/ ? length($1) : "? $cl");
    }
    is("@pcl", "@perl", 'utf8 turned on by a module import decodes the source exactly where perl does (#6638)');
    # Behaviour: a raw em dash, a UTF-8 identifier (PPI cannot tokenize its
    # octets: the decoded read answers), a string eval of octets at the site.
    my $prog = "use lib '$dir'; use U8Out; my \$s = \"a \xe2\x80\x94 b\"; my \$caf\xc3\xa9 = 4;\n"
             . "my \$t = \"length(q{\\xc3\\xa9})\"; print length(\$s), \" \$s \$caf\xc3\xa9 \", eval(\$t), \"\\n\";\n";
    is(run_file_bytes($prog), $perl_of->($prog),
       'utf8 by import: em dash, identifier, string eval at the site (#6638)');
}
