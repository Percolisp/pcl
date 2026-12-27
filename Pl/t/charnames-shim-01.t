#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# charnames-shim-01.t -- s556l (#5643): the run-time functions of charnames,
# viacode / vianame / string_vianame.  lib/charnames.pm reads perl's own
# unicore/Name.pl as text, so the ORACLE of every row is the same program
# under perl, whatever Unicode version it has.  The base died by name.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" if !-x $pl2cl;
plan skip_all => "sbcl not found"  if !`which sbcl 2>/dev/null`;

my $HELPERS = <<'H';
$SIG{__WARN__} = sub { my $w = $_[0]; $w =~ s/ at \S+ line \d+.*//s; print "warn: $w\n" };
sub h { defined $_[0] ? join('.', map { sprintf '%X', ord } split //, $_[0]) : 'undef' }
sub row { my $l = shift; print "$l: ", scalar(@_), ' [', join('|', map { defined $_ ? $_ : 'undef' } @_), "]\n" }
sub names { for my $n (@_) { row("vianame $n", map { defined $_ ? /\A\d+\z/ ? sprintf('%X', $_) : 'str ' . h($_) : undef } charnames::vianame($n));
                             row("string $n", map { h($_) } charnames::string_vianame($n)) } }
H

# Each program: its `use charnames` line and its body; every line it prints
# under perl is a row.
sub compare {
    my ($what, $use, $body) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh "use strict; use warnings;\n$use\n$HELPERS$body";
    close $fh;
    my $perl    = `$^X $pl_file 2>&1`;
    my $cl_code = PCLCore::transpile("$pl2cl $pl_file");
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $pcl = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    s/^(?:;.*|PCL Runtime loaded|\s*)\n//gm for $perl, $pcl;
    is($pcl, $perl, $what);
}

compare('viacode: code point spellings, the first name, the algorithmic names, no name', "use charnames ':full';", <<'P');
row($_, charnames::viacode($_)) for 0, 65, '0x41', 'U+263A', '0041', 7, 0x80, 0x99, 0xA0, 0x1F600, 0xAC01, 0xD7A4, 0x4E00, 0xFA6E,
    0x17000, 0x1B170, 0x323AF, 0x378, 0xD800, 0xE000, 0x10FFFF, 0x110000, 'xyz';
row('none', scalar charnames::viacode());
P
compare('vianame and string_vianame: names, aliases, U+, sequences, no loose match', "use charnames ':full';", <<'P');
names('SPACE', 'NULL', 'LF', 'NBSP', 'BELL', 'SINGLE-SHIFT 2', 'greek small letter beta', 'no such', '', 'U+263A', 'U+E9', 'u+41',
    'HANGUL SYLLABLE GAG', 'HANGUL SYLLABLE QQ', 'CJK UNIFIED IDEOGRAPH-4E00', 'CJK UNIFIED IDEOGRAPH-0041', 'KATAKANA LETTER AINU P',
    'HANGUL JUNGSEONG O-E', 'HANGUL JUNGSEONG OE', 'greek:beta', 'SP.CE');
row('two', scalar charnames::string_vianame('A', 'B'));
my @pairs = grep { defined charnames::string_vianame($$_[0]) && defined charnames::string_vianame($$_[1]) }
    ['LEFT PARENTHESIS', 'RIGHT PARENTHESIS'], ['NO SUCH BRACKET', 'X'], ['LEFT DOUBLE QUOTATION MARK', 'RIGHT DOUBLE QUOTATION MARK'];
row('pairs', scalar(@pairs), h(join '', map { charnames::string_vianame($$_[0]) } @pairs));
P
compare(':loose', "use charnames ':loose';", <<'P');
names('greek small letter beta', 'Greek_Small-Letter beta', 'hangul jungseong o-e', 'hanguljungseongoe', 'hangul syllable ga', 'cjk unified ideograph 4e00',
    'TIBETAN MARK TSA -PHRU', 'single-shift 2', 'nope');
P
compare('script names and :short, without :full', "use charnames qw(:short greek);", <<'P');
names('beta', 'Beta', 'be', 'cyrillic:be', 'latin:e', 'latin:E', 'nope:x', 'SPACE');
P
compare(':alias', "use charnames ':alias' => { mychar => 'GREEK SMALL LETTER BETA', acute => 0xE9, priv => 'U+E000', pad => 0x80 };", <<'P');
names('mychar', 'acute', 'priv', 'SPACE', 'MYCHAR');
row('codes', map { charnames::viacode($_) } 0xE000, 0xE9, 0x80, 0x81);
P

done_testing();
