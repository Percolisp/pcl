#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Task #1115 — a filehandle carries OCTETS unless a layer says otherwise.
#
# perl's default I/O discipline is BYTES: `open $fh,'<',$f` reads one CHARACTER
# PER OCTET, so `length` on the slurp is the file's size.  Before #1115 PCL
# opened every handle with SBCL's default (UTF-8), so every read of a non-ASCII
# file measured characters — the widest silent divergence PCL had left, since
# any byte-oriented use of the result (a size, a seek offset, a checksum, a
# re-write) was then wrong.
#
# Every expectation here is perl 5.40.3's own answer, measured on the fixture
# this file writes (15 octets: "abc" U+00E9 "def" U+2019 "ghi\n").  The INVERSE
# guard: on an `f728637` worktree rows 1/2/6/7/8 fail (len 12 where perl says
# 15, and the round-trip writes double-encoded octets).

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

# The fixture: 15 OCTETS, two of the characters multi-byte in UTF-8.
my $dir  = tempdir(CLEANUP => 1);
my $data = "$dir/data.txt";
{
    open my $fh, '>:raw', $data or die "open $data: $!";
    print $fh "abc\xc3\xa9def\xe2\x80\x99ghi\n";
    close $fh;
}
is(-s $data, 15, 'fixture is 15 octets on disk');

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# Slurp $data through MODE (plus an optional binmode call) and report the
# length and the 4th character's ordinal — the two numbers that separate
# octets from characters.
sub slurp_report {
    my ($mode, $binmode) = @_;
    my $bm = defined $binmode ? "binmode(\$fh, $binmode);" : '';
    return run_cl(<<"PL");
open my \$fh, '$mode', '$data' or die "open: \$!";
$bm
my \$s = do { local \$/; <\$fh> };
close \$fh;
printf "len=%d ord3=%d\\n", length(\$s), ord(substr(\$s,3,1));
PL
}

is(slurp_report('<'),      "len=15 ord3=195\n", 'default open reads OCTETS');
is(slurp_report('<:raw'),  "len=15 ord3=195\n", ':raw reads octets');
is(slurp_report('<:utf8'), "len=12 ord3=233\n", ':utf8 in the mode DECODES');
is(slurp_report('<:encoding(UTF-8)'), "len=12 ord3=233\n",
   ':encoding(UTF-8) in the mode decodes');
is(slurp_report('<', "':utf8'"), "len=12 ord3=233\n",
   "binmode(\$fh,':utf8') decodes a handle opened as bytes");
is(slurp_report('<', "':encoding(UTF-8)'"), "len=12 ord3=233\n",
   "binmode(\$fh,':encoding(UTF-8)') decodes");
is(slurp_report('<:encoding(UTF-8)', undef), "len=12 ord3=233\n",
   'the decoding open on its own still decodes');
is(slurp_report('<:encoding(UTF-8)', "':raw'"), "len=15 ord3=195\n",
   "binmode(\$fh,':raw') pops a decoding handle back to octets");

# `binmode($fh)` with no layer POPS back to bytes (probed 5.40.3).
is(run_cl(<<"PL"), "len=15 ord3=195\n", 'bare binmode() pops back to OCTETS');
open my \$fh, '<:encoding(UTF-8)', '$data' or die;
binmode(\$fh);
my \$s = do { local \$/; <\$fh> };
close \$fh;
printf "len=%d ord3=%d\\n", length(\$s), ord(substr(\$s,3,1));
PL

# A byte-for-byte round trip: read default, write default.  This is the shape
# every CPAN module that rewrites a file has, and it was silently corrupting
# the two multi-byte characters before #1115.
is(run_cl(<<"PL"), "out=15 same=1\n", 'read-then-write round-trips byte for byte');
open my \$r, '<', '$data' or die; my \$s = do { local \$/; <\$r> }; close \$r;
open my \$w, '>', '$dir/rt.bin' or die; print \$w \$s; close \$w;
open my \$c, '<:raw', '$dir/rt.bin' or die; my \$d = do { local \$/; <\$c> }; close \$c;
open my \$o, '<:raw', '$data' or die; my \$e = do { local \$/; <\$o> }; close \$o;
printf "out=%d same=%d\\n", length(\$d), (\$d eq \$e ? 1 : 0);
PL

# tell/-s/read/getc all count the same units as length now.
is(run_cl(<<"PL"), "tell=15 size=15 read=5 ord4=195\n", q{tell, -s, read and getc all count OCTETS on a byte handle});
open my \$fh, '<', '$data' or die;
my \$line = <\$fh>;
my \$t = tell(\$fh);
close \$fh;
open my \$g, '<', '$data' or die; my \$buf = ''; my \$n = read(\$g, \$buf, 5); close \$g;
printf "tell=%d size=%d read=%d ord4=%d\\n", \$t, -s '$data', \$n, ord(substr(\$buf,3,1));
PL

# `use open qw(:std :utf8)` moves the default for BOTH directions and the
# standard handles.  A wide character then reaches STDOUT without a warning.
is(run_cl(<<"PL"), "len=12 ord3=233\n", 'use open qw(:std :utf8) makes the default DECODE');
use open qw( :std :utf8 );
open my \$fh, '<', '$data' or die;
my \$s = do { local \$/; <\$fh> };
close \$fh;
printf "len=%d ord3=%d\\n", length(\$s), ord(substr(\$s,3,1));
PL

is(run_cl(<<"PL"), "len=15 ord3=195\n", 'an explicit :raw still overrides use open');
use open qw( :std :utf8 );
open my \$fh, '<:raw', '$data' or die;
my \$s = do { local \$/; <\$fh> };
close \$fh;
printf "len=%d ord3=%d\\n", length(\$s), ord(substr(\$s,3,1));
PL

# A WIDE character on a byte handle: perl warns once per ARGUMENT and writes
# the string's whole UTF-8 encoding — the \x{e9} becomes TWO octets although
# one would hold it, because perl decides per SV, not per character.
is(run_cl(<<"PL"), "bytes=c3a9e28099 warns=2\n", q{a wide character upgrades the WHOLE string and warns once per argument});
my \@w;
local \$SIG{__WARN__} = sub { push \@w, \$_[0] };
my \$s = "\\x{e9}\\x{2019}";
open my \$fh, '>', '$dir/wide.bin' or die;
print \$fh \$s, \$s;
close \$fh;
open my \$r, '<:raw', '$dir/wide.bin' or die; my \$d = do { local \$/; <\$r> }; close \$r;
printf "bytes=%s warns=%d\\n", join('', map { sprintf '%02x', ord } split //, substr(\$d,0,5)),
       scalar(grep { /Wide character/ } \@w);
PL

# ...and a string that FITS in octets is written as octets, with no warning.
is(run_cl(<<"PL"), "bytes=e9 warns=0\n", q{a string that fits in octets is written as octets and does not warn});
my \@w;
local \$SIG{__WARN__} = sub { push \@w, \$_[0] };
open my \$fh, '>', '$dir/nar.bin' or die;
print \$fh "\\x{e9}";
close \$fh;
open my \$r, '<:raw', '$dir/nar.bin' or die; my \$d = do { local \$/; <\$r> }; close \$r;
printf "bytes=%s warns=%d\\n", join('', map { sprintf '%02x', ord } split //, \$d),
       scalar(grep { /Wide character/ } \@w);
PL

# perl makes syswrite FATAL where print warns (probed 5.40.3).
like(run_cl(<<"PL"), qr/died=Wide character in syswrite/, q{syswrite of a wide character DIES, as perl does});
open my \$fh, '>', '$dir/sw.bin' or die;
my \$n = eval { syswrite(\$fh, "a\\x{2019}b") };
print "died=\$@" if \$@;
close \$fh;
PL

# The emission: `use open` is the one never-loaded pragma with a runtime effect.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh "use open qw(:std :utf8);\nprint \"x\\n\";\n";
    close $fh;
    my $cl = PCLCore::transpile(qq{$pl2cl $pl_file});
    like($cl, qr/\(p-use-open \(vector ":std" ":utf8"\)\)/,
         'use open lowers to a p-use-open call with its list');
}

# --- #1222: `use open` is LEXICAL ------------------------------------------
#
# perl's open pragma is compile-time and LEXICAL, so a module's own `use open`
# must not touch its CALLER's I/O and a block-scoped one must not leak past the
# block.  A runtime global got both wrong, and #1115 is what made it a silent
# WRONG rather than a silent no-op: once bytes are the default, any CPAN module
# carrying `use open` flips its caller's reads.  Every expectation is perl
# 5.40.3's own answer on an 11-octet file that is 8 characters decoded.
{
    my $lib = "$dir/lib";
    mkdir $lib or die "mkdir $lib: $!";
    open my $m, '>', "$lib/UOpen1222.pm" or die "write UOpen1222: $!";
    print $m <<'PM';
package UOpen1222;
use open qw(:utf8);
sub slurp {
    my ($p) = @_;
    open my $fh, '<', $p or die "UOpen1222: $!";
    my $s = do { local $/; <$fh> };
    close $fh;
    return length($s);
}
1;
PM
    close $m;
    my $d11 = "$dir/d11.txt";
    open my $w, '>:raw', $d11 or die "write d11: $!";
    print $w "ab\xc3\xa9de\xe2\x80\x99fg";     # 11 octets, 8 characters
    close $w;

    my $mod = run_cl(<<"PL");
use lib "$lib";
use UOpen1222;
sub plain { open my \$fh, '<', \$_[0] or die; my \$s = do { local \$/; <\$fh> }; close \$fh; length(\$s) }
print "main-plain: ", plain("$d11"), "\\n";
print "module-utf8: ", UOpen1222::slurp("$d11"), "\\n";
print "after: ", plain("$d11"), "\\n";
PL
    is($mod, "main-plain: 11\nmodule-utf8: 8\nafter: 11\n",
       q{#1222 a module's own `use open` does NOT reach its caller's open});

    my $blk = run_cl(<<"PL");
{
    use open qw(:utf8);
    open my \$a, '<', "$d11" or die;
    my \$s = do { local \$/; <\$a> };
    close \$a;
    print "in-block: ", length(\$s), "\\n";
}
open my \$b, '<', "$d11" or die;
my \$s2 = do { local \$/; <\$b> };
close \$b;
print "after-block: ", length(\$s2), "\\n";
PL
    is($blk, "in-block: 8\nafter-block: 11\n",
       q{#1222 a block-scoped `use open` does not leak past the block});

    my $nest = run_cl(<<"PL");
{
    use open qw(:utf8);
    open my \$c, '<', "$d11" or die; my \$s = do { local \$/; <\$c> }; close \$c;
    print "outer: ", length(\$s), "\\n";
    {
        use open IN => ':raw';
        open my \$d, '<', "$d11" or die; my \$t = do { local \$/; <\$d> }; close \$d;
        print "nested-raw: ", length(\$t), "\\n";
    }
    open my \$e, '<', "$d11" or die; my \$u = do { local \$/; <\$e> }; close \$e;
    print "back: ", length(\$u), "\\n";
}
PL
    is($nest, "outer: 8\nnested-raw: 11\nback: 8\n",
       q{#1222 a nested `use open IN => ':raw'` overrides only the direction it names});

    # `no open` is a NO-OP in perl: open.pm defines `import` and NO `unimport`
    # (probed 5.40.3 — this prints 8, and `no open ':utf8'` is FATAL there).
    my $noopen = run_cl(<<"PL");
{
    use open qw(:utf8);
    no open;
    open my \$h, '<', "$d11" or die; my \$s = do { local \$/; <\$h> }; close \$h;
    print "no-open: ", length(\$s), "\\n";
}
PL
    is($noopen, "no-open: 8\n",
       q{#1222 `no open` does NOT end the region — perl's open.pm has no unimport});
}

# --- #1223: a $SIG{__WARN__} handler is not RE-ENTERED ---------------------
#
# perl calls the handler ONCE for one warning, and a `warn` raised inside it
# takes the DEFAULT action (probed 5.40.3).  Without the rule the commonest
# handler idiom in perl's own suite — `… else { warn $_[0] }`, which is how
# perl-tests/substr.t opens — is an infinite loop: it blew the binding stack and
# hung that whole file (351 rows -> 0, TIMEOUT) as soon as #1115 gave PCL its
# first warning a handler could provoke.
{
    my $once = run_cl(<<'PL');
my $n = 0;
$SIG{__WARN__} = sub { $n++; die "RUNAWAY\n" if $n > 3; warn "nested: $_[0]" };
warn "outer\n";
print "handler calls: $n\n";
PL
    # BOTH halves of perl's rule, and order-independent because run_cl merges
    # stderr (unbuffered) into a block-buffered stdout: the handler runs ONCE,
    # and the `warn` it raised took the DEFAULT action, so its text is there.
    like($once, qr/^handler calls: 1$/m,
         '#1223 a __WARN__ handler is called ONCE, not re-entered');
    like($once, qr/^nested: outer$/m,
         '#1223 the warn raised INSIDE the handler takes the default action');

    my $wide = run_cl(<<'PL');
my $n = 0;
$SIG{__WARN__} = sub { $n++; die "RUNAWAY\n" if $n > 3; print "H: ok\n" };
print "W: \x{2019}\n";
print "handler calls: $n\n";
PL
    like($wide, qr/^handler calls: 1$/m,
         '#1223 the rule holds for the wide-character warning #1115 introduced');
}

# --- #1221: the utf8:: mutators really transform ---------------------------
#
# They were no-op stubs returning 1, invisible while every handle decoded by
# accident.  perl-tests/readline.t:233 is `utf8::encode($x); syswrite $out, $x`,
# and with the stub a WIDE character reached syswrite — which perl makes FATAL —
# ending that file at 18 rows instead of 23.  They modify IN PLACE, so the four
# names are in Pl::VarAnnotator's %MUTATING_FN beside chomp.
{
    my $enc = run_cl(<<'PL');
my $s = "\x{2080}x";
utf8::encode($s);
print "enc: ", length($s), "\n";
my $t = $s;
utf8::decode($t);
print "dec: ", length($t), "\n";
print "rt: ", ($t eq "\x{2080}x" ? 1 : 0), "\n";
PL
    is($enc, "enc: 4\ndec: 2\nrt: 1\n",
       '#1221 utf8::encode / utf8::decode really transform, and round-trip');

    my $bad = run_cl(<<'PL');
my $s = "\xff\xfe";
my $r = utf8::decode($s);
print "bad: ", ($r ? 1 : 0), " len: ", length($s), "\n";
PL
    is($bad, "bad: 0 len: 2\n",
       '#1221 utf8::decode answers FALSE and leaves the string alone on invalid UTF-8');
}

# --- #1224: a layer name's leading colon is OPTIONAL -----------------------
#
# perl's PerlIO_parse_layers separates layers on a RUN of `:` and whitespace,
# and that run may LEAD the string — so `binmode FH, "utf8"` is exactly
# `binmode FH, ":utf8"`, and an open MODE splits at its sigil run, not at the
# first colon.  PCL read only `:` as a separator, so a colon-less spelling
# named NO layer (the handle stayed bytes) and a colon-less FIRST layer was
# DROPPED (`"utf8:crlf"` gave just `crlf`).  #1115 made binmode real, which
# turned that from invisible into t/op/read.t 2116/0 -> 1852/264 — every ` u'
# row of its matrix, which opens `binmode FH, "utf8"`.
#
# Every expectation is perl 5.40.3's own answer on this file's 15-octet
# fixture.  INVERSE guard: on a `424cabc` worktree all nine rows fail.
is(slurp_report('<', "'utf8'"), "len=12 ord3=233\n",
   q{#1224 binmode($fh,'utf8') — no leading colon — decodes});
is(slurp_report('<utf8'), "len=12 ord3=233\n",
   q{#1224 a colon-less layer in the open MODE decodes});
is(slurp_report('< :utf8'), "len=12 ord3=233\n",
   q{#1224 a SPACE ends the base mode, so '< :utf8' is a decoding open});
is(slurp_report('<', "':raw :utf8'"), "len=12 ord3=233\n",
   q{#1224 whitespace separates two layers and the last decider wins});
is(slurp_report('<', "'utf8:crlf'"), "len=12 ord3=233\n",
   q{#1224 a colon-less FIRST layer is not dropped});
is(slurp_report('<', "'encoding(UTF-8)'"), "len=12 ord3=233\n",
   q{#1224 encoding(...) without the colon decodes too});
is(slurp_report('<', "'raw'"), "len=15 ord3=195\n",
   q{#1224 a colon-less :raw still means octets});

# An unknown layer NAME: perl parses the whole list before applying any of it,
# so binmode is undef with $! = ENOENT and the handle keeps the layers it had,
# and an unknown layer in an open MODE fails the open (both probed 5.40.3).
is(run_cl(<<"PL"), "ret=undef enoent=1 len=12\n", q{#1224 an unknown layer fails binmode with $! = ENOENT and changes nothing});
open my \$fh, '<', '$data' or die;
binmode(\$fh, ':utf8');
\$! = 0;
my \$r = binmode(\$fh, 'nosuch');
my \$e = ((\$! + 0) == 2) ? 1 : 0;
my \$s = do { local \$/; <\$fh> };
close \$fh;
printf "ret=%s enoent=%d len=%d\\n", (defined \$r ? (\$r ? 1 : 0) : 'undef'), \$e, length(\$s);
PL

is(run_cl(<<"PL"), "open=0 enoent=1\n", q{#1224 an unknown layer in the open MODE fails the open, as perl does});
\$! = 0;
my \$ok = open(my \$fh, '<:nosuch', '$data') ? 1 : 0;
printf "open=%d enoent=%d\\n", \$ok, (((\$! + 0) == 2) ? 1 : 0);
PL

# ── #1271 (s471a): perl AUTOVIVIFIES the lexical BEFORE it attempts the open,
# so a FAILED `open(my $fh, …)` still leaves $fh holding a fresh CLOSED glob.
# PCL wrote the variable only on success, so `defined $fh` was 0 where perl
# says 1 — a SILENT divergence that sends `close $fh if defined $fh` and
# `if ($fh)` down the wrong branch.  Every value below is the live perl
# 5.40.3 answer, and the last two lines are the ones that prove the handle is
# a real one and not a placeholder: the closed-handle answers are perl's, and
# a SECOND open into the same variable still opens and reads.
is(run_cl(<<'PL'), "open=0 defined=1 true=1 ref=GLOB\ncopy=1 same=1\nfileno=undef read=undef print=undef\nreopen=1 got=1\n", q{#1271 a failed open autovivifies a closed glob, reusable by a second open});
my $fh;
my $ok = open($fh, '<', '/nonexistent-pcl-1271') ? 1 : 0;
printf "open=%d defined=%d true=%d ref=%s\n", $ok, (defined $fh ? 1:0), ($fh ? 1:0), ref($fh);
my $copy = $fh;
printf "copy=%d same=%d\n", (defined $copy ?1:0), ("$copy" eq "$fh" ? 1:0);
printf "fileno=%s read=%s print=%s\n",
  (defined fileno($fh) ? fileno($fh) : 'undef'),
  (defined(my $l = <$fh>) ? 'line' : 'undef'),
  (defined(my $p = print {$fh} 'x') ? $p : 'undef');
my $ok2 = open($fh, '<', '/etc/hostname') ? 1 : 0;
my $got = <$fh>;
printf "reopen=%d got=%d\n", $ok2, (defined $got ? 1:0);
close $fh;
PL

# ── #1271, THE NEGATIVES — only an UNDEF scalar autovivifies.  A scalar that
# already holds a value is perl's SYMBOLIC-filehandle spelling and keeps its
# string; a bareword handle is not a scalar at all; a SUCCESSFUL open is
# untouched by this; and two failed opens must produce two DISTINCT handles
# (they are separate globs, so the anonymous names cannot collide in the
# handle table).  All four probed 5.40.3.
is(run_cl(<<'PL'), "preset open=0 val=preset\nbareword open=0\ngood open=1 defined=1\ndistinct=1\n", q{#1271 only an undef scalar autovivifies, and two failures give two handles});
my $pre = 'preset';
my $o1 = open($pre, '<', '/nonexistent-pcl-1271') ? 1 : 0;
printf "preset open=%d val=%s\n", $o1, $pre;
my $o2 = open(NOPEFH, '<', '/nonexistent-pcl-1271') ? 1 : 0;
printf "bareword open=%d\n", $o2;
my $ok3 = open(my $good, '<', '/etc/hostname') ? 1 : 0;
printf "good open=%d defined=%d\n", $ok3, (defined $good ? 1:0);
close $good;
my $a; my $b;
open($a, '<', '/nonexistent-pcl-1271');
open($b, '<', '/nonexistent-pcl-1271');
printf "distinct=%d\n", ("$a" ne "$b" ? 1 : 0);
PL

# ── #1698 — `bytes::length`, the CALLABLE half of the `bytes` pragma.  The
# pragma itself is a no-op (not-supported.md §`use bytes`), but the FUNCTION is
# one programs really write: t/io/utf8.t asserts tell() against it and
# Text::CSV_PP computes its sep_len/quo_len cache entries with it, and a
# missing sub is an undef-fn abort that takes the whole top-level form.
# perl's rule is `utf8::is_utf8($s) ? <utf8 octet count> : length($s)`; PCL has
# no UTF8 flag, so the stand-in is "a character above 255 means measure as
# UTF-8".  Every value below is perl's (probed 5.40.3 over thirteen shapes);
# `upgraded` is the ONE divergence and is asserted as PCL's 2 so the row says
# out loud where the model stops — perl answers 4.  s545a (#5642): the undef
# operand is UNDEF, printed as "" (perl's; the row said PCL's old 0).
is(run_cl(<<'PL'), "3 1 1 1 1 2 2 5 0 2 3 4 5  upgraded=2\n", q{#1698 bytes::length measures octets for a wide string and characters otherwise});
require bytes;
my @t = ("abc", "\xa3", "\xff", chr(130), chr(255), chr(256), chr(300),
         "a" . chr(0x100) . "\xa3", "", "\0a", "\x{2019}", "\x{10000}");
print join(" ", map { bytes::length($_) } @t), " ";
print bytes::length(12345), " ";
my $u; { no warnings; print bytes::length($u), " " }
my $up = "\xa3\xff";
utf8::upgrade($up);
print "upgraded=", bytes::length($up), "\n";
PL

# ── #6984 (s553i) — bytes.pm's other five functions: lib/bytes.pm, loaded by
# the first call (a `use bytes` line loads nothing).  MARC::Record cuts every
# record with bytes::substr.  Every value is perl 5.40.3's; on the base
# a73a4de95 the row dies `Undefined subroutine &bytes::substr`.
is(run_cl(<<'PL'), "226 152.186 195.169.226 98 226 233 104|4 7 -1 2 7 7 2|65 44 255 0 70|zz.226.152.186 104 XYxy 4|114 113 3|1 97 5 b\n", q{#6984 bytes::substr / ord / chr / index / rindex: octets of a wide string, a Latin-1 string is its own, the 4-argument write, the \$_ default});
use bytes ();
sub sh { join " ", map { defined $_ ? join(".", map { ord } split //, $_) : "u" } @_ }
my ($w, $l) = ("h\x{e9}\x{263a}b", "h\xe9b"); my @r;
push @r, sh(bytes::substr($w,3,1), bytes::substr($w,4,2), bytes::substr($w,1,-3), bytes::substr($w,-1), bytes::substr("\x{263a}",0,1), bytes::substr($l,1,1), bytes::substr($l,0,1));
push @r, join " ", bytes::index($w,"\x98"), bytes::index($w,"b")+1, bytes::index($w,"\x{263b}"), bytes::index($l,"b"), bytes::rindex($w,"b")+1, 1+bytes::rindex($w,"b",99), bytes::index("abcb","c",-5);
push @r, join " ", map { ord bytes::chr($_) } 65, 300, -1, 256, 70;
my $t = "h\x{263a}"; my $old = bytes::substr($t,0,1,"zz"); my %h = (k => "abxy"); bytes::substr($h{k},0,2,"XY");
push @r, "zz." . sh(bytes::substr($t,2)) . " " . sh($old) . " $h{k} " . CORE::length($h{k});
$_ = "rqs"; push @r, join " ", bytes::ord(), bytes::ord("q"), bytes::length();
my $f = \&bytes::substr; { use bytes; push @r, join " ", (defined &bytes::ord ? 1 : 0), bytes::ord("a\x{100}"), bytes::length("a\x{100}\xe9"), $f->("abc",1,1); }
print join("|", @r), "\n";
PL

# ── #5642 (s545a) — `length` and `substr` inside `use bytes` count OCTETS
# (the pragma's LEXICAL region: a block, `no bytes`, a sub defined inside it,
# an eval text at the site; `use bytes ()` loads bytes::length WITHOUT the
# pragma).  A string holding a character above 255 is measured / cut on its
# UTF-8 octets, any other string IS its octets (the #1389 gap: a string of
# characters below 256 reads as not upgraded).  Every value is perl 5.40.3's;
# all three rows FAIL on the base 98937d05 (the pragma was a no-op).
is(run_cl(<<'PL'), "undef 4 5 4 5 4 4 0|5 3 5 3 5 3 3 5 5 3|7 10 in=10 7\n", q{#5642 length under use bytes: the region, the operand rules, use bytes ()});
use bytes ();
my $w = "\x{263a}xy";
my @r;
{ use bytes;
  push @r, defined(length(undef)) ? "def" : "undef", length(3.25), length(12345);
  local $_ = "a\x{100}b";
  push @r, length, length($w), length("\x{10000}"), length("caf\xe9"), length("");
}
my $s = "a\x{2022}b";
sub outside { length $_[0] }
my @q;
{
  use bytes;
  push @q, length $s;
  { no bytes; push @q, length $s; }
  push @q, length $s, outside($s), eval 'length $s', eval q{ no bytes; length $s };
  sub inside { length $_[0] }
}
push @q, length $s, inside($s), bytes::length($s), eval 'length $s';
my $n = "na\x{ef}ve \x{263a}";
my @b = (length($n), bytes::length($n));
{ use bytes; push @b, "in=" . length($n); }
push @b, length($n);
print "@r|@q|@b\n";
PL

is(run_cl(<<'PL'), "152.186 98.226 128.162.98 97.226 186  226.128.162.98.226 233 186 226.152.186|97/90.8226.98 226.128.162/97.9786.98 98/97.8226.81 98/97.8226.9786|nb 97.226.152.186.99 5|lv 81.8226.98.33 4|for 97\n", q{#5642 substr under use bytes: octet offsets, the 4-argument and lvalue writes, a window});
my $s = "a\x{2022}b\x{263a}";
my @p;
{ use bytes;
  no warnings;
  @p = (substr($s, -2), substr($s, -4, 2), substr($s, 2, 3), substr($s, 0, 2),
        substr($s, 7, 5), substr($s, 8), substr($s, 1, -2), substr("caf\xe9", 3, 1),
        substr($s, -1), substr($s, 5));
}
my $o = join(" ", map { defined $_ ? join(".", map { ord } split //, $_) : "undef" } @p);
my @w;
for my $case ([0, 1, "Z"], [1, 3, "\x{263a}"], [4, 1, "Q"], [-1, 1, "\x{263a}"]) {
  my ($at, $l, $rep) = @$case;
  my $t = "a\x{2022}b";
  my $old;
  { use bytes; $old = substr($t, $at, $l, $rep); }
  push @w, join(".", map { ord } split //, $old) . "/" . join(".", map { ord } split //, $t);
}
my $b = "abc"; { use bytes; substr($b, 1, 1) = "\x{263a}"; }
my $v = "a\x{2022}b"; { use bytes; substr($v, 0, 1) = "Q"; substr($v, -1) .= "!"; }
my @k; { use bytes; for (substr($s, 0, 1)) { push @k, ord } }
printf "%s|%s|nb %s %d|lv %s %d|for %s\n", $o, "@w",
  join(".", map { ord } split //, $b), length($b), join(".", map { ord } split //, $v), length($v), "@k";
PL

# The JSON::PP incremental parser in CHARACTER mode (#5642's reproducer):
# incr_parse cuts the consumed text with `use bytes; substr(...)` at a BYTE
# offset and decodes the rest back with `utf8::decode($self->{incr_text})` --
# an element through a REFERENCE, which the in-place converters now receive as
# its box (it was a copy: nothing decoded, perl vivifies it too).
is(run_cl(<<'PL'), "ok 3 8226 3|4 [\"\\u263a\"] [1,2] {\"k\":\"\\u00e9\\u2022\"} [3]|1 1 1 1 2|1110\n", q{#5642 JSON::PP incr_parse in character mode; utf8::decode / encode of a deref element});
use JSON::PP;
my $T = "{ \"a\": \"1\" }\n{ \"b\": \"\x{2022}\" }\n{ \"c\": \"3\" }\n";
my @vs = eval { JSON::PP->new->incr_parse($T) };
my $one = $@ ? "died: $@" : "ok " . scalar(@vs) . " " . ord($vs[1]{b}) . " $vs[2]{c}";
my $p = JSON::PP->new->canonical->ascii;
my @o;
for my $chunk ("[\"\x{263a}\"]", "[1,", "2]", "{\"k\":\"\x{e9}\x{2022}\"} [3]") {
  $p->incr_parse($chunk);
  while (defined(my $v = $p->incr_parse)) { push @o, $p->encode($v) }
}
my $h = { t => "\xC3\xA9" }; my %g = (t => "\xC3\xA9"); my @a = ("\xC3\xA9"); my $s = "\xC3\xA9";
utf8::decode($h->{t}); utf8::decode($g{t}); utf8::decode($a[0]); utf8::decode($s);
my $e = { t => "\x{e9}" }; utf8::encode($e->{t});
my $m = {}; my %n;
utf8::decode($m->{x}); utf8::decode($n{x}); utf8::encode($m->{y});
printf "%s|%d %s|%s|%s\n", $one, scalar(@o), "@o",
  join(" ", length($h->{t}), length($g{t}), length($a[0]), length($s), length($e->{t})),
  (exists $m->{x} ? 1 : 0) . (exists $n{x} ? 1 : 0) . (exists $m->{y} ? 1 : 0) . "0";
PL

# ── #3326 (#139 part b) — PerlIO::get_layers answers the layers PCL APPLIES
# (RULED s521): the base `unix perlio`, plus `utf8` for a UTF-8 discipline;
# `:pop` takes off the top layer (`:utf8` is a flag ON perlio, so it goes with
# it), `:perlio` puts the base back; a closed or unopened handle and a
# non-handle answer the empty list; an in-memory handle is `scalar`; scalar
# context is the top layer.  Every value is perl 5.40.3's (probed); `crlf` is
# deliberately absent (PCL does not apply it, not-supported.md).
is(run_cl(<<"PL"), "fresh=unix perlio|utf8=unix perlio utf8|raw=unix perlio|f=unix perlio utf8|pop=unix|pop2=|n=0|mem=scalar|sc=perlio|re=unix perlio utf8|closed=0|nope=0|num=0|def=1\n", q{#3326 PerlIO::get_layers: the applied list, :pop and :perlio});
sub L { join " ", PerlIO::get_layers(\$_[0]) }
my \@r;
push \@r, "fresh=" . L(*STDOUT);
binmode STDOUT, ':utf8'; push \@r, "utf8=" . L(*STDOUT);
binmode STDOUT, ':raw';  push \@r, "raw=" . L(*STDOUT);
open my \$f, '>', '$dir/gl.txt' or die;
binmode \$f, ':utf8'; push \@r, "f=" . L(\$f);
binmode \$f, ':pop'; push \@r, "pop=" . L(\$f);
binmode \$f, ':pop'; push \@r, "pop2=" . L(\$f);
push \@r, "n=" . scalar(() = PerlIO::get_layers(\$f));
my \$str = "abc"; open my \$m, '<', \\\$str; push \@r, "mem=" . L(\$m);
push \@r, "sc=" . scalar(PerlIO::get_layers(*STDIN));
open my \$g, '>', '$dir/gl2.txt' or die; binmode \$g, ':utf8';
binmode \$g, ':raw';
binmode \$g, ':pop' while 1 < (() = PerlIO::get_layers(\$g, output => 1));
binmode \$g, ':perlio:utf8'; push \@r, "re=" . L(\$g);
close \$g; push \@r, "closed=" . scalar(() = PerlIO::get_layers(\$g));
push \@r, "nope=" . scalar(() = PerlIO::get_layers(*NOPE));
push \@r, "num=" . scalar(() = PerlIO::get_layers(42));
push \@r, "def=" . (defined(&PerlIO::get_layers) ? 1 : 0);
print join("|", \@r), "\\n";
PL

# ... and the reason it matters: Capture::Tiny's `_relayer` copies the
# captured handle's list onto its capture file (`:raw`, pop down to `unix`,
# re-apply the rest), and reads the capture back through it -- a `:utf8`
# STDOUT's capture is CHARACTERS (perl: len=2 ord=9786).  Before #3326 the
# list was missing, the file stayed bytes and the capture read back 4 octets.
is(run_cl(<<"PL"), "len=2 ord=9786\n", q{#3326 a re-layered capture file reads back through the copied :utf8 layer});
binmode STDOUT, ':utf8';
my \@want = PerlIO::get_layers(*STDOUT, output => 1);
open my \$c, '+>', '$dir/cap.txt' or die;
binmode \$c, ':raw';
binmode \$c, ':pop' while 1 < (() = PerlIO::get_layers(\$c, output => 1));
shift \@want;
binmode \$c, ':' . join(':', \@want);
print {\$c} "\\x{263a}\\n";
seek \$c, 0, 0;
my \$got = <\$c>;
binmode STDOUT, ':raw';
printf "len=%d ord=%d\\n", length(\$got), ord(\$got);
PL

# ── #3515 — get_layers reports the layer SPELLING binmode / open applied
# (perl 5.40.3's exact texts, probed): Encode's canonical name inside
# encoding(...), latin1 reported at all, `:pop` taking the encoding layer.
is(run_cl(<<"PL"), "u=unix perlio utf8|U=unix perlio encoding(utf-8-strict) utf8|u8=unix perlio encoding(utf8) utf8|l1=unix perlio encoding(iso-8859-1) utf8|ib=unix perlio encoding(utf-8-strict)|lp=unix perlio|two=unix perlio utf8 encoding(iso-8859-1) utf8|or=unix perlio encoding(iso-8859-1) utf8\n", q{#3515 get_layers: the layer spelling, :bytes on an encoding, :pop of an encoding, two binmodes, an open suffix});
my \@r;
for my \$p (['u', ':utf8'], ['U', ':encoding(UTF-8)'], ['u8', ':encoding(utf8)'], ['l1', ':encoding(latin1)'],
           ['ib', ':encoding(UTF-8):bytes'], ['lp', ':encoding(latin1):pop']) {
  open my \$fh, '>', '$dir/sp.txt' or die; binmode \$fh, \$p->[1];
  push \@r, "\$p->[0]=" . join(' ', PerlIO::get_layers(\$fh)); close \$fh;
}
open my \$h, '>', '$dir/sp.txt' or die; binmode \$h, ':utf8'; binmode \$h, ':encoding(latin1)';
push \@r, "two=" . join(' ', PerlIO::get_layers(\$h)); close \$h;
open \$h, '<:encoding(latin1)', '$dir/sp.txt' or die;
push \@r, "or=" . join(' ', PerlIO::get_layers(\$h)); close \$h;
print join('|', \@r), "\\n";
PL

# #4624 (s536d): MALFORMED UTF-8 through a decoding layer never loses the read.
# SBCL signals a decoding error and every reader answered it as a FAILURE --
# the record (a slurp: the whole file) was undef.  An `:encoding(UTF-8)` layer
# substitutes perl's PERLQQ text `\xHH` per bad byte and drops a character cut
# off by end of file: PCL's text is perl 5.40.3's own, on every reader
# (readline, list readline, slurp, read, getc / eof, a record $/).  The lax
# `:utf8` layer keeps every byte (perl keeps a malformed buffer PCL cannot
# represent, #1389: the row asserts what both agree on).  FAILS on 84a2e6ec.
my $bad = "$dir/bad.txt";
{
    open my $fh, '>:raw', $bad or die "open $bad: $!";
    print $fh "a\xe9b\n\xc3\x28c\n\xc0\xafd\nok\xc3\xa9\n\xf0\x9f";
    close $fh;
}
is(run_cl(<<"PL"), <<'OUT', 'malformed UTF-8 under :encoding(UTF-8) reads as perl\'s \\xHH text (#4624)');
open my \$fh, '<:encoding(UTF-8)', '$bad' or die;
my \@l = <\$fh>; close \$fh;
print "lines=", scalar(\@l), "\\n";
print "len=", length(\$_), " ords=", join(",", map { sprintf "%X", ord } split //, \$_), "\\n" for \@l;
open \$fh, '<:encoding(UTF-8)', '$bad' or die;
my \$n = read(\$fh, my \$buf, 100); close \$fh;
open \$fh, '<:encoding(UTF-8)', '$bad' or die;
my \$c = 0; until (eof(\$fh)) { getc(\$fh); \$c++ } close \$fh;
open \$fh, '<', '$bad' or die; binmode \$fh, ':encoding(UTF-8)';
my \$s = do { local \$/; <\$fh> }; close \$fh;
open \$fh, '<:encoding(UTF-8)', '$bad' or die;
my \@r = do { local \$/ = \\5; <\$fh> }; close \$fh;
print "read=\$n getc=\$c slurp=", length(\$s), " rec=", scalar(\@r), "\\n";
PL
lines=4
len=7 ords=61,5C,78,45,39,62,A
len=7 ords=5C,78,43,33,28,63,A
len=10 ords=5C,78,43,30,5C,78,41,46,64,A
len=4 ords=6F,6B,E9,A
read=28 getc=28 slurp=28 rec=6
OUT
is(run_cl(<<"PL"), "def=1 head=a tail=1\nlines=5\n",'malformed UTF-8 under the lax :utf8 layer is never lost (#4624)');
open my \$fh, '<:utf8', '$bad' or die;
my \$s = do { local \$/; <\$fh> }; close \$fh;
print "def=", (defined \$s ? 1 : 0), " head=", substr(\$s, 0, 1), " tail=", (\$s =~ /\\nok/ ? 1 : 0), "\\n";
open \$fh, '<:utf8', '$bad' or die; my \@l = <\$fh>; close \$fh;
print "lines=", scalar(\@l), "\\n";
PL

# ── #6240 (s550b) — an in-memory handle HAS LAYERS: its scalar holds OCTETS,
# and the layer from the open mode, a binmode or `use open` encodes on the way
# in and decodes on the way out, exactly as on a file; a raw handle given a
# wide string writes its whole UTF-8 and warns `Wide character`; tell / seek
# count octets; sysread / syswrite there are undef with $! = EBADF (it has no
# descriptor).  Every value perl 5.40.3's (probed).  Inverse: the base stored
# CHARACTERS (`enc=2665`), never warned, decoded nothing (`list3=c3 a9 ..`) and
# wrote through syswrite.
is(run_cl(<<'PL'), 'enc=e2 99 a5|meth=e2 82 ac|raw=61 c3 a9 e2 80 99[Wide character in print]|oct=61 e9|say=e2 80 99 0a e9[Wide character in say]|bin=e9 c3 a9 e9|app4=c3 a9 c3 a9|tell3=5a a9 78|u16=41 00 e9 00|dbl=22 c3 a2 c2 82 c2 ac 22|sysundef9=|scalar,encoding(utf-8-strict),utf8=' . "\n", q{#6240 an in-memory handle encodes through its layer: open mode, IO::Handle, a raw wide print warns, binmode mid-stream, append, tell, UTF-16, syswrite, get_layers});
sub hx { join " ", map { sprintf "%02x", ord } split //, $_[0] }
my $w = ""; $SIG{__WARN__} = sub { $w .= ($_[0] =~ /^(Wide character in \w+)/ ? "[$1]" : "[other: $_[0]]") };
my @r;
sub row { push @r, "$_[0]=" . hx($_[1]) . $w; $w = "" }
{ open my $fh, ">:encoding(utf8)", \(my $o = "") or die; print $fh "\x{2665}"; close $fh; row("enc", $o) }
{ require IO::Handle; open my $fh, ">:utf8", \(my $o = "") or die; $fh->print("\x{20ac}"); close $fh; row("meth", $o) }
{ open my $fh, ">", \(my $o = "") or die; print $fh "a\x{e9}\x{2019}"; close $fh; row("raw", $o) }
{ open my $fh, ">", \(my $o = "") or die; print $fh "a\x{e9}"; close $fh; row("oct", $o) }
{ use feature 'say'; open my $fh, ">", \(my $o = "") or die; say $fh "\x{2019}"; printf $fh "%s", "\x{e9}"; close $fh; row("say", $o) }
{ open my $fh, ">", \(my $o = "") or die; print $fh "\x{e9}"; binmode $fh, ":utf8"; print $fh "\x{e9}"; binmode $fh; print $fh "\x{e9}"; close $fh; row("bin", $o) }
{ my $o = "\xc3\xa9"; open my $fh, ">>:encoding(UTF-8)", \$o or die; print $fh "\x{e9}"; close $fh; row("app" . length($o), $o) }
{ open my $fh, ">:utf8", \(my $o = "") or die; print $fh "\x{e9}x"; my $t = tell $fh; seek $fh, 0, 0; print $fh "Z"; close $fh; row("tell$t", $o) }
{ open my $fh, ">:encoding(UTF-16LE)", \(my $o = "") or die; print $fh "A\x{e9}"; close $fh; row("u16", $o) }
{ my $e = "\x{20ac}"; utf8::encode(my $b = $e); open my $fh, ">:utf8", \(my $o = "") or die; print $fh qq{"$b"}; close $fh; row("dbl", $o) }
{ open my $fh, ">", \(my $o = "") or die; my $n = syswrite $fh, "abc"; row("sys" . (defined $n ? $n : "undef") . ($!+0), $o) }
{ open my $fh, ">:encoding(UTF-8)", \(my $o = "") or die; row(join(",", PerlIO::get_layers($fh)), "") }
print join("|", @r), "\n";
PL
is(run_cl(<<'PL'), 'list3=e9 0a 2019 0a 6c 61 73 74|getc=e9 2019 7a tell=2,5 eof=0|bin=e9 0a|raw=c3 a9 0a|read2=61 e9/62 63|rw=c3 a9 63 64 65 66/63 64 65 66|u16=41 e9|sysr=undef' . "\n", q{#6240 an in-memory handle decodes through its layer: readline list, getc / tell / eof, binmode, :raw, read, +<, UTF-16, sysread});
sub hx { join " ", map { sprintf "%02x", ord } split //, $_[0] }
my @r;
{ my $o = "\xc3\xa9\n\xe2\x80\x99\nlast"; open my $fh, "<:encoding(UTF-8)", \$o or die; my @l = <$fh>; push @r, "list" . scalar(@l) . "=" . hx(join "", @l) }
{ my $o = "\xc3\xa9\xe2\x80\x99z"; open my $fh, "<:utf8", \$o or die; my $c = getc $fh; my $t = tell $fh; my $c2 = getc $fh; my $t2 = tell $fh; my $e = eof($fh) ? 1 : 0; my $c3 = getc $fh; push @r, "getc=" . hx("$c$c2$c3") . " tell=$t,$t2 eof=$e" }
{ my $o = "\xc3\xa9\n"; open my $fh, "<", \$o or die; binmode $fh, ":utf8"; my $l = <$fh>; push @r, "bin=" . hx($l) }
{ my $o = "\xc3\xa9\n"; open my $fh, "<:raw", \$o or die; my $l = <$fh>; push @r, "raw=" . hx($l) }
{ my $o = "a\xc3\xa9bc"; open my $fh, "<:utf8", \$o or die; my $n = read($fh, my $buf, 2); local $/; my $rest = <$fh>; push @r, "read$n=" . hx($buf) . "/" . hx($rest) }
{ my $o = "abcdef"; open my $fh, "+<:utf8", \$o or die; print $fh "\x{e9}"; my $l = <$fh>; close $fh; push @r, "rw=" . hx($o) . "/" . hx($l) }
{ my $o = "A\x00\xe9\x00"; open my $fh, "<:encoding(UTF-16LE)", \$o or die; local $/; my $s = <$fh>; push @r, "u16=" . hx($s) }
{ my $o = "x\xc3\xa9y"; open my $fh, "<", \$o or die; my $n = sysread $fh, my $b, 2; push @r, "sysr=" . (defined $n ? $n : "undef") }
print join("|", @r), "\n";
PL

done_testing();
