#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# glob-defined-01.t -- a glob is looked up, never created, by `defined` and
# by a handle read (tasks #4301, #1423; s532c, the board hunts).
#
# #4301: `defined *{EXPR}` asks whether the glob EXISTS -- perl's rv2gv under
# `defined` creates nothing (OPpDONT_INIT_GV).  PCL lowered it to
# `(p-defined (p-dynamic-typeglob EXPR))`, which MAKES a glob, so the answer
# was always 1 -- Template::Plugin::Procedural installs its proxy's `new`
# only `unless defined *{"${proxy}::new"}`, so every procedural plugin died
# "Can't locate object method new" (Template-Toolkit t/proc.t, 4 rows).
# #1423 (the read half): a GLOB designator `\*DATA` resolved by NAME across
# every package's handles, so a program that loads a module with an
# `__END__` section read the MODULE's DATA (TT t/filter.t read one newline
# and planned 4 tests where perl plans 164).
# Perl ($^X) is the oracle at test time; rows 1-3 FAIL on ce665621, row 4
# (#4623) on c8886b61.  The LAST row (#3101, s548a: `defined &NAME` of an
# IMPORTED sub, one predicate for the literal and the symbolic path) FAILS on
# 74de43a1.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt      = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

my $workdir = tempdir(CLEANUP => 1);

sub both {
    my ($tag, $body, $stdin) = @_;
    my $in = defined $stdin ? " < $stdin" : "";
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $perl = `cd $workdir && $^X $src$in 2>&1`;
    my $cl_code = `cd $workdir && $pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    my $pcl = `cd $workdir && sbcl @sbcl_rt --load $cl_file$in 2>&1`;
    $pcl =~ s/^;.*\n//gm;
    $pcl =~ s/^PCL Runtime loaded\n//gm;
    $pcl =~ s/^\s*\n//gm;
    return ($perl, $pcl);
}

# #4301: sixteen spellings; 01-05 / 09-12 / 14-15 exist, 06 / 07 / 13 do not,
# 08 says the probe did not create the package, 16 is strict-refs.
my ($perl, $pcl) = both('defined', <<'PL');
no strict 'refs';
sub d { $_[0] ? "def" : "undef" }
our @arr = (1); our %hh = (a => 1); our $sc = 1;
sub real { 1 }
print "01 ", d(defined *{"main::STDOUT"}), "\n";
print "02 ", d(defined *{"main::arr"}), "\n";
print "03 ", d(defined *{"main::hh"}), "\n";
print "04 ", d(defined *{"main::sc"}), "\n";
print "05 ", d(defined *{"main::real"}), "\n";
print "06 ", d(defined *{"main::nothere"}), "\n";
print "07 ", d(defined *{"Nope::Pkg::x"}), "\n";
print "08 ", (%{"Nope::Pkg::"} ? "stash" : "nostash"), "\n";
my $g = \*FOO;
print "09 ", d(defined *$g), "\n";
open my $fh, '<', $0 or die;
print "10 ", d(defined *$fh), "\n";
*{"main::viaglob"} = sub { 2 };
print "11 ", d(defined *{"main::viaglob"}), "\n";
package Bar;
our $bx = 3;
print "12 ", main::d(defined *{"bx"}), "\n";
print "13 ", main::d(defined *{"by"}), "\n";
package main;
my $n = "arr";
print "14 ", d(defined(*{"main::$n"})), "\n";
print "15 ", d(defined *{"real"}), "\n";
my $ok = eval { use strict 'refs'; my $s = "main::real"; defined *{$s} } ? "ok" : "died";
print "16 $ok\n";
# Template::Plugin::Procedural's proxy install, in miniature.
my $proxy = "Proxy::X";
unless (defined(*{ $proxy . "::new" })) {
  *{ $proxy . "::new" } = sub { my $this; bless \$this, $_[0] };
}
print "17 ", ref(Proxy::X->new), "\n";
PL
is($pcl, $perl, 'defined *{EXPR}: an existing glob is defined, a missing one is not and is not created');

# #4301: the MAGICAL names main:: holds from the outset (perl's GV_ADDMG) --
# t/op/magic.t's "*X appears to be defined at the outset" list -- and the
# same names qualified with another package, which are not.
($perl, $pcl) = both('magical', <<'PL');
no strict 'refs';
my @r;
for (qw(SIG ^OPEN ^TAINT ^UNICODE ^UTF8LOCALE ^WARNING_BITS 1 2 9 42 & ` ' ? ! _ - [ ^ ~ = % . ( ) < > \ / $ | + ; ]
        ^A ^C ^E ^H ^L ^N ^S ^T ^V ^W ^UTF8CACHE ::12345 main::98732 ^LAST_FH
        # * { } ^B ^G ^J ^Q 00 01 ARGVOUT EXPORT VERSION ^RE_TRIE_MAXBUF ^FOO ENV INC ARGV STDIN ISA)) {
  my $v = $_;
  $v =~ s/^\^(?=.)// and substr($v, 0, 1) = chr(ord(substr($v, 0, 1)) - 64);
  push @r, "$_=" . (defined *{$v} ? 1 : 0);
}
print "@r\n";
package Foo;
@r = ();
push @r, "$_=" . (defined *{$_} ? 1 : 0), "Foo::$_=" . (defined *{"Foo::$_"} ? 1 : 0) for qw(1 & SIG STDOUT ISA ARGVOUT);
print "@r\n";
PL
is($pcl, $perl, 'defined *{EXPR}: the magical main:: names exist from the outset, a package-qualified twin does not');

# #1423 (read half): `\*DATA` in main is main's DATA, not a module's.
mkdir "$workdir/lib" or die;
open(my $m, '>', "$workdir/lib/FooEnd.pm") or die;
print {$m} "package FooEnd;\nsub x { 1 }\n1;\n__END__\n\n=head1 NAME\n\nFooEnd\n\n=cut\n";
close $m;
($perl, $pcl) = both('data', <<'PL');
use lib 'lib';
use FooEnd;
{ my $s = \*DATA; local $/; my $x = <$s>; print "A ", length($x // q{}), "\n"; }
package main;
print "B ", scalar(<DATA>) // 'undef', "\n";
__DATA__
hello world
second line
PL
is($pcl, $perl, '\*DATA resolves to the glob\'s own package, not a loaded module\'s DATA');

# #4623 (s532c's own regression, the round board): #1423's own-package-first
# read must NOT apply to main's standard handles.  A glob assignment
# (`*STDIN = *STDIN`, Capture::Tiny's `local *STDIN = *CT_ORIG_STDIN`) leaves a
# copy of the IO under main's same-named symbol, which `local *STDIN` neither
# saves nor restores; read first, `fileno(\*STDIN)` answered 0 inside a later
# `local *STDIN` and Capture-Tiny's four tied-STDIN files stopped with no plan.
# STDIN comes from /dev/null so the answer does not depend on the harness.
($perl, $pcl) = both('stdglob', <<'PL', '/dev/null');
sub fd { my $f = fileno($_[0]); defined $f ? $f : "undef" }
my @r;
*STDIN = *STDIN;
{ local *STDIN; push @r, "a=" . fd(\*STDIN); }
push @r, "b=" . fd(\*STDIN);
{ local *O = *STDIN; { local *STDIN = *O; push @r, "c=" . fd(\*STDIN); } }
{ local *STDIN; push @r, "d=" . fd(\*STDIN) . "/" . fd(*STDIN); }
*STDOUT = *STDOUT;
{ local *STDOUT; push @r, "e=" . fd(\*STDOUT); }
push @r, "f=" . fd(\*STDOUT) . "/" . fd(\*STDERR);
print "@r\n";
PL
is($pcl, $perl, 'a standard handle\'s glob reads its own IO inside a later `local`, never a glob-assignment copy');

# s543n -- WHICH GLOB A HANDLE NAME DENOTES, one rule for every spelling
# (%p-handle-key; ir-spec 7.5): qualified = its package, `::` = main,
# unqualified = the current package except the names forced into main.
# #1423: `open(*Foo::STDOUT, ...)` CLOSED the real STDOUT (the resolver found
# main's by the short name), so everything after it was lost, exit 0.
($perl, $pcl) = both('foostd', <<'PL', '/dev/null');
my $D = "/tmp/pcl-gd-$$"; mkdir $D;
sub rd { open my $i, '<', $_[0] or return "none"; local $/; my $c = <$i>; close $i; $c =~ s/\n/|/g; $c }
print "00 start\n";
open(*Foo::STDOUT, '>', "$D/o") or die "o: $!";
print "01 real\n";
print {*Foo::STDOUT} "a\n";
print Foo::STDOUT "b\n";
{ package Foo; print STDOUT "02 Foo's unqualified STDOUT is main's\n"; print Foo::STDOUT "c\n"; }
close *Foo::STDOUT;
print "03 fileno=", fileno(STDOUT), " file=", rd("$D/o"), "\n";
open(*Foo::STDERR, '>', "$D/e") or die; print {*Foo::STDERR} "e\n"; close *Foo::STDERR;
print "04 file=", rd("$D/e"), "\n";
open my $w, '>', "$D/i" or die; print $w "in1\n"; close $w;
open(*Foo::STDIN, '<', "$D/i") or die; my $l = readline(*Foo::STDIN); chomp $l;
print "05 $l fileno(STDIN)=", fileno(STDIN), " real=", (defined(scalar <STDIN>) ? "read" : "undef"), "\n";
my $g = \*Foo::STDOUT; open($g, '>', "$D/r") or die; print $g "r\n"; close $g;
my $s = "Foo::STDOUT"; open($s, '>', "$D/s") or die; print {"Foo::STDOUT"} "s\n"; close $s;
print "06 ", rd("$D/r"), " ", rd("$D/s"), "\n";
system("rm", "-rf", $D);
print "07 end\n";
PL
is($pcl, $perl, '#1423: *Foo::STDOUT / *Foo::STDERR / *Foo::STDIN are Foo\'s own globs; the real handles are untouched');

# #4844: a LEADING `::` is main in every slot and every package (`<::H>` globbed
# the pattern "::H", `readline(::H)` read nothing); `main::FH` written in
# another package is main's FH (it was re-homed in the current package).
($perl, $pcl) = both('colon', <<'PL');
my $D = "/tmp/pcl-gc-$$"; mkdir $D;
sub rd { open my $i, '<', $_[0] or return "none"; local $/; my $c = <$i>; close $i; $c =~ s/\n/|/g; $c }
open my $w, '>', "$D/in" or die; print $w "x\ny\nz\n"; close $w;
open(::H, '<', "$D/in") or die; my $a = <::H>; chomp $a; my @r = <::H>; print "01 $a n=", scalar(@r), "\n"; close ::H;
open(H2, '<', "$D/in") or die; my $b = readline(::H2); chomp $b; print "02 $b eof=", (eof(::H2) ? 1 : 0), "\n";
my $c = 0; while (<::H2>) { $c++ } print "03 while n=$c\n"; close ::H2;
open(MF, '>', "$D/o") or die;
{ package Foo; print main::MF "m\n"; print ::MF "n\n"; open(::G, '<', "$D/in") or die; }
close MF; print "04 ", rd("$D/o"), "\n";
my $g = <G>; chomp $g; print "05 $g\n";
{ package Foo; my $g3 = <::G>; chomp $g3; print "06 $g3 eof=", (eof(::G) ? 1 : 0), "\n"; close ::G; }
{ package Bar; open(main::BF, '<', "$D/in") or die; }
my $bf = <BF>; chomp $bf; print "07 $bf\n"; close BF;
my @gl = <Foo::*.pm>; print "08 glob n=", scalar(@gl), "\n";
system("rm", "-rf", $D);
PL
is($pcl, $perl, '#4844: `::H` and `main::H` name main\'s handle from every package and slot; `<Foo::*.pm>` still globs');

# #5081 and the symbolic half: a handle NAME string is the glob of ITS package
# (unqualified: the package in effect), created in the stash -- `defined *{$n}`
# is true after `open($n, ...)` / `select $n` -- and another package's handle of
# the same short name is never found (`\*FH` in package Q is Q's, not main's).
($perl, $pcl) = both('symname', <<'PL');
no strict 'refs';
my $D = "/tmp/pcl-gs-$$"; mkdir $D;
open my $w, '>', "$D/in" or die; print $w "x\ny\n"; close $w;
open(FH, '<', "$D/in") or die;
{ package Q; print "01 Q FH=", (defined(readline(FH)) ? "read" : "undef"), " \\*FH=", (defined(readline(\*FH)) ? "read" : "undef"), "\n"; }
my $m = <FH>; chomp $m; print "02 main FH=$m\n"; close FH;
my $n = "Foo::SYM"; open($n, '<', "$D/in") or die; my $s = <Foo::SYM>; chomp $s; print "03 $s\n"; close $n;
print "03b closed ", (defined *{"Foo::SYM"} ? "def" : "undef"), " ", (defined(fileno($n)) ? "open" : "shut"), "\n";
my $p = "PLAIN"; open($p, '<', "$D/in") or die;
{ package Q; print "04 Q PLAIN=", (defined(readline(PLAIN)) ? "read" : "undef"), "\n"; }
my $pl = <PLAIN>; chomp $pl; print "05 $pl\n"; close PLAIN;
my $g = "SYM000"; print "06 ", (defined *{$g} ? "def" : "undef");
select select $g; print " ", (defined *{$g} ? "def" : "undef");
$g++; print " ", (defined *{$g} ? "def" : "undef");
open($g, ">&STDOUT") or die; print " ", (defined *{$g} ? "def" : "undef"), "\n"; close $g;
open(Foo::OUT, '>', "$D/o") or die; my $old = select(Foo::OUT); print "selected\n"; select($old); close Foo::OUT;
print "07 $old ", (-s "$D/o"), "\n";
my $dn = "DH8"; opendir($dn, $D) or die; my @dd = sort grep { !/^\./ } readdir DH8; closedir($dn) or die "cd";
print "08 dir @dd\n";
system("rm", "-rf", $D);
PL
is($pcl, $perl, '#5081: a symbolic handle name is its package\'s glob, vivified by open and select; no cross-package match');

# #5797 (s544b) -- A GLOB ASSIGNMENT CARRIES THE IO SLOT, of main's standard
# handles too: `local *STDOUT = $fh` / `= *OUT` / `= \*OUT` makes a bare print,
# printf, every spelling of STDOUT and warn (for STDERR) reach the new stream,
# and the block's end -- a die through it included -- gives the old one back.
# PCL kept the alias under main's own `stdout' symbol (the glob / method
# spellings missed it), the default output in *standard-output* (a second copy
# the alias never wrote) and restored nothing.  Every capture is read back from
# the in-memory buffer; the report is the one line at the end.
($perl, $pcl) = both('stdalias', <<'PL', '/dev/null');
my @r;
{ open my $fh, '>', \my $b or die; local *STDOUT = $fh;
  print "bare\n"; printf "%s\n", "pf"; print STDOUT "ex\n"; print {*STDOUT} "gv\n";
  print {\*STDOUT} "gr\n"; STDOUT->print("m\n"); push @r, "f=" . fileno(STDOUT);
  close $fh; push @r, "1=[$b]"; }
print "after-1\n";
{ open my $fh, '>', \my $b or die; local *STDERR = $fh; warn "w\n"; print STDERR "e\n"; close $fh; push @r, "2=[$b]"; }
{ open OUT, '>', \my $b or die; local *STDOUT = *OUT; print "glob\n"; close OUT; push @r, "3=[$b]"; }
{ open OUT2, '>', \my $b or die; local *STDOUT = \*OUT2; print "gref\n"; close OUT2; push @r, "4=[$b]"; }
{ open my $fh, '>', \my $b or die; local *STDOUT = local *STDERR = $fh; print "o\n"; warn "w\n"; close $fh; push @r, "5=[$b]"; }
{ my $b = ''; open my $fh, '>', \$b or die; eval { local *STDOUT = $fh; print "in eval\n"; die "x\n" }; print "after-die\n"; push @r, "6=[$b]"; }
package Foo;
{ open my $fh, '>', \my $b or die; local *STDOUT = $fh; print "foo\n"; push @r, "7=[$b]"; }
package main;
s/\n/|/g for @r;
print "@r\n";
PL
is($pcl, $perl, '#5797: local *STDOUT / *STDERR = a handle, a glob or a glob ref redirects every spelling and warn, and is restored');

# #5797: a glob alias is a PERL handle, not descriptor 1 -- `*STDOUT = $fh` (a
# FILE, no `local`) sends the program's print to the file while a child still
# writes to descriptor 1, what was printed before the alias still comes out, a
# `close STDOUT` through the alias closes the aliased handle, `undef *STDOUT`
# leaves it with no IO, and `*STDIN = $fh` is read by every STDIN spelling but
# not by `<>` (descriptor 0).
($perl, $pcl) = both('stdalias2', <<'PL', '/dev/null');
my $D = "/tmp/pcl-gd-a-$$"; mkdir $D;
sub rd { open my $i, '<', $_[0] or return "none"; local $/; my $c = <$i> // ''; close $i; $c =~ s/\n/|/g; $c }
my @r;
$| = 1;
print "before\n";
open my $save, '>&', \*STDOUT or die;
open my $fh, '>', "$D/o" or die;
*STDOUT = $fh;
print "to file\n";
system "echo child";
push @r, "fn=" . (fileno(STDOUT) == fileno($fh) ? "same" : "diff");
close $fh;
*STDOUT = $save;
push @r, "file=" . rd("$D/o");
{ open my $g, '>', "$D/c" or die; local *STDOUT = $g; print "x\n"; close STDOUT; push @r, "c=" . (defined fileno($g) ? "open" : "closed") . "/" . rd("$D/c"); }
{ open my $h, '>', \my $b or die; local *STDOUT = $h; print "a\n"; undef *STDOUT; my $p = print STDOUT "b\n"; push @r, "u=" . ($p ? 1 : 0) . "[$b]"; }
print "after-undef\n";
my $data = "l1\nl2\n"; open my $in, '<', \$data or die;
{ local *STDIN = $in; my $a = <STDIN>; my $c = readline(*STDIN); my $d = <>; chomp($a, $c);
  push @r, "in=$a/$c/" . (defined $d ? "line" : "undef"); }
push @r, "stdin-after=" . (defined(scalar <STDIN>) ? "line" : "undef");
system("rm", "-rf", $D);
s/\n/|/g for @r;
print "@r\n";
PL
is($pcl, $perl, '#5797: *STDOUT = $fh moves print, not descriptor 1; close / undef through the alias; *STDIN = $fh is not <>');

# #3101 (s548a): `defined &NAME` asks what a CALL finds -- ONE predicate for
# the literal and the symbolic spelling.  An import that copies the function
# (File::Spec::Functions' @EXPORT, which has no `import` of its own) recorded
# nothing, and the literal spelling demanded the record: `defined &catfile`
# was false while `catfile(...)` ran.  The rest are the breaking shapes: a
# forward declaration, `undef &f`, a constant, a sub defined later (true at
# run time, false in a BEGIN above it), a name nobody defines (`use subs` is
# a listed divergence: not-supported.md, live symbol-table hashes).  Line 1
# FAILS on 74de43a1.
{
    open(my $m, '>', "$workdir/SrcExp.pm") or die;
    print {$m} <<'PM';
package SrcExp; use strict; require Exporter; our @ISA = ('Exporter'); our @EXPORT = qw(named closed);
sub named { "named" }
for my $m (qw(closed)) { no strict 'refs'; *{$m} = sub { "closure-$m" } }
1;
PM
    close $m;
    my ($perl, $pcl) = both('defimported', <<'PL');
use lib '.';
no strict 'refs';
sub d { join "", map { $_ ? "d" : "u" } @_ }
use File::Spec::Functions qw(catfile canonpath);
print "1 ", d(defined &catfile, defined &main::catfile, defined(&main::canonpath), defined &{"main::catfile"}), " ", catfile("a", "b"), "\n";
use SrcExp;
print "2 ", d(defined &named, defined &main::closed, defined &{"main::named"}), " ", (\&main::named == \&SrcExp::named ? "same" : "diff"), "\n";
sub h; sub gone { 1 } undef &gone;
print "3 ", d(defined &h, defined &gone, defined &{"main::h"}, defined &{"gone"}), d(exists &h, exists &gone), "\n";
use constant KONST => 5;
print "4 ", d(defined &KONST, defined &later, defined &{"main::later"}, defined &main::explain, defined &{"main::explain"}), "\n";
BEGIN { print "5 ", d(defined &later, defined &early), "\n" }
sub early { 1 } sub later { 1 }
PL
    is($pcl, $perl, '#3101: defined &NAME of an imported sub is true, literal and symbolic alike; stubs, undef &f and BEGIN-before stay false');
}

# A GLOB AS CODE, and the VALUE of a glob assignment (#7440 + #7004, s555f): a
# typeglob value called through a reference call runs its CODE slot, and
# `*x = RHS` answers the glob (true, callable).  On the base every call dies
# "Undefined subroutine &*main::z" and every assignment's value is empty.
{
    ($perl, $pcl) = both('globcode', <<'PL');
no strict; no warnings;
sub t { my ($n, $c) = @_; my @r = eval { $c->() }; my $e = $@; $e =~ s/ at .*//s; print "$n: ", ($e ne '' ? "DIED $e" : join('|', map { $_ // 'undef' } @r)), "\n" }
sub z { "z(@_)" } my $r = *z; my $g = \*z;
t arrow => sub { $r->(2) }; t amp => sub { (&$r(2), &{*z}(3), *z->(4), $$g->(5)) }; t cur => sub { sub { &$r }->(8, 9) };
t gref => sub { $g->(7) }; t gref2 => sub { &$g(7) }; t defined => sub { map { $_ ? 1 : 0 } defined &$r, exists &$r, \&$r == \&z };
t goto => sub { (sub { goto &$r }->(4), sub { goto &{ $_[0] ? *z : *t } }->(5)) };
t none => sub { my $n = *nosub; defined &$n ? "def" : $n->(1) }; { package A; sub AUTOLOAD { "auto $AUTOLOAD(@_)" } } t auto => sub { my $n = *A::zz; $n->(1) };
t elem => sub { my %h = (g => *z); my @a = (*z); ($h{g}->(1), $a[0]->(2)) };
{ use strict; my $s = *z; t strict => sub { ($s->(1), &$s(2)) } }
sub f { *{"main::y"} = sub { "y(@_)" } } t last => sub { f()->(1) }; sub ra { return *{"main::w8"} = [1, 2] } t aref => sub { my @l = ra(); (scalar(@l), "$l[0]", scalar @w8) };
t val => sub { my $q = (*w2 = sub { 1 }); my $s = (*{"P::q"} = \"s"); my $h = \*w9; my $x = (*$h = sub { 2 }); (ref(\$q), "$q", "$s", "$x") };
t false => sub { *{"K::a"} = sub { 1 } or die "false\n"; my $r = (*{"K::b"} = sub { 2 }); ($r ? "true $r" : "false") };
t and => sub { my $n = 0; for my $i (1 .. 3) { *{"main::k$i"} = \&z and next; $n++ } $n };
t local => sub { my $o = *z; local *z = sub { "loc(@_)" }; (*z->(1), $o->(1)) };
{ package CDI; sub mk { my ($c, $a, $d) = @_; my $w = ref $c || $c;
    my $acc = sub { my $wc = ref $_[0] || $_[0]; return $wc->mk($a)->(@_) if @_ > 1 && $wc ne $w; $d = $_[1] if @_ > 1; $d };
    *{$w . "::_${a}_accessor"} = $acc; *{$w . "::$a"} = $acc } }
{ package KID; our @ISA = 'CDI' } t cdi => sub { CDI->mk(foo => 1); (CDI->foo, KID->foo, KID->foo(5), CDI->foo, KID->foo) };
PL
    is($pcl, $perl, '#7440 #7004: a typeglob value is called through its CODE slot; a glob assignment answers the glob');
}

done_testing();
