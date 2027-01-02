#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# caller-fidelity-01.t -- s539d, task #233 tier 1 + #1361: what `caller`
# answers, read from the call-frame stack (cl/pcl-runtime.lisp, "THE
# CALL-FRAME STACK"; docs/caller-implementation.md).
#
#   * the FIELD SHAPES -- `caller' with no argument is three fields, caller(N)
#     eleven, the sub name / hasargs / wantarray fields, the empty list past
#     the outermost frame (every build);
#   * an ANONYMOUS sub whose body reads `caller' is a frame, named by
#     set_subname when it was renamed (every build);
#   * `# line N "FILE"' moves __LINE__ / __FILE__ / a die's location (every
#     build);
#   * the FILE and LINE of a frame's call site are perl's in the DEFAULT build
#     (s543a: `line-track' is on by default, and `PCL_OPT=none' keeps it) --
#     and Carp's messages built from them; `PCL_OPT=-line-track', the A/B
#     switch, still answers the placeholder `-' line 0 (one row each);
#   * the emission rows: the default build and `none' write the location
#     registers, `-line-track' writes none, and only an anonymous sub that
#     reads a frame carries :frame (its cost, +3.5 ns per call, is in
#     p-anon-sub's docstring);
#   * the package a qualified-name sub's CODE runs in (s548a, #4941): the
#     package it was compiled in, never the package of its name.
#   * a statement of a BLOCK INSIDE A LITERAL is at its line in the FILE, and
#     what follows the literal is at its statement's line (s557x, #9200).
#
# Every expectation is the live `perl' 5.40.3 answer (probed s539d); a
# program that needs its own file name compares against $0.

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

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 19;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub transpile { my ($code, $env) = @_; PCLCore::transpile(($env // '') . "$pl2cl " . write_pl($code)) }

# PCL_OPT reaches the RUN as well as the transpile (a module the run loads is
# transpiled by a child pl2cl).  opt => SETTING is that PCL_OPT (the default
# build when absent).
sub run_cl {
    my ($code, %opt) = @_;
    my $env = defined $opt{opt} ? "PCL_OPT=$opt{opt} " : '';
    my $cl_code = transpile($code, $env);
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `$env sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# -- 1. The field shapes (every build). ---------------------------------------
is(run_cl(<<'PL'), <<'OUT', 'caller: 3 fields without EXPR, 11 for caller(N), sub name / hasargs / wantarray, empty past the top');
sub show { join "|", map { defined $_ ? $_ : 'U' } @_ }
sub f0 { my @c = caller; print "a ", scalar(@c), " $c[0]\n"; my $p = caller; print "b $p\n" }
f0();
package Q; main::f0(); package main;
sub f2 { my @c = caller(0); print "c ", scalar(@c), " ", show(@c[0,3,4,5,6,7]), "\n" }
f2(); my @l = f2(); my $s = f2();
sub f3 { my @c = caller(1); print "d ", show(@c[0,3]), "\n" } sub f4 { f3() } f4();
sub top { my @c = caller(5); print "e ", scalar(@c), "\n"; my @n = caller(-1); print "f ", scalar(@n), "\n" } top();
my @t = caller; print "g ", scalar(@t), "\n";
sub g1 { goto &f2 } g1();
sub rec { my $n = shift; return rec($n - 1) if $n; my $d = 0; $d++ while caller($d); $d } print "h ", rec(300), "\n";
sub ha { my @c = caller(0); print "i ", ($c[4] ? 1 : 0), "\n" } sub hb { &ha; ha(); &hc } sub hc { &ha } hb();
PL
a 3 main
b main
a 3 Q
b Q
c 11 main|main::f2|1|U|U|U
c 11 main|main::f2|1|1|U|U
c 11 main|main::f2|1||U|U
d main|main::f4
e 0
f 0
g 0
c 11 main|main::f2|1|U|U|U
h 301
i 0
i 1
i 0
OUT

# -- 2. An anonymous sub that reads caller is a frame (every build). ---------
is(run_cl(<<'PL'), <<'OUT', 'an anonymous sub reading caller is a frame: PKG::__ANON__, a set_subname name, its context');
use Sub::Util qw(set_subname);
my $an = sub { my @c = caller(0); print "a $c[0] $c[3] $c[4]\n" }; $an->();
package P; my $pa = sub { (caller(0))[3] }; package main; print "b ", $pa->(), "\n";
my $r = set_subname "Foo::bar" => sub { (caller(0))[3] }; print "c ", $r->(), "\n";
sub named { my $x = sub { my @c = caller(1); $c[3] }; $x->() } print "d ", named(), "\n";
my $plain = sub { $_[0] + 1 }; print "e ", $plain->(1), "\n";
my @w = map { my $k = $_; sub { my @c = caller(0); $c[5] ? "L$k" : "S$k" } } 1 .. 2;
my @lst = $w[0]->(); my $sc = $w[1]->(); print "f @lst $sc\n";
PL
a main main::__ANON__ 1
b P::__ANON__
c Foo::bar
d main::named
e 2
f L1 S2
OUT

# -- 3. `# line' directives (every build). ------------------------------------
is(run_cl(<<'PL'), <<'OUT', '# line N "FILE" moves __LINE__, __FILE__ and die / warn locations, in a string eval too');
print "a ", __LINE__, " ", (__FILE__ eq $0 ? "F" : __FILE__), "\n";
# line 100 "foo.pl"
print "b ", __LINE__, " ", __FILE__, "\n";
eval { die "x" }; print "c $@";
#line 200
print "d ", __LINE__, " ", __FILE__, "\n";
my $r = eval "\n# line 50 \"tpl.tt\"\ndie 'z'"; print "e $@";
# line 7 "bar.pl"
eval { die "y" }; print "f $@";
local $SIG{__WARN__} = sub { print "g $_[0]" }; warn "w";
PL
a 1 F
b 100 foo.pl
c x at foo.pl line 101.
d 200 foo.pl
e z at tpl.tt line 50.
f y at bar.pl line 7.
g w at bar.pl line 8.
OUT

# -- 4. File and line of the call site, default build (s543a). ----------------
my $where = <<'PL';
sub fl { my ($f, $l) = @_; ($f eq $0 ? "F" : $f) . " $l" }
sub f0 { my @c = caller; print "a ", fl(@c[1,2]), "\n" }
f0();
sub f2 { my @c = caller(0); print "b ", fl(@c[1,2]), " $c[3]\n" }
f2();
sub g1 { goto &f2 } g1();
eval 'f2(); 1' or die;
my $an = sub { my @c = caller(0); print "c ", fl(@c[1,2]), " $c[3]\n" };
$an->();
sub f3 { my @c = caller(1); print "d ", fl(@c[1,2]), " $c[3]\n" } sub f4 { f3() }
f4();
# line 40 "foo.pl"
f0();
PL
is(run_cl($where), <<'OUT', 'default build: caller FILE and LINE are the call site, through goto &sub, a string eval, an anon sub, a # line');
a F 3
b F 5 main::f2
b F 6 main::f2
b (eval 1) 1 main::f2
c F 9 main::__ANON__
d F 11 main::f4
a foo.pl 40
OUT

# ... and the OFF switch answers the registers as they stand: no location was
# recorded, so `-' line 0 -- `(eval N)' from a string eval's code.  (What
# every PCL before s543a answered by default.)
is(run_cl($where, opt => '-line-track'), <<'OUT', 'PCL_OPT=-line-track: no location recorded -- `-` line 0, `(eval N)` from a string eval');
a - 0
b - 0 main::f2
b - 0 main::f2
b (eval 1) 0 main::f2
c - 0 main::__ANON__
d - 0 main::f4
a - 0
OUT

# -- 5. Carp builds perl's messages from caller (#1361), default build. ------
my $carp = <<'PL';
use Carp qw(croak carp confess);
package M; use Carp;
sub boom { croak "bad arg" }
sub boomnl { croak "nl\n" }
sub inner { croak "inner" } sub outer { inner() }
sub conf { confess "conf" }
sub obj { croak { code => 7 } }
sub warnit { carp "careful" }
package N; our @ISA = ('M');
sub viaisa { M::boom() }
package P;
sub deep3 { M::boom() } sub deep2 { deep3() } sub deep1 { deep2() }
package Q; our @CARP_NOT = ('M');
sub notme { M::boom() }
package main;
sub fix { my $m = shift; $m =~ s/\Q$0\E/F/g; $m }
eval { M::boom() }; print "1: ", fix($@);
eval { M::boomnl() }; print "2: ", fix($@);
eval { M::outer() }; print "3: ", fix($@);
eval { N::viaisa() }; print "4: ", fix($@);
eval { P::deep1() }; print "5: ", fix($@);
eval { Q::notme() }; print "6: ", fix($@);
eval { M::obj() }; print "7: ", ref($@), " $@->{code}\n";
eval { M::conf() }; my @l = split /\n/, $@; print "8: ", fix($l[0]), "\n";
local $SIG{__WARN__} = sub { print "9: ", fix($_[0]) };
M::warnit();
eval { local $Carp::CarpLevel = 1; P::deep1() }; print "10: ", fix($@);
PL
my $carp_out = <<'OUT';
1: bad arg at F line 17.
2: nl
 at F line 18.
3: inner at F line 19.
4: bad arg at F line 20.
5: bad arg at F line 12.
6: bad arg at F line 22.
7: HASH 7
8: conf at F line 6.
9: careful at F line 26.
10: bad arg at F line 27.
OUT
is(run_cl($carp), $carp_out, 'default build: croak / carp / confess report the first caller outside the package (@ISA, @CARP_NOT, CarpLevel)');

# `PCL_OPT=none' is the general-form compiler, and line tracking is part of
# the general form (Pl/Passes.pm %NOT_OFF_BY_NONE): the same text.
is(run_cl($carp, opt => 'none'), $carp_out, 'PCL_OPT=none still tracks: croak / carp / confess name the same caller line');

# ... and with the OFF switch every message still has perl's SHAPE, the
# ` at FILE line N.' tail a test matches (IO-Compress's `\s+at'), with the
# placeholder location `- line 0'.
{
    my @rows = split /\n/, run_cl($carp, opt => '-line-track');
    my @shaped = grep { /^\d+: (?:bad arg|inner|conf|careful) at - line 0\.$/ } @rows;
    is(scalar(@shaped), 8, 'PCL_OPT=-line-track: croak / carp / confess messages end in ` at - line 0.`')
        or diag(join "\n", @rows);
}

# -- 6. The emission. -----------------------------------------------------------
{
    my $cl = transpile('my $f = sub { $_[0] + 1 }; my $g = sub { (caller(0))[3] }; sub h { 1 } print $f->(1), $g->(), h(), "\n";');
    my @anon = $cl =~ /\(p-anon-sub "main"(\s+:frame)?/g;
    is_deeply([map { defined $_ ? 'frame' : 'plain' } @anon], ['plain', 'frame'],
              'only the anonymous sub that reads caller carries :frame');
    like($cl, qr/\(p-file "[^"]+"\).*\(p-line 1\)/s, 'the default build writes the location registers');
    my $off = transpile('my $f = sub { $_[0] + 1 }; print $f->(1), "\n";', 'PCL_OPT=-line-track ');
    unlike($off, qr/\(p-(?:line|file) /, 'PCL_OPT=-line-track writes no location register');
    like(transpile("# line 9 \"x.pl\"\nmy \$z = __LINE__ . __FILE__;\n"), qr/9 "x\.pl"|"x\.pl"/,
         '__FILE__ / __LINE__ after a directive are its constants');
}

# -- 7. The package a sub's CODE runs in (s548a, #4941, #3671). ---------------
# `sub K::m {...}` written in package main LIVES in K and RUNS in main: its
# frames, a symbolic name and a string eval read main (the `:package` fact,
# ir-spec 5.1); a package only ever named by a qualified sub reads back in its
# own case (`palatable`, `KK`), never the host's.  Expected: perl 5.40.3.
# Inverse: on 74de43a1 every line but g fails (`k|main::who|k`, `K9-helper`,
# `PALATABLE::f`, `kk::f`).
is(run_cl(<<'PL'), <<'OUT', 'a qualified-name sub runs in the package it was compiled in; an unregistered package keeps its case');
sub who { my @c = caller(0); my $p = caller; "$c[0]|$c[3]|$p" }
sub K::m { return who() }
print "a ", K::m(), "\n";
my $o = bless {}, 'K'; print "b ", $o->m, "\n";
package P; sub K2::m { return main::who() } package main;
print "c ", K2::m(), "\n";
package Q { sub K3::m { return main::who() } }
print "d ", K3::m(), "\n";
eval 'sub K5::e { return main::who() } 1' or die $@;
print "e ", K5::e(), "\n";
sub helper { "main-helper" } { package K9; sub helper { "K9-helper" } }
sub K9::m { return join ",", &{"helper"}(), eval('__PACKAGE__'), eval('helper()') }
print "f ", K9::m(), "\n";
{ package K11; sub m { return main::who() } }
print "g ", K11::m(), "\n";
sub palatable::f { (caller(0))[3] }
print "h ", palatable::f(), "\n";
sub KK::f { (caller(0))[3] }
print "i ", KK::f(), " ", ref(bless [], 'KK'), "\n";
PL
a main|main::who|main
b main|main::who|main
c P|main::who|P
d Q|main::who|Q
e main|main::who|main
f main-helper,main,main-helper
g K11|main::who|K11
h palatable::f
i KK::f KK
OUT

# -- 8. A FILE frame: require / use / do FILE (s550f, task #2266). -----------
# perl's require, use and do FILE push an `(eval)' context, so `caller' at a
# loaded file's top level answers the loading statement (package, file,
# line), caller(0) adds the sub `(eval)', hasargs 0, the context (a require's
# is scalar, a do's is its own), evaltext = the name as written and is_require
# 1; caller(1) is the sub that called require; a nested require names the
# requiring file; Carp from a module's top level reports the require's site;
# a sub of the loaded file called later and the main top level are unchanged.
# Expected: perl 5.40.3.  Inverse: on 5ec09e89 lines a b c e s f f fail (the
# frames above the file, `Main2::dl`, `U|U`).
is(run_cl(<<'PL'), <<'OUT', 'a require / use / do FILE is a frame: caller at the file top level is the loading statement');
use File::Temp qw(tempdir);
my $d = tempdir(CLEANUP => 1);
sub wr { open my $f, ">", "$d/$_[0]" or die; print $f $_[1]; close $f }
wr("R.pm", <<'M');
package R;
use Carp;
sub show { join "|", map { defined $_ ? $_ : "U" } @_ }
my @c = caller; my @c0 = caller(0); my @c1 = caller(1);
print "a ", scalar(@c), " $c[0] ", ($c[1] eq $0 ? "F" : $c[1]), " $c[2]\n";
print "b ", scalar(@c0), " ", show(@c0[0,3,4,5,6,7]), "\n";
print "c ", show(@c1[0,3]), "\n";
print "d loaded-as-script\n" unless caller;
eval { croak "top" }; (my $m = $@) =~ s/\Q$0\E/F/; print "e $m";
require S;
sub later { my @c = caller(0); my @c1 = caller(1); print "h ", show(@c[0,3]), " ", scalar(@c1), "\n" }
1;
M
wr("S.pm", 'package S; my @c = caller; print "s $c[0] ", ($c[1] =~ /R\.pm\z/ ? "R.pm" : $c[1]), " $c[2]\n"; 1;');
wr("D.pl", 'my @c0 = caller(0); print "f ", join("|", map { defined $_ ? $_ : "U" } @c0[0,2,3,4,5,7]), " ", ($c0[6] =~ m{/D\.pl\z} ? "NAME" : $c0[6]), "\n"; 7;');
package Main2;
unshift @INC, $d;
sub loader { require R }
loader();
R::later();
sub dl { do "$d/D.pl" } my @r = dl();
my $v = do "$d/D.pl"; print "g $v\n";
my @top = caller; print "i ", scalar(@top), "\n";
PL
a 3 Main2 F 22
b 11 Main2|(eval)|0||R.pm|1
c Main2|Main2::loader
e top at F line 22.
s R R.pm 10
h Main2|R::later 0
f Main2|25|(eval)|0|1|1 NAME
f Main2|26|(eval)|0||1 NAME
g 7
i 0
OUT

# -- `last LABEL' out of a sub of ANOTHER file (s555ae; Test::More's skip). ----
# The loop's own file and line are current again after the jump.  INVERSE
# (ad1f49361): the module's file and line stay (`Jump.pm:3').
{
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    open my $fh, '>', "$dir/Jump.pm" or die $!;
    print $fh "package Jump;\n\nsub out { no warnings; last OUT }\n1;\n"; close $fh;
    my $o = run_cl(<<"PL");
use lib '$dir'; use Jump;
sub where { my \@c = caller; \$c[1] =~ s/.*\\///; \$c[1] =~ s/\\w+\\.pl\$/main/; print "\$c[1]:\$c[2]\\n" }
OUT: { Jump::out(); }
where();
PL
    is($o, "main:4\n", 'a statement after a dynamic `last LABEL` from another file reports its own file and line');
}

# -- A RENAMED named sub (#8653): `caller' names it as Sub::Util::set_subname
# last did, like subname and B's GV; a redefinition has its own name again.
is(run_cl(<<'PL'), <<'OUT', 'caller names a named sub by the name set_subname gave it');
use strict; use warnings; use Sub::Util qw(set_subname subname); use Carp ();
sub f { (caller(0))[3] } sub other { (caller(0))[3] }
sub ga { ((caller(1))[3] =~ /^(.+)::/)[0] } sub t { ga() }
set_subname "Pk::f", \&f; print "a ", join("|", f(), subname(\&f), main->can('f')->(), other()), "\n";
set_subname "Rx::t", \&t; print "b ", t(); set_subname "Ry::u", \&t; print " ", t(); set_subname "main::t", \&t; print " ", t(), "\n";
{ no strict 'refs'; no warnings 'once'; *{"Z::inst"} = set_subname("Z::inst", \&other); print "c ", join("|", Z::inst(), Z->inst, other()), "\n" }
sub rec { my $n = shift; $n ? rec($n - 1) : join ',', map { (caller($_))[3] // 'u' } 0 .. 3 } set_subname "R::rec", \&rec; print "d ", rec(2), "\n";
sub tgt { (caller(0))[3] } sub viagoto { goto &tgt } set_subname "G::tgt", \&tgt; print "e ", viagoto(), "\n";
sub ca { Carp::longmess("here") } set_subname "Qq::ca", \&ca; sub cb { ca() } set_subname "Qq::cb", \&cb; print "f ", cb() =~ /(\S+?)(?:\(\))? called/ ? $1 : 'none', "\n";
{ no warnings 'redefine'; eval 'sub f { (caller(0))[3] } 1' or die } print "g ", f(), "\n";
my @s = map { set_subname("Same::n", $_) } sub { (caller(0))[3] }, \&tgt; set_subname("Two::n", $s[1]); print "h ", join("|", map { $_->() } @s), "\n";
PL
a Pk::f|Pk::f|Pk::f|main::other
b Rx Ry main
c Z::inst|Z::inst|Z::inst
d R::rec,R::rec,R::rec,u
e G::tgt
f Qq::cb
g main::f
h Same::n|Two::n
OUT

# -- THE LINE OF A STATEMENT INSIDE A LITERAL (#9200, ir-spec 6.3b). -----------
# A string, a here-doc, a pattern, a replacement: a block in it is read as a
# fragment that knows where it stands.  INVERSE (84cca80e0): the lines count
# from 1 inside each literal, and `A', the call after the literal, has the
# last one of them.
my $SUBS = <<'PL';
sub c { my @c = caller; push @o, "$_[0]:$c[2]"; "" }
sub l { $_[0] =~ /line (\d+)\./ ? "l$1" : $_[0] }
PL
is(run_cl($SUBS . <<'PL'), <<'OUT', 'a block in a string or a here-doc: each statement at its line in the file, then the statement\'s own line');
$x = "a
@{[ map { c(1);
  c(2) } 1 ]}" . c('A'); c('S');
$x = <<E . <<~"F" . c('A');
t @{[ map { c(3); c(4) } 1 ]}
E
  u
  ${\ do { c(5);
    push @o, __LINE__; 1 }} $h{do { c(6);
    c(7) }}
  F
$x = qq
  {@{[ map { eval { 1; die "x" }; push @o, l($@); eval { 1; 1 % $zero }; push @o, l($@); "n @{[
    sort { c(8); c(9); 0 } 1, 2 ]}" } 1 ]}} . c('A');
eval <<'EVAL'; c('O');

$x = "
@{[ do { c(10); c(11) } ]}" . c('A');
EVAL
# line 100 "foo.pl"
$x = "
@{[ do { c(12); c(13) } ]}" . c('A');
print "@o\n";
PL
1:4 2:5 A:3 S:5 3:7 4:7 5:10 11 6:11 7:12 A:6 l15 l15 8:16 9:16 A:14 10:3 11:3 A:2 O:17 12:101 13:101 A:100
OUT
is(run_cl($SUBS . <<'PL'), <<'OUT', 'a block in a pattern, a replacement and an s///e: the same');
$x = ("abc" =~ m{a
  @{[ map { c(1); c(2) } 1 ]} b}x) . c('A');
$_ = "abc"; $x = s{b}
  {<@{[ map { c(3);
    c(4) } 1 ]}>} . c('A');
$_ = "abc"; $x = s{b}{
  c(5);
  join("", map { c(6);
    c(7) } 1)
}e . c('A');
$_ = "abc"; $x = s{b}{ join("",
  map { c(8); c(9) } 1); '1' }ee . c('A'); c('S');
print "@o\n";
PL
1:4 2:4 A:3 3:6 4:7 A:5 5:9 6:10 7:11 A:8 8:14 9:14 A:13 S:14
OUT
{
    my $cl = transpile($SUBS . q{$x = "$y @{[ c(1) ]} $h{k}
@{[ c(2), $z ]}"; $x = "@{[ map { c(1); c(2) } 1 ]}";} . "\n");
    my @saves = $cl =~ /\(p-loc-save\b/g;
    is(scalar(@saves), 1, 'only the expression on a later line than its statement restores the location (#9290): one on the statement\'s own line, and a block there, cost nothing');
}
