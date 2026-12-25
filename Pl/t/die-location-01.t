#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# die-location-01.t — task #1240: a die raised BY THE RUNTIME reports the FILE
# and LINE perl reports, not the placeholder `at (eval 0) line 0.`
#
# THE MECHANISM is perl's PL_curcop: `(p-line N)` at the head of every lowered
# statement writes *p-src-line*, `(p-file "…")` at a file's run bucket and at
# every sub body writes *p-src-file-id*, and p-sub-frame saves and restores
# the pair so the CALLER's location is back when a call returns.  It is the
# Kind-A gate `line-track` (Pl/Passes.pm), ON BY DEFAULT since s543a (the
# USER, s543; its cost is in docs/caller-implementation.md) and kept by
# `PCL_OPT=none' -- so every row here runs the DEFAULT build, and the last row
# asserts the emission under the three settings: the default and `none' write
# the registers, the A/B switch `PCL_OPT=-line-track' writes none.
#
# Each program ASSERTS AGAINST ITS OWN $0, so the tempfile path never reaches
# an expectation.  Every expectation below is the live `perl` answer (probed
# s473c, perl 5.40.3).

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

plan tests => 17;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_cl {
    my ($code, %opt) = @_;
    # The row that requires a module runs on its own PCL_CACHE_DIR, so the
    # module is transpiled by THIS tree's compiler and not taken from an
    # entry another tree wrote.
    my $env = (defined $opt{cache} ? "PCL_CACHE_DIR=$opt{cache} " : '')
            . (defined $opt{opt} ? "PCL_OPT=$opt{opt} " : '');
    my $cl_code = PCLCore::transpile($env . "$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `$env sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ── 1. The five runtime-raised dies the ir-conform corpus names, each
# asserted against the program's own $0 and its own line. ───────────────────
is(run_cl(<<'PL'), "div ok\nneg ok\nmod ok\nundef ok\nsub ok\n",
my ($x, $y) = (1, 0);
eval { my $q = $x / $y };
print "div ", ($@ =~ /^Illegal division by zero at \Q$0\E line 2\.$/m ? "ok" : "BAD[$@]"), "\n";
my @a; eval { $a[-4] = 9 };
print "neg ", ($@ =~ /^Modification of non-creatable array value attempted, subscript -4 at \Q$0\E line 4\.$/m ? "ok" : "BAD[$@]"), "\n";
eval { my $q = 5 % 0 };
print "mod ", ($@ =~ /^Illegal modulus zero at \Q$0\E line 6\.$/m ? "ok" : "BAD[$@]"), "\n";
eval { nosuch_xyz() };
print "undef ", ($@ =~ /^Undefined subroutine &main::nosuch_xyz called at \Q$0\E line 8\.$/m ? "ok" : "BAD[$@]"), "\n";
sub f { last }
eval { f() };
print "sub ", ($@ =~ /^Can't "last" outside a loop block at \Q$0\E line 10\.$/m ? "ok" : "BAD[$@]"), "\n";
PL
   'the corpus five: division, modulus, negative-subscript store, undefined sub, loop control');

# ── 2. THE FRAME RESTORE.  A die in the caller's statement AFTER a call
# returned is the caller's line, not the callee's last line — that is what
# p-sub-frame's p-loc-save is for.  Both spellings of a return. ────────────
is(run_cl(<<'PL'), "after1 ok\nafter2 ok\nnested ok\n",
sub g1 { my $t = 1; my $u = 2; return $t + $u }
sub g2 { 7 }
sub g3 { my $v = g1(); return $v }
my $z = eval { g1() / 0 };
print "after1 ", ($@ =~ /line 4\.$/m ? "ok" : "BAD[$@]"), "\n";
my $w = eval { g2() % 0 };
print "after2 ", ($@ =~ /line 6\.$/m ? "ok" : "BAD[$@]"), "\n";
my $v = eval { g3() / 0 };
print "nested ", ($@ =~ /line 8\.$/m ? "ok" : "BAD[$@]"), "\n";
PL
   'p-sub-frame restores the caller location on a normal return and on `return`');

# ── 3. A CAUGHT die does not leave the location behind: everything after the
# eval reports its own line again.  (p-eval-block's p-loc-save.) ───────────
is(run_cl(<<'PL'), "one ok\ntwo ok\n",
sub boom { my $p = 0; my $q = 1 / $p }
eval { boom() };
print "one ", ($@ =~ /line 1\.$/m ? "ok" : "BAD[$@]"), "\n";
my $n = 0;
eval { my $r = 3 / $n };
print "two ", ($@ =~ /line 5\.$/m ? "ok" : "BAD[$@]"), "\n";
PL
   'the location goes back to the enclosing statement after a caught die');

# ── 4. A die raised inside a `require`d FILE names THAT file; the caller's
# file is back afterwards.  (The file half of the register.) ───────────────
{
    my $dir = File::Temp->newdir;
    my $cache = File::Temp->newdir;
    my $mod = "$dir/PclLocMod.pm";
    open my $mfh, '>', $mod or die $!;
    print $mfh "package PclLocMod;\nsub kaboom { my \$z = 0; return 1 / \$z }\n1;\n";
    close $mfh;
    is(run_cl(<<"PL", cache => "$cache"), "mod ok\nback ok\n",
push \@INC, "$dir";
require PclLocMod;
eval { PclLocMod::kaboom() };
print "mod ", (\$\@ =~ m{^Illegal division by zero at \\Q$mod\\E line 2\\.\$}m ? "ok" : "BAD[\$\@]"), "\\n";
my \$d = 0;
eval { my \$r = 1 / \$d };
print "back ", (\$\@ =~ /\\Q\$0\\E line 6\\./ ? "ok" : "BAD[\$\@]"), "\\n";
PL
       'a die inside a required module names the MODULE file, and the caller file comes back');
}

# ── 5. STRING EVAL: perl calls the file `(eval N)` and numbers the line
# within the eval'd text.  The register holds a NEGATIVE file id for that. ──
is(run_cl(<<'PL'), "ev ok\n",
my $r = eval q{ 1/0 };
print "ev ", ($@ =~ /^Illegal division by zero at \(eval \d+\) line 1\.$/m ? "ok" : "BAD[$@]"), "\n";
PL
   'a runtime die inside a string eval reports (eval N) line M');

# ── 5b. ONE MODULE, TWO SPELLINGS, ONE CACHE (s543a).  The transpile embeds
# the path it was given, so `require "DIR/./M.pm"' and an @INC search for M
# are two texts; the module cache keyed them by the true name alone, and the
# second program reported the FIRST one's spelling on a warm cache.  Each
# program asserts against its own %INC value (perl's die names exactly that).
{
    my $dir = File::Temp->newdir;
    my $cache = File::Temp->newdir;
    open my $mfh, '>', "$dir/PclSpellMod.pm" or die $!;
    print $mfh "package PclSpellMod;\nsub kaboom { my \$z = 0; return 1 / \$z }\n1;\n";
    close $mfh;
    # Back-date the source: an entry is valid only when it is STRICTLY newer
    # than its source, so a module written in the same second as the first
    # run's entry would be re-transpiled by the second run and hide the bug.
    utime(time - 100, time - 100, "$dir/PclSpellMod.pm") or die $!;
    my $check = q{eval { PclSpellMod::kaboom() };
my ($k) = grep { /PclSpellMod/ } keys %INC;
print "SPELL ", ($@ =~ /^Illegal division by zero at \Q$INC{$k}\E line 2\.$/m ? "ok" : "BAD[$INC{$k}][$@]"), "\n";
};
    my $a = run_cl(qq{require "$dir/./PclSpellMod.pm";\n} . $check, cache => "$cache");
    my $b = run_cl(qq{push \@INC, "$dir";\nrequire PclSpellMod;\n} . $check, cache => "$cache");
    is("$a$b", "SPELL ok\nSPELL ok\n",
       'a module reached by two spellings on one warm cache names each its own path');
}

# ── 5c. A file id that was never written names no file (s543a).  Id 0 is
# reserved for `-': before, the first path INTERNED took it, so a caller()
# in a BEGIN block after a module load named the MODULE.  Since #5101 the
# BEGIN body names the main file, as perl does. ─────────────────────────────
is(run_cl(<<'PL'), "begin ok\n",
BEGIN { require File::Basename }
sub w { my @c = caller; $c[1] }
BEGIN { my $f = w(); print "begin ", ($f eq $0 ? "ok" : "BAD[$f]"), "\n" }
PL
   'a caller() in a BEGIN block does not name a module loaded before it');

# ── 5d. An error raised BEFORE an eval's own code runs -- a transpile-time
# refusal (here `given', ruled out) or drop, which p-eval turns into $@ -- is
# located in the eval, never at the CALLER's line (s543a: p-eval starts the
# line register at 0; with line tracking on it still held the caller's line,
# 4 here).  perl: `syntax error at (eval 1) line 3'; PCL keeps its line-1
# guess for an eval it could not compile.  The second eval's runtime die
# names its own line 3 (perl's answer). ──────────────────────────────────
is(run_cl(<<'PL'), "refused 1\nrun 3\n",
my $x = 1;


eval "\n\ngiven (\$x) { }\n1";
print "refused ", ($@ =~ / at \(eval \d+\) line (\d+)\.$/m ? $1 : "BAD[$@]"), "\n";
my $z = 0;
eval "\n\n1 / \$z;\n1";
print "run ", ($@ =~ /^Illegal division by zero at \(eval \d+\) line (\d+)\.$/m ? $1 : "BAD[$@]"), "\n";
PL
   'a string eval that fails to compile is not located at the caller\'s line');

# ── 7. COMPILE-PHASE CODE HAS A LOCATION (#5101, s555aa): an `import' reached
# by `use' sees the use line, a BEGIN / END / CHECK / INIT / UNITCHECK body its
# own lines, and `caller' the two frames perl has around such a block (#7700).
# Each program runs TWICE on one cache: a module's `use' line is in the
# module's fasl, so its location must hold when nothing is transpiled. ──────
{
    my $dir = File::Temp->newdir;
    my $cache = File::Temp->newdir;
    my %mod = (PclLocImp => <<'PM', PclLocUse => <<'PM2');
package PclLocImp;
$PclLocImp::VERSION = 2;
sub at {
    my ($t, @c) = @_;
    my $f = $c[1] eq $0 ? 'main' : $c[1];
    $f =~ s{.*/}{};
    print "$t $c[0] $f $c[2]\n";
}
sub import {
    my ($c, $t) = @_;
    at($t, caller);
    my ($i, @f) = (1);
    while (my @c = caller($i++)) { push @f, "$c[3]=$c[2]" }
    print "  @f\n";
}
sub unimport { my ($c, $t) = @_; at($t, caller) }
sub VERSION  { at('version', caller) }
1;
PM
package PclLocUse;

use PclLocImp 'in-module';
sub f { PclLocImp::at('f', caller) }
BEGIN {
    f();
}
END { f() }
1;
PM2
    for my $m (sort keys %mod) {
        open my $mfh, '>', "$dir/$m.pm" or die $!;
        print $mfh $mod{$m};
        close $mfh;
        utime(time - 100, time - 100, "$dir/$m.pm") or die $!;
    }
    my $prog = "BEGIN { unshift \@INC, '$dir' }\n" . <<'PL';
use PclLocImp 'one';
use PclLocImp 1 'two',
  'more';
use PclLocImp
  'three',
  'more';
no PclLocImp 'four';
PclLocImp->import('five');
package PclQ;
use PclLocUse; use PclLocImp 'six';
PclLocUse::f();
eval "\nuse PclLocImp 'seven'; 1" or print $@;
PL
    # (`seven' is `(eval N)' in perl; N counts every eval of the program)
    my $want = <<'OUT';
one main main 2
  main::BEGIN=2 (eval)=2
version main main 4
two main main 3
  main::BEGIN=4 (eval)=4
three main main 6
  main::BEGIN=7 (eval)=7
four main main 8
in-module PclLocUse PclLocUse.pm 3
  PclLocUse::BEGIN=3 (eval)=3 (eval)=11 PclQ::BEGIN=11 (eval)=11
f PclLocUse PclLocUse.pm 6
six PclQ main 11
  PclQ::BEGIN=11 (eval)=11
five main main 9
f PclQ main 12
seven PclQ (eval N) 2
f PclLocUse PclLocUse.pm 8
OUT
    for my $run ('a cold', 'a warm') {
        my $got = run_cl($prog, cache => "$cache");
        $got =~ s/\(eval \d+\)/(eval N)/g;
        $got =~ s/^(seven .*\n).*\n/$1/m;    # its frames: PCL has no eval frame
        is($got, $want, "an import reached by `use' sees the use line, on $run cache");
    }
}

# A croak in an import names the `use' line, and so does a runtime die in the
# value of a pragma PCL lowers itself.
{
    my $dir = File::Temp->newdir;
    open my $mfh, '>', "$dir/PclLocCroak.pm" or die $!;
    print $mfh "package PclLocCroak;\nuse Carp;\nsub import { croak 'no such export' if \@_ > 1 }\n1;\n";
    close $mfh;
    my $cache = File::Temp->newdir;
    is(run_cl("BEGIN { unshift \@INC, '$dir' }\n" . <<'PL', cache => "$cache"), "const main 6\ncroak 2\n",
eval "\nuse PclLocCroak 'x'; 1";
print "croak ", ($@ =~ /^no such export at \(eval \d+\) line (\d+)\.$/m ? $1 : "BAD[$@]"), "\n";
sub at { my @c = caller; print "const ", ($c[1] eq $0 ? 'main' : $c[1]), " $c[2]\n"; 1 }
use constant {
  X => scalar(at()),
};
PL
       'croak in an import, and a call in a `use constant\' value, name the use line');
}

# The statements of a phase block, and its frames.
is(run_cl(<<'PL'), <<'OUT', 'a BEGIN / UNITCHECK / CHECK / INIT / END body has perl\'s lines and frames');
sub w {
    my ($t) = @_;
    my @c = caller;
    my ($i, @f) = (1);
    while (my @d = caller($i++)) { push @f, "$d[0] $d[3]=$d[2]" }
    print "$t ", ($c[1] eq $0 ? "main" : $c[1]), " $c[2] |", (map { " $_" } @f), "\n";
}
BEGIN {
    $| = 1;
    w('begin');
    if (1) {
        w('if');
    }
    local $x = 1;
    w('local');
    my $z = 0;
    eval { my $q = 1 / $z };
    print $@ eq "Illegal division by zero at $0 line 17.\n" ? "div ok\n" : "BAD[$@]\n";
    my @c = caller(0);
    print scalar(@c), " $c[3] $c[2]\n";
}
w('run');
package Q;
END {
    main::w('end');
}
CHECK { main::w('check') }
INIT {
    main::w('init') }
UNITCHECK { main::w('unitcheck') }
PL
begin main 10 | main main::BEGIN=21 main (eval)=21
if main 12 | main main::BEGIN=21 main (eval)=21
local main 15 | main main::BEGIN=21 main (eval)=21
div ok
11 main::BEGIN 21
unitcheck main 30 | main Q::UNITCHECK=0 main (eval)=0
check main 27 | main Q::CHECK=0 main (eval)=0
init main 29 | main Q::INIT=0 main (eval)=0
run main 22 |
end main 25 | main Q::END=0 main (eval)=0
OUT

# The text of a string eval is the file `(eval N)' -- for an explicit die, for
# `__FILE__', and for a sub it defines, which outlives the evaluation (#1360,
# #4942).  One text evaluated twice is two files.
is(run_cl(<<'PL'), <<'OUT', 'a string eval\'s die, __FILE__ and subs name (eval N)');
sub loc { my @c = caller; "$c[1]:$c[2]" }
eval "\ndie 'x', 'y'"; print $@;
print eval("__FILE__"), "\n";
eval "sub f1 { main::loc() }\nsub f2 {\n die 'in f2' }\nsub f3 { my \$z = 0; 1 / \$z }\nsub f4 { __FILE__ }";
print f1(), "\n";
eval { f2() }; print $@;
eval { f3() }; print $@;
print f4(), "\n";
print join(' ', map { $_->() } map { eval "\nsub { main::loc() }" } 1, 2), "\n";
{ local $SIG{__WARN__} = sub { print "w: $_[0]" }; eval "\n\nwarn 'v'" }
eval "# line 7 \"virt\"\nsub f5 { main::loc() } die 'dir'"; print $@, f5(), "\n";
print eval("eval \"\\ndie 'nest'\"; \$\@");
print loc() eq "$0:13" ? "back\n" : "BAD\n";
PL
xy at (eval 1) line 2.
(eval 2)
(eval 3):1
in f2 at (eval 3) line 3.
Illegal division by zero at (eval 3) line 4.
(eval 3)
(eval 4):2 (eval 5):2
w: v at (eval 6) line 3.
dir at virt line 7.
virt:7
nest at (eval 9) line 2.
back
OUT

# The text of a `do FILE' names the file: as written for a path.
{
    my $dir = File::Temp->newdir;
    open my $fh, '>', "$dir/part.pl" or die $!;
    print $fh <<'PL';
sub g1 { main::loc() }
sub g2 {
    die 'g2' }
$main::here = main::loc() . ' ' . __FILE__;
my $z = 0;
eval { my $q = 1 / $z }; $main::err = $@;
die 'dying' if $main::stop;
1;
PL
    close $fh;
    is(run_cl("my \$f = '$dir/part.pl';\n" . <<'PL'), <<'OUT', 'the statements and subs of a `do FILE\' name that file');
sub loc { my @c = caller; "$c[1]:$c[2]" }
sub t { my $m = shift; $m =~ s/\Q$f\E/F/g; $m =~ s/\n?\z/\n/; print $m }
do $f or die; t($main::here); t($main::err);
t(g1()); eval { g2() }; t($@);
$main::stop = 1; do $f; t($@);
PL
F:4 F
Illegal division by zero at F line 6.
F:1
g2 at F line 3.
dying at F line 7.
OUT
}

# A failed method lookup is located by the registers too (it printed a
# placeholder, `at - line 1.', in every build) -- #2109 (e).
is(run_cl(<<'PL'), "class ok\nobject ok\nno package ok\neval ok\n", 'a failed method lookup names the file and line of the call');
package Foo; sub new { bless {}, shift } package main;
sub t { my ($n, $line) = @_; print $n, $@ =~ / at \Q$0\E line $line\.\n\z/ ? " ok\n" : " BAD[$@]\n" }
eval { Foo->nope }; t('class', 3);
eval {
    Foo->new->nope(1) }; t('object', 5);
eval { NoSuchPkg->nope }; t('no package', 6);
eval "\nFoo->nope"; print $@ =~ / at \(eval 1\) line 2\.\n\z/ ? "eval ok\n" : "eval BAD[$@]\n";
PL

# ── 6. THE GATE (s543a).  The DEFAULT emission and `PCL_OPT=none' (the
# general form) write the registers; the A/B switch `PCL_OPT=-line-track'
# writes none, so it still measures what the flip costs. ───────────────────
{
    my $pl = write_pl("my \$z = 0;\nmy \$q = eval { 1 / \$z };\nprint \"E:[\$\@]\";\n");
    my $on   = PCLCore::transpile("$pl2cl $pl");
    my $none = PCLCore::transpile("PCL_OPT=none $pl2cl $pl");
    my $off  = PCLCore::transpile("PCL_OPT=-line-track $pl2cl $pl");
    ok($on =~ /\(p-line 2\)/ && $on =~ /\(p-file "/
       && $none =~ /\(p-line 2\)/ && $none =~ /\(p-file "/
       && $off !~ /\(p-line \d/ && $off !~ /\(p-(?:file|loc) "/,
       'line-track is ON by default and under PCL_OPT=none; PCL_OPT=-line-track emits no (p-line …)/(p-file …)');
}

# ... and the A/B switch still RUNS without a location: a caught runtime die
# carries the placeholder every PCL before s543a printed by default (ir-spec
# §6.3b) -- the off switch stays tested at run time, not only in the emission.
is(run_cl("my \$z = 0;\neval { my \$q = 1 / \$z };\nprint \$\@;\n", opt => '-line-track'),
   "Illegal division by zero at (eval 0) line 0.\n",
   'PCL_OPT=-line-track: a caught runtime die reads the placeholder `at (eval 0) line 0.`');
