#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# symref-package-01.t — task #525: an UNQUALIFIED symbolic VARIABLE name
# resolves in the perl-level current package.
#
# perlmod's rule is one rule for every symbolic name: "if the string is
# unqualified, it is looked up in the current package".  PCL had two answers.
# The symbolic SUB resolver was fixed to read `*pcl-current-package*` in task
# #503, and the typeglob paths (`*{"n"}`, p-glob-assign-dynamic) always did —
# but `%p-symref-symbol`, behind `${"n"}` / `@{"n"}` / `%{"n"}` and their
# assignment forms, read `*package*`: the CL READER's package, which after a
# file's last `(in-package …)` is whatever that was.  So
#
#     package X; our $v = "X-value"; sub g { no strict 'refs'; ${"v"} }
#
# called from main returned main's $v — and a WRITE through the same spelling
# created $main::v while leaving $X::v alone, which is the silent half.
# `${"n"}` and `*{"n"}` disagreed about which stash `n` was in.
#
# A LEADING `::` is perl's ROOT stash — `${"::v"}` IS `$main::v` — and used to
# name no package at all (the split saw an empty prefix) and read undef.
#
# The rows are differential vs real perl.  The last two are the INVERSE guard:
# a qualified string, a `main::` prefix, a sub whose home package IS main, a
# top-level read and a string-eval region must all answer exactly as before —
# the fix must not turn "Pkg::name" into a current-package lookup, nor move a
# resolution that was already right.
#
# ir-spec §7.1 records the rule (it used to record this resolver as the one
# exception).  A residual gap in the same area is task #574: `local ${"n"} = …`
# does not localise the cell an unqualified symbolic read then sees — it fails
# on a base tree too, so it is not this fix's residue.
#
# ---------------------------------------------------------------------------
# Rows 7–9, task #685: the SAME resolver's other half — a FOREIGN-qualified
# name never reaches main's magic.  A Perl package PCL makes is
# `(:use :cl :pcl)`, so every sigil-named symbol the runtime exports (`|$!|`,
# `|%!|`, `%SIG`, `$_`, `|$<|`, the punctuation arrays …) is INHERITED into it
# and find-symbol answered main's variable for `%{"foo::!"}` — 134 errno keys
# where perl says foo's `!` glob has no hash at all — while the hash/array
# writers REPLACED that inherited binding, so `%{"foo::ENV"}` destroyed the
# process environment.  Twelve specials were probed vs perl: every
# `foo::`-qualified spelling is separate, every `main::`-qualified one shared.
# Row 9 is the INVERSE guard (main-qualified + unqualified keep the magic).
#
# The LITERAL spelling `%foo::SIG` reaches the same symbol through the CL
# READER, not through this resolver — task #700, an emission-side fix; its
# rows are 10–13 at the end of this file.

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

plan tests => 23;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (PCLCore::transpile FAILS the row on a dropped statement) and run.
sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub both_agree {
    my ($desc, $code) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- the read half: all three sigils, in a NAMED sub --------------------

both_agree('#525 an unqualified ${"n"} / @{"n"} / %{"n"} reads the sub\'s package', <<'PL');
no strict 'refs';
package X;
our $v = "X-value";
our @a = ("X-a");
our %h = (k => "X-h");
sub gs { return ${"v"} }
sub ga { return join(",", @{"a"}) }
sub gh { return ${"h"}{k} }
sub gvar { my $n = "v"; return ${$n} }
package main;
our $v = "main-value";
our @a = ("main-a");
our %h = (k => "main-h");
print join("|", X::gs(), X::ga(), X::gh(), X::gvar()), "\n";
PL

# ---- the WRITE half — the silent one -----------------------------------

both_agree('#525 a write through an unqualified symbolic name lands in the sub\'s package', <<'PL');
no strict 'refs';
package X;
sub sets { ${"w"} = "X-written"; return }
sub seta { @{"wa"} = (1,2); return }
sub seth { %{"wh"} = (k => "X-h"); return }
package main;
X::sets(); X::seta(); X::seth();
print "s:", (defined $X::w ? $X::w : "u"), "/", (defined $main::w ? $main::w : "u"), "\n";
print "a:", scalar(@X::wa), "/", scalar(@main::wa), "\n";
print "h:", (defined $X::wh{k} ? $X::wh{k} : "u"), "/", (defined $main::wh{k} ? $main::wh{k} : "u"), "\n";
PL

# ---- every other way of arriving in a non-main package -----------------

both_agree('#525 anon sub, method, nested call, multi-segment and mixed-case packages', <<'PL');
no strict 'refs';
package Foo::Bar;  our $v = "FB"; sub g { return ${"v"} }
package MixedCase; our $v = "MC"; sub g { return ${"v"} }
package X;
our $v = "X";
sub m1 { my $c = shift; return ${"v"} }
my $anon = sub { return ${"v"} };
sub viaanon { return $anon->() }
sub inmap   { return join(",", map { ${"v"} . $_ } (1,2)) }
package Caller;
sub reach { return X::m1("X") }
package main;
our $v = "main";
print join("|", Foo::Bar::g(), MixedCase::g(), X->m1, X::viaanon(), X::inmap(), Caller::reach()), "\n";
PL

# ---- the root stash ----------------------------------------------------

both_agree('#525 a LEADING :: is the root stash — ${"::v"} is $main::v', <<'PL');
no strict 'refs';
package X;
our $v = "X-value";
sub root  { return ${"::v"} }
sub roota { return join(",", @{"::a"}) }
package main;
our $v = "main-value";
our @a = ("main-a");
print join("|", X::root(), X::roota()), "\n";
PL

# ---- the two spellings must now agree about the stash ------------------

both_agree('#525 ${"n"} and *{"n"}{SCALAR} name the same variable', <<'PL');
no strict 'refs';
package X;
our $v = "X-value";
sub via_scalar { return ${"v"} }
sub via_glob   { return ${*{"v"}{SCALAR}} }
sub agree      { return via_scalar() eq via_glob() ? "same" : "DIFFER" }
package main;
our $v = "main-value";
print join("|", X::via_scalar(), X::via_glob(), X::agree()), "\n";
PL

# ---- INVERSE: what must NOT move --------------------------------------

both_agree('#525 inverse: qualified names, a main-home sub, top level and a string eval', <<'PL');
no strict 'refs';
package X;
our $v = "X-value";
sub qual     { return ${"X::v"} }
sub mainqual { return ${"main::v"} }
sub inev     { return eval q{ ${"v"} } }
package main;
our $v = "main-value";
sub mainhome { return ${"v"} }
package Y;
sub reach_main { return main::mainhome() }
package main;
print join("|", X::qual(), X::mainqual(), X::inev(), mainhome(), Y::reach_main(), ${"v"}), "\n";
{ package X; print "inX:", ${"v"}, "\n"; }
print "inmain:", ${"v"}, "\n";
PL

# ---- #685: a FOREIGN-qualified magic name is its own variable -----------

both_agree('#685 a foo::-qualified magic name does not see main\'s magic', <<'PL');
no strict 'refs';
$! = 2;
$SIG{__WARN__} = sub { };
$_ = "underscore";
print "h:",   scalar(keys %{"foo::!"}), "\n";
print "s:",   (defined ${"foo::!"} ? "def" : "undef"), "\n";
print "sig:", scalar(keys %{"foo::SIG"}), "\n";
print "u:",   (defined ${"foo::_"} ? "def" : "undef"), "\n";
print "lt:",  (defined ${"foo::<"} ? "def" : "undef"), "\n";
print "arr:", scalar(@{"foo::+"}), "\n";
print "deep:", (defined ${"Deep::Pkg::,"} ? "def" : "undef"), "\n";
PL

# ---- #685: and a WRITE through it cannot reach main's ------------------

both_agree('#685 a write through a foo::-qualified magic name stays in foo', <<'PL');
no strict 'refs';
$! = 2;
%{"foo::!"} = (aaa => 1);
${"foo::,"} = "ZORK";
@{"foo::+"} = (1,2,3);
print "own-h:", scalar(keys %{"foo::!"}), "\n";
print "main-h:", (exists $!{aaa} ? "leaked" : "clean"), "\n";
print "own-s:", ${"foo::,"}, "\n";
print "main-s:", (defined $, ? "leaked" : "clean"), "\n";
print "own-a:", scalar(@{"foo::+"}), " main-a:", scalar(@+), "\n";
PL

# ---- #685 INVERSE: main-qualified and unqualified keep the magic -------

both_agree('#685 inverse: ${"main::!"} and ${"!"} still ARE the magic', <<'PL');
no strict 'refs';
$! = 2;
$SIG{__WARN__} = sub { };
$_ = "underscore";
print "mq-h:", (scalar(keys %{"main::!"}) > 0 ? "many" : "zero"), "\n";
print "mq-s:", ${"main::!"} + 0, "\n";
print "uq-s:", ${"!"} + 0, "\n";
print "uq-h:", (scalar(keys %{"!"}) > 0 ? "many" : "zero"), "\n";
print "mq-sig:", (exists ${"main::SIG"}{__WARN__} ? "shared" : "separate"), "\n";
print "mq-u:", (defined ${"main::_"} ? ${"main::_"} : "undef"), "\n";
print "root-u:", (defined ${"::_"} ? ${"::_"} : "undef"), "\n";
PL

# ---------------------------------------------------------------------------
# Rows 10–13, task #700: the LITERAL qualified spelling `%foo::SIG`.
#
# #685 fixed the resolver; this spelling never reaches it.  The emitter put
# the name in the CL source as `foo::%SIG`, and the CL READER's `intern` in
# package |FOO| RETURNS THE INHERITED :pcl SYMBOL — so `%foo::SIG` WAS main's
# %SIG (68 keys where perl says 0) and `$foo::SIG{B} = 1` wrote there.  The
# fix is emission-side and routes the name to the very form the symbolic
# spelling already emits, `(p-cast-% "foo::SIG")`.
#
# NOT a shadow in p-defpackage and NOT a pipe-quoted symbol: both were
# considered and rejected in the task — the unqualified spelling INSIDE
# `package Foo;` must keep finding main's, which is exactly what inheritance
# gives it (row 13).

both_agree('#700 a LITERAL foo::-qualified runtime global is foo\'s, not main\'s', <<'PL');
$SIG{__WARN__} = sub { };
$ENV{PCL700} = "mainE";
$INC{"zz.pm"} = 1;
$_ = "MAIN_UNDERSCORE";
$ARGV = "MAIN_ARGV";
print "sig:",  scalar(keys %foo::SIG), "\n";
print "env:",  scalar(keys %foo::ENV), "\n";
print "inc:",  scalar(keys %foo::INC), "\n";
print "incarr:", scalar(@foo::INC), " last:", $#foo::INC, "\n";
print "u:",    (defined $foo::_ ? "leaked" : "undef"), "\n";
print "argv:", (defined $foo::ARGV ? "leaked" : "undef"), "\n";
print "under:", scalar(@foo::_), "\n";
PL

both_agree('#700 every WRITE through the literal spelling stays in foo', <<'PL');
$SIG{A} = "mainA";
$ENV{PCL700} = "mainE";
@INC = ("i0");
$foo::SIG{B} = "fooB";
@foo::SIG{qw(P Q)} = (1, 2);
$foo::ENV{Q} = 1;
push @foo::INC, "z";
$foo::_ = "SET";
print "own:",  join(",", sort keys %foo::SIG), "\n";
print "main:", (exists $SIG{B} || exists $SIG{P} ? "leaked" : "clean"), "\n";
print "env:",  (exists $ENV{Q} ? "leaked" : "clean"), "\n";
print "inc:",  scalar(@INC), "/", scalar(@foo::INC), "\n";
print "u:",    $_, "\n";
print "slice:", scalar(grep { defined } @foo::SIG{qw(P Q)}), "\n";
PL

both_agree('#700 `local` of a literal foo::-qualified global localizes FOO\'s', <<'PL');
$SIG{A} = "mainA";
@INC = ("i0");
sub show { return join(",", sort keys %foo::SIG) . "/" . join(",", @foo::INC) }
print "0=", show(), "\n";
{
  local $foo::SIG{C} = 1;
  print "1=", show(), " main:", (exists $SIG{C} ? "leaked" : "clean"), "\n";
}
{
  local %foo::SIG = (D => 1);
  local @foo::INC = ("z");
  print "2=", show(), " mainc:", scalar(@INC), "\n";
}
print "3=", show(), " mainc:", scalar(@INC), "\n";
PL

both_agree('#700 inverse: main-qualified, root-qualified and unqualified keep the magic', <<'PL');
$SIG{A} = "mainA";
$ENV{PCL700} = "mainE";
@INC = ("i0", "i1");
$_ = "U";
print "mq:",   (exists $main::SIG{A} ? "shared" : "separate"), "\n";
print "root:", (exists $::SIG{A} ? "shared" : "separate"), "\n";
print "mqe:",  (exists $main::ENV{PCL700} ? "shared" : "separate"), "\n";
print "mqi:",  scalar(@main::INC), "\n";
print "mqu:",  (defined $main::_ ? $main::_ : "undef"), "\n";
package Foo;
print "uq:",   (exists $SIG{A} ? "shared" : "separate"), "\n";
print "uqe:",  (exists $ENV{PCL700} ? "shared" : "separate"), "\n";
print "uqi:",  scalar(@INC), "\n";
print "uqu:",  (defined $_ ? $_ : "undef"), "\n";
PL

# ---------------------------------------------------------------------------
# Rows 14-15, task #701: %ENV and %INC are MARKERS, not hash tables.
#
# The runtime binds %ENV to the symbol `%ENV-MARKER%` and every hash primitive
# has an arm that talks to the real process environment.  `%p-symref-hash`
# asked `hash-table-p` alone, read the marker as "not initialised yet" and
# REPLACED it with a fresh empty table — so the FIRST `%{"main::ENV"}` in a
# program destroyed the environment for the rest of the run ($ENV{PATH} undef,
# `keys %ENV` 0, and a child inherited nothing).  ONE marker predicate now
# answers for every site (rule 11), and a bound value that is neither a table
# nor a marker DIES naming the symbol rather than being discarded (rule 12).
#
# Row 15 keeps #685's half honest: a FOREIGN-qualified `%{"foo::ENV"}` is
# still a package hash of its own and never touches the environment.

both_agree('#701 %{"main::ENV"} / %{"main::INC"} are the real ones, and SURVIVE', <<'PL');
no strict 'refs';
$ENV{PCL701} = "v1";
$INC{"aa.pm"} = "aa";
print "1=", (exists ${"main::ENV"}{PCL701} ? "shared" : "separate"), "\n";
print "2=", (exists ${"main::INC"}{"aa.pm"} ? "shared" : "separate"), "\n";
print "3=", (exists ${"ENV"}{PCL701} ? "shared" : "separate"), "\n";
print "4=", (exists $ENV{PCL701} ? "alive" : "DESTROYED"), "\n";
${"main::ENV"}{PCL701B} = "v2";
print "5=", ($ENV{PCL701B} // "lost"), "\n";
delete ${"main::ENV"}{PCL701};
print "6=", (exists $ENV{PCL701} ? "still" : "deleted"), "\n";
my $n = 0; while (my ($k, $v) = each %{"main::ENV"}) { $n++ }
print "7=", ($n > 0 ? "iterated" : "none"), "\n";
%ENV = (ONLY => "one");
print "8=", scalar(keys %ENV), " ", ($ENV{ONLY} // "u"), " ",
            (exists ${"main::ENV"}{ONLY} ? "shared" : "separate"), "\n";
PL

both_agree('#701/#685 inverse: %{"foo::ENV"} is foo\'s own and leaves the environment alone', <<'PL');
no strict 'refs';
$ENV{PCL701C} = "v";
print "1=", (exists ${"foo::ENV"}{PCL701C} ? "leaked" : "separate"), "\n";
${"foo::ENV"}{Z} = 1;
print "2=", (exists $ENV{Z} ? "leaked" : "clean"), "\n";
print "3=", (exists $ENV{PCL701C} ? "alive" : "DESTROYED"), "\n";
print "4=", scalar(keys %{"foo::ENV"}), "\n";
PL

# ---- $#{'name'} — the symbolic LAST-INDEX (task #1249(2), s473h) ---------
# A CL string IS a vector, so p-array-last-index's vectorp arm answered the
# NAME's length (7 for 'main::ga') where perl says 2.  Both the read and the
# write go through the one resolver @{"name"} uses (%p-symref-array).

both_agree('#1249(2) $#{"main::ga"} reads the array\'s last index', <<'PL');
no strict 'refs';
our @ga = (1,2,3);
my $n = 'main::ga';
print "1=", $#{'main::ga'}, "\n";
print "2=", $#{'ga'}, "\n";
print "3=", $#{$n}, "\n";
PL

both_agree('#1249(2) $#{"main::gb"} = N resizes the array', <<'PL');
no strict 'refs';
our @gb = (1,2,3,4);
$#{'main::gb'} = 1;
print "1=", scalar(@gb), " @gb\n";
$#{'main::gb'} = 3;
print "2=", scalar(@gb), " ", (defined $gb[3] ? "def" : "undef"), "\n";
PL

both_agree('#1249(2) $#{"never::declared"} is -1', <<'PL');
no strict 'refs';
print "1=", $#{'main::never_declared_gz'}, "\n";
print "2=", scalar(@{'main::never_declared_gz'}), "\n";
PL

# ---- my $v = ${"name"} holding a REFERENCE (task #3394, s518e) -----------
# The symbolic read handed back the cell's bare VALUE; a hash table / array
# vector there was then copied as %h / @a in scalar context (a count) and a
# blessed one lost its class -- Type::Library's
# `${"$class\::META"} ||= bless {}, $class` answered '' on every later call.

both_agree('#3394 my $v = ${"P::x"} keeps a reference, blessed or not', <<'PL');
no strict 'refs';
${"L::A"} = bless {}, "L"; my $a1 = ${"L::A"}; print "1=", ref($a1), "\n";
${"L::C"} = {a => 1}; my $c1 = ${"L::C"}; print "2=", ref($c1), " $c1->{a}\n";
${"L::D"} = [1, 2]; my $d1 = ${"L::D"}; print "3=", ref($d1), " @$d1\n";
${"L::F"} = sub { 9 }; my $f1 = ${"L::F"}; print "4=", ref($f1), " ", $f1->(), "\n";
${"L::E"} = \"s"; my $e1 = ${"L::E"}; print "5=", ref($e1), " $$e1\n";
${"L::S"} = "plain"; my $s1 = ${"L::S"}; print "6=", $s1, "\n";
sub meta { ${"$_[0]\::META"} ||= bless {}, $_[0] }
my $m1 = meta("K"); $m1->{k} = 1; my $m2 = meta("K");
print "7=", ref($m2), " ", ($m2->{k} // "u"), " ", ($m1 == $m2 ? "same" : "differ"), "\n";
my $copy = ${"L::C"}; $copy = 5; print "8=", ref(${"L::C"}), "\n";
PL

# ---- #5353 (s543m): a RAW number is a symbolic name --------------------------
# `${ +1 }` is perl's rv2sv of a non-reference: the variable named by the
# number's STRING, `$1` -- read, read-only write, strict refs' fatal.  A number
# never reaches p-cast-$ as a hard reference unboxed, so the raw value is the
# safe half; a BOX holding a number (`${ $one }` with `\$one` taken) is still
# indistinguishable from a referent box out of a container (#551) and is not
# asserted here.  The hard-reference controls (`${ $h{k} }`, `${ \ 7 }`) and
# the aggregate / code twins were already right.  FAILS on the base 9fc6583b.

both_agree('#5353 ${ NUMBER } reads the variable the number names', <<'PL');
no warnings; no strict 'refs';
"abc" =~ /(b)(c)/;
my $one = 1; my $two = 2; my $n = 9;
@2 = (7, 8); %9 = (k => 'v'); *{"9"} = sub { "nine" };
$0 = "zero";
print "a ", ${ +1 }, "|", ${ "1" }, "|", ${ $one }, "|", $$one, "\n";
print "b ", ${ 1.5 } // 'u', "|", ${ +0 }, "|", ${ \ 1 }, "\n";
print "c ", join(",", @{ +2 }), "|", ${ +9 }{k} // 'u', "|", &{ +9 }(), "\n";
print "d ", join(",", @{ $two }), "|", ${ $n }{k} // 'u', "|", &{ $n }(), "\n";
print "e ", ${ $one + 1 }, "|", ${ 3 - 2 }, "\n";
sub num { 1 } my %h = (k => \42); my @a = (\43);
print "f ", ${ num() }, "|", ${ $h{k} }, "|", ${ $a[0] }, "\n";
my $r = eval { ${ +1 } = 5; 1 } ? "wrote" : "died: " . ($@ =~ /read-only/ ? "read-only" : $@);
print "g $r\n";
{ use strict 'refs'; my $s = eval { my $x = ${ +1 }; 1 } ? "ok" : ($@ =~ /Can't use string \("1"\) as a SCALAR ref/ ? "strict-die" : "other: $@"); print "h $s\n"; }
PL

# ---- #7243 (s553h): `package main;` lowered IN PLACE under another section ----
# A name of main was always spelled bare, as if main were the reader's package:
# in an eval text run from package AH (its unit is read in AH), in the sub
# body, `if` block or do block of AH in a file, `mm()` / `\&mm` / an `our` /
# a sub definition / a `use constant` were AH's.  Every other package was
# right.  Pl::Environment::must_spell_package is the one predicate.  The loop
# runs one text twice (the eval cache) and one text from two packages.
both_agree('#7243 `package main;` in an eval text run from another package', <<'PL');
no warnings; sub mm { "m" } our $g = "mg"; sub AH::mm { "ahm" } $AH::g = "ahg";
package AH; my $n = 0; sub sh { print ++$n, " @_\n" }
sh(eval q{package main; __PACKAGE__ . mm() . $g . "$g"}); sh((eval q{package main; \&mm})->());
sh((eval q{package main; sub { __PACKAGE__ . mm() }})->()); eval q{package main; our $nv = 7; sub newm { "n" . __PACKAGE__ } 1};
sh($main::nv, defined $AH::nv ? 1 : 0, main->can("newm") ? main::newm() : "-", AH->can("newm") ? 1 : 0);
sh(eval q{package P5; my $x = __PACKAGE__; package main; $x . __PACKAGE__ . mm() . $g}); sh(eval q{package main { our $bv = mm() } __PACKAGE__ . mm()}, $main::bv);
sh(eval q{package main; eval q{__PACKAGE__ . mm()} . eval q{package AH; __PACKAGE__ . mm()}}); sh(eval q{package P6; eval q{package main; __PACKAGE__ . mm()}});
eval q{package main; use constant KM => 3; use constant { KA => 1 }; 1}; sh(defined &main::KM ? 1 : 0, defined &AH::KM ? 1 : 0, defined &main::KA ? 1 : 0);
sub R::go { my $r = eval $_[0]; $r } for my $k (1, 2) { sh(eval q{package main; mm() . $k}, R::go(q{package main; mm()})) }
package main; AH::sh(eval q{package main; mm()}, R::go(q{package main; mm()}), R::go(q{__PACKAGE__}));
PL
both_agree('#7243 `package main;` in a sub body / if block / do block of another package in a file', <<'PL');
no warnings; sub mm { "m" } our $g = "mg"; our @l = (1);
package AH; sub mm { "ahm" } our $g = "ahg"; our @l = (1, 2);
sub t { package main; my $x = mm() . __PACKAGE__ . $g . scalar(@l) . "$g"; our $nn = 5; my $r = \&mm; use constant KZ => 9; $x . $r->() . KZ }
print t(), " ", defined $main::nn ? 1 : 0, defined $AH::nn ? 1 : 0, defined &main::KZ ? 1 : 0, defined &AH::KZ ? 1 : 0, "\n";
if (1) { package main; sub inm { 1 } our $q = 6; print mm(), $g, $q, "\n" }
print defined &main::inm ? 1 : 0, defined &AH::inm ? 1 : 0, "$main::q|$AH::q ", mm(), $g, "\n";
my $c = do { package main; [mm(), $g, &mm, sort byn 2, 1] }; sub main::byn { $b <=> $a } print "@$c\n";
PL
{
    my ($fh, $do) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh 'package main; our $dv = mm() . $g . __PACKAGE__; sub da { __PACKAGE__ } $dv';
    close $fh;
    both_agree('#7243 a `do FILE` of a file that starts `package main;`, called from another package', <<"PL");
no warnings; sub mm { "m" } our \$g = "mg"; package AH; sub mm { "ahm" } our \$g = "ahg";
print do "$do"; print "\\n", defined &main::da ? 1 : 0, defined &AH::da ? 1 : 0, "\$main::dv|\$AH::dv\\n";
print eval q{package P; do "$do"}, "\\n";
PL
}
