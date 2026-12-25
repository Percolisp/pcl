#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# runtime-name-hygiene-01.t — task #2100: a user sub named like one of the
# RUNTIME's own internal operators must not be hijacked at its call site.
#
# `Pl::ExprToCL`'s `%RUNTIME_NAMES` is NOT perl's builtin list: beside `print`
# and `reverse` it holds the runtime's own vocabulary — `flatten`, `hash`,
# `aref`, `aslice`, `box`, `setf`, `let`, `regex`, `subst`, `typeglob`, `cwd`,
# `reftype`, `weaken`, … — and a PLAIN call lowered to `p-NAME` on that table
# alone, so the user's sub was never reached:
#
#     sub hash { "user:@_" }  print hash(1,2);   # printed "12"  (SILENT)
#     sub flatten { ... }     flatten(1,2);      # CL program error
#     sub let { ... }         let(1);            # failed inside a MACROEXPANSION,
#                                                # taking the whole file with it
#
# 27 of the 36 such names failed; the method call and the `&NAME(...)` form
# were right all along, which is what located the bug in `cl_name`'s plain-call
# arm.  `sub flatten`, `sub hash`, `sub box`, `sub regex`, `sub exception`,
# `sub cwd` are everyday names.
#
# THE RULE: a name the program DECLARES is the user's, UNLESS it is a perl
# KEYWORD — perl calls the builtin for `sub reverse {…}; reverse(…)` unless it
# was imported or predeclared with `use subs` (#1870/#1992 own that half).
# "Is it a keyword" is MEASURED, not listed: `prototype("CORE::NAME")` DIES for
# a non-keyword, so the die is the discriminator
# (`Pl::PExpr::Config::is_core_keyword`).  The `CORE::NAME` spelling names the
# builtin unconditionally and is carried through as a separate flag — without
# it, lib/Cwd.pm's `sub cwd { CORE::cwd() }` called ITSELF and exhausted the
# binding stack.
#
# THE NAMES ARE DERIVED AT TEST TIME from the runtime's own export list, so a
# runtime operator added tomorrow is covered the day it is added.  All of them
# go into ONE program (one SBCL launch) and the whole output is compared with
# perl's.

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

plan tests => 25;

# ---- the names, derived from the TABLE THAT DECIDES ------------------------
# `%RUNTIME_NAMES` in Pl/ExprToCL.pm is what routes a plain call to `p-NAME`,
# so the set is read from there at test time: every entry that is a legal Perl
# identifier and that perl does NOT know as a keyword.  A runtime operator
# added to that table tomorrow joins this test the day it is added.
my @names;
{
    open my $fh, '<', "$project_root/Pl/ExprToCL.pm" or die "open ExprToCL: $!";
    my $in_table = 0;
    my $body     = '';
    while (my $l = <$fh>) {
        if (!$in_table) { $in_table = 1 if $l =~ /^my \%RUNTIME_NAMES\s*=\s*map .* qw\(/; next }
        last if $l =~ /^\);/;
        $body .= $l;
    }
    close $fh;
    $body =~ s/#.*//g;
    my %seen;
    for my $n (split ' ', $body) {
        next if $n !~ /\A[A-Za-z_][A-Za-z_0-9]*\z/;             # not an identifier
        next if $seen{$n}++;
        next if eval { my $p = prototype("CORE::$n"); 1 };      # a perl keyword
        push @names, $n;
    }
}
@names = sort @names;

cmp_ok(scalar(@names), '>=', 20,
       '%RUNTIME_NAMES holds at least 20 non-keyword identifiers to test (got '
     . scalar(@names) . ')');

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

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
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, $desc);
}

# ---- ONE program, every name, three call spellings each -------------------
my $prog = join('', map { "sub $_ { return \"user:\@_\" }\n" } @names)
         . join('', map { "print \"$_=\", $_(1,2), \"|\", main->$_(3), \"|\", &$_(4), \"\\n\";\n" }
                    @names);
both_agree($prog, 'a user sub of a runtime-internal name wins at every call spelling');

# ---- the cases the rule must NOT break ------------------------------------
both_agree(<<'P', 'a perl KEYWORD still wins over a user sub of the same name');
sub reverse { return "MINE" }
print "1 ", CORE::reverse("ab"), " ", &reverse("x"), "\n";
my $r = [1,2];
print "2 ", ref($r), "\n";
package Obj; sub new { bless {}, shift } sub hi { "hi" }
package main;
my $o = Obj->new;
print "3 ", ($o->can("hi") ? "can" : "cannot"), " ", ($o->isa("Obj") ? "isa" : "not"), "\n";
print "4 ", $o->can("hi")->($o), "\n";
P

# lib/Cwd.pm is `sub cwd { CORE::cwd() }`, and Scalar::Util's exports collide
# with the runtime's names too — an imported sub must still reach its shim.
both_agree(<<'P', 'an IMPORTED sub of a runtime name still reaches its shim');
use Cwd qw(cwd getcwd abs_path);
use Scalar::Util qw(reftype blessed looks_like_number);
print "1 ", (cwd() =~ m{/} ? "ok" : "BAD"), " ", (getcwd() =~ m{/} ? "ok" : "BAD"), "\n";
print "2 ", (abs_path(".") =~ m{/} ? "ok" : "BAD"), "\n";
my $r = [1,2];
print "3 ", reftype($r), " ", (blessed($r) // "undef"), "\n";
print "4 ", looks_like_number("3.5") ? 1 : 0, "\n";
P

# #3825: the call's TAIL (the *wantarray* bind, the #2636 copy-back) asked the
# name table while its HEAD asked cl_name, so a declared or imported sub named
# like a runtime operator was called as `pl-NAME` with NO context bind: as a
# call argument it ran in the statement's VOID context.  Test::Fatal's
# `exception { ... }` returned undef there (Try::Tiny returns nothing in void),
# so every `like exception { ... }, qr/.../` in a CPAN test failed.
both_agree(<<'P', 'a declared sub named like a runtime operator gets its caller\'s context (#3825)');
sub exception (&) { my $c = shift; $c->(); wantarray ? "list" : defined(wantarray) ? "scalar" : "void" }
sub hash { wantarray ? "L" : defined(wantarray) ? "S" : "V" }
sub show { print join(",", @_), "\n" }
show(exception { 1 });
show(exception { 1 }, "x");
show(hash(1), hash());
my $s = hash(); my @l = (hash()); print "$s @l\n";
P

# ---- #1611: the sub nobody DECLARED -----------------------------------------
# #2100 made a DECLARED (or imported) sub of a runtime-internal name win; a sub
# installed by a COMPUTED glob write is declared nowhere the compiler can see,
# and its call still lowered to the runtime operator.  Test::Deep builds
# `hash` / `array` / ... that way, so `Test::Deep::wrap` called the runtime's
# hash constructor and every second cmp_deeply of a hash died.  perl's rule:
# a word that is not a keyword, followed by `(` or used as a list operator,
# is a SUB CALL whether or not the sub was seen (Pl::ExprToCL::
# source_call_is_builtin; docs/ir-spec.md §10-name).
my $glob_prog = "BEGIN { no strict 'refs'; for my \$n (qw(@names)) "
              . "{ *{\"main::\$n\"} = sub { \"g-\$n(\@_)\" } } }\n"
              . join('', map { "print \"$_=\", $_(1,2), \"\\n\";\n" } @names);
both_agree($glob_prog, 'a sub a computed glob write installs is called by its plain name (#1611)');

both_agree(<<'P', 'the other call spellings of an undeclared runtime-name sub (#1611)');
BEGIN { no strict 'refs'; for my $n (qw(hash flatten exception box)) { *{"main::$n"} = sub { "g-$n(@_)" } } }
print "list-op ", hash 3, 4;
print "\nlist-op ", flatten 5, 6;
print "\nlist-op ", exception 7;
print "\n";
package Foo;
BEGIN { no strict 'refs'; *{"Foo::box"} = sub { "Foo-box(@_)" } }
print "pkg ", box(10), "|", Foo::box(11), "|", main::box(12), "\n";
package main;
print "qual ", Foo::box(13), "|", main::hash(14), "\n";
my @s = sort hash 3, 1, 2;
print "sort @s\n";
hash;
print "neg ", -hash(4), "\n";
print "meth ", main->hash(5), "\n";
print "amp ", &hash(6), "\n";
P

# The CONTROLS: a perl keyword keeps the builtin even with a user sub of its
# name declared before or after the call, and PCL's own shims reach the
# runtime's operators through the `CORE::` spelling (lib/Scalar/Util.pm,
# lib/Sub/Util.pm and the `:prototype` desugar -> CORE::__pcl_set_prototype;
# lib/File/Spec.pm -> CORE::cwd) -- a plain spelling there is a sub call now.
both_agree(<<'P', 'keywords stay builtins; the shims reach the runtime by CORE:: (#1611 controls)');
print "1 ", length("abc"), " ", uc("ab"), " ", join("-", 1, 2), " ", scalar(reverse("ab")), "\n";
my %h = (k => 1);
print "2 ", join(",", keys %h), " ", ref([]), " ", (defined(undef) ? "d" : "u"), "\n";
sub length { "MYLEN" }
sub uc { "MYUC" }
sub join { "MYJOIN" }
sub keys { "MYKEYS" }
sub ref { "MYREF" }
print "3 ", length("abcd"), " ", uc("cd"), " ", join("+", 3, 4), " ", ref({}), "\n";
require Scalar::Util;
sub f1 { 1 }
Scalar::Util::set_prototype(\&f1, q($$));
print "4 ", prototype(\&f1), "\n";
require Sub::Util;
Sub::Util::set_prototype('$;@', \&f1);
print "5 ", prototype(\&f1), "\n";
my $c1 = sub ($$) { 1 };
my $c2 = sub :prototype(\@) { 1 };
print "6 ", prototype($c1), " ", prototype($c2), "\n";
require File::Spec;
require Cwd;
my $d = Cwd::cwd();
print "7 ", (File::Spec->rel2abs("x") eq "$d/x" ? "ok" : "BAD"), " ",
      File::Spec->abs2rel("$d/a/b"), "\n";
P

# The real modules the bug was found in (#1611: Test::Deep's `hash`; Test::Fatal's
# `exception`, the s481b filing).  Neither is on CI's stock machine, so the row
# skips there.  STDOUT only: Test::Deep::Cache::Simple's `weaken` sites print a
# known-harmless detector line on stderr (docs/detector-measurement-s513d.md).
SKIP: {
    skip 'Test::Fatal / Test::Deep not installed', 1
        unless eval { require Test::Fatal; 1 } && eval { require Test::Deep; 1 };
    my $src = write_pl(<<'P');
use strict; use warnings;
use Test::Fatal;
use Test::Deep qw(cmp_deeply);
use Test::More tests => 5;
like(exception { die "boom\n" }, qr/^boom/, 'exception { die } returns the error');
is(exception { 1 }, undef, 'exception { 1 } is undef');
is(ref(Test::Deep::wrap({ pi => 1 })), 'Test::Deep::Hash', 'wrap of a hash is a Test::Deep::Hash');
cmp_deeply({ pi => 1 }, { pi => 1 }, 'cmp_deeply of a hash');
cmp_deeply({ pi => 1, x => [1, 2] }, { pi => 1, x => [1, 2] }, 'a second cmp_deeply of a hash');
P
    my $perl = `perl $src 2>/dev/null`;
    my $cl_code = PCLCore::transpile("$pl2cl $src");
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $pcl = `sbcl @sbcl_rt --load $cl_file 2>/dev/null`;
    $pcl =~ s/^;.*\n//gm;
    $pcl =~ s/^PCL Runtime loaded\n//gm;
    is($pcl, $perl, 'Test::Fatal exception {} and Test::Deep cmp_deeply of hashes, as perl (#1611)');
}

# SHAPES: what reaches `p-` and what does not.
{
    my $cl = PCLCore::transpile("$pl2cl " . write_pl(<<'P'));
my $c = sub ($$) { 1 };
my $d = sub :prototype($) { 1 };
my $e = sub :lvalue { 1 };
sub length { 1 }
print length("x");
BEGIN { *{"main::hash"} = sub { 1 } }
print hash(1);
P
    like($cl, qr/\(pl-hash 1\)/,    'an undeclared non-keyword call is the sub `(pl-hash 1)`');
    unlike($cl, qr/\(p-hash 1\)/,   '... and never the runtime operator');
    like($cl, qr/\(p-length "x"\)/, 'a perl keyword with a user sub of its name stays the builtin');
    my $protos = () = $cl =~ /\(p-__pcl_set_prototype\s/g;
    is($protos, 2, 'both anonymous-sub prototype registrations reach the runtime (compiler-built head + CORE:: text)');
    like($cl, qr/\(p-__pcl_set_attributes\s/, 'the anonymous-sub attribute registration reaches the runtime');
    unlike($cl, qr/pl-__pcl_set_/,  'no compiler-built registration became a sub call');
}

# #4601 (s536g): `cwd` / `getcwd` are Cwd's functions, which perl declares
# WITHOUT a prototype -- never core arity.  A list-operator call of a
# glob-installed or a user sub of that name takes its arguments (the core
# table's `cwd => 0` split `cwd 1, 2` and DROPPED the statement), and the
# imported one is still a term before an operator, as in perl.
both_agree(<<'P', '#4601 a user / glob-installed cwd or getcwd is a list operator');
BEGIN { no strict 'refs'; *{"main::cwd"} = sub { "g-cwd(@_)" } }
print "1 ", cwd 1, 2;
print "\n";
sub getcwd { "my-getcwd(@_)" }
print "2 ", getcwd(3), " ", getcwd 4, 5;
print "\n";
P

both_agree(<<'P', '#4601 the imported cwd / getcwd: terms before an operator, a list operator before a list');
use Cwd;
my $d = cwd();
my @p = (cwd, 1);
print "3 ", (cwd . "/x" eq "$d/x" ? "ok" : "no"), " ", (cwd eq $d ? "ok" : "no"), " ", scalar(@p),
  " ", ((cwd 1, 2) eq $d ? "ok" : "no"), " ", (getcwd eq $d ? "ok" : "no"), " ", (Cwd::cwd() eq $d ? "ok" : "no"), "\n";
P

# #4603 (s536g): a FEATURE-GATED keyword (`say` `fc` `isa` `evalbytes`,
# measured from feature.pm) is one only where its feature is in force.
# Without the feature a user sub of the name is called (it printed `x`,
# lowercased, answered nothing); under `no feature` the word is an ordinary
# identifier even with no sub (perl dies "Undefined subroutine"); where the
# file's own pragmas say nothing and no sub of the name is known, the keyword
# stands (a BEGIN-time `feature->import` the compiler cannot read).
both_agree(<<'P', '#4603 a user sub named like a feature-gated keyword is called without the feature');
sub say { print "MYSAY(@_)\n" } say("x");
sub fc  { "MYFC(@_)" }  print fc("AB"), "\n";
sub isa { "MYISA(@_)" } print isa(1,2), "\n";
sub evalbytes { "MYEB(@_)" } print evalbytes("1+1"), "\n";
print CORE::fc("AB"), "\n";
{ use feature 'say'; say "builtin-say"; }
say "back";
{ use feature 'fc'; print fc("CD"), "\n"; }
P

both_agree(<<'P', '#4603 no feature = an ordinary identifier; an unread feature import keeps the keyword; a sub declared below is called');
BEGIN { require feature; 'feature'->import('fc'); }
print "1 ", fc("AB"), "\n";
print "2 ", say_it(), "\n";
sub say_it { say("later") }
sub say { "MYSAY(@_)" }
{ no feature 'fc'; local $@; eval { fc("eeyup") }; print "3 ", ($@ =~ /Undefined subroutine &main::fc/ ? "died" : "no-die"), "\n"; }
use feature 'say';
say "4 builtin";
{ no feature 'say'; print "5 ", say("x"), "\n"; }
my $o = bless {}, 'Foo';
{ use feature 'isa'; print "6 ", ($o isa Foo ? 1 : 0), "\n"; }
print "7 ", CORE::say("core"), "\n";
P

both_agree(<<'P', '#4603 a user say / fc where they are no keyword take no implicit $_');
sub say { print "n=", scalar(@_), "\n"; 5 }
$_ = "topic";
say;
my $r = say();
print "r=$r\n";
sub fc { "MYFC(@_)" }
print "fc=", fc, "\n";
P

# #4703 (s537a): the PARSE of a paren-less call follows the same answer --
# where `fc` / `evalbytes` is the user's sub it is a LIST operator (`(fc 1, 2)`
# is fc(1, 2); it was the builtin's named unary, fc(1) and 2), its arguments
# take a user sub's LIST context, and `say FH LIST` with a user `say` is
# perl's indirect object FH->say(LIST) = IO::Handle::say, the builtin (the
# user's sub was handed the `:fh` marker).  A ($)-prototyped user sub stays a
# named unary; the feature-ON spellings keep the builtin.  INVERSE: main
# 4a39a1c7 prints `2 fc(1) 2` / `say(fh STDOUT 1)`; main 23f0f917 (re-probed
# s539) DIES at `my @i = (isa 1, 2);` ("statement not supported ... Fell through").
both_agree(<<'P', '#4703 a gated keyword that is the user sub parses as a list operator; say FH is the builtin');
sub fc { "fc(" . join(" ", @_) . ")" }
sub evalbytes { "eb(" . join(" ", @_) . ")" }
sub say { print "say(" . join(" ", @_) . ")\n"; 1 }
my @a = (fc 1, 2); print "1 ", scalar(@a), " @a\n";
my @c = (evalbytes 5, 6); print "2 ", scalar(@c), " @c\n";
my @arr = (1, 2, 3); print "3 ", fc(@arr, 4), " ", fc(reverse("ab", "cd")), "\n";
my @e = (fc "x", "y"); my @k = (fc 1 < 2, 3); print "4 @e | @k\n";
my $r = fc "a" . "b"; print "5 $r ", (fc 1) . "z", "\n";
say STDOUT 6;
my @s = (say 7, 8);
{ use feature 'fc'; my @f = (fc "AB", "CD"); print "9 @f\n"; }
{ use feature 'say'; say STDOUT "10 kw"; }
sub isa { "isa(" . join(" ", @_) . ")" }
my @i = (isa 1, 2); print "11 ", scalar(@i), " @i ", (main->isa("main") ? "y" : "n"), "\n";
P
both_agree(<<'P', '#4703 a ($)-prototyped user fc stays a named unary (control)');
sub fc($) { "fc(" . join(" ", @_) . ")" }
my @a = (fc 1, 2); print "1 ", scalar(@a), " @a\n";
my @h = (fc 9 + 1, 2); print "2 @h\n";
P

# #7426: `isa` is an INFIX keyword, so as a call head it is always the sub of
# that name, one installed at run time (`push @EXPORT`, a computed glob write)
# included; it reached the runtime's two-argument isa and died of a Lisp
# argument count.  With no such sub it is perl's "Undefined subroutine".
both_agree(<<'P', '#7426 isa(...) calls the sub a run-time export installed');
BEGIN {
  package TDx; $INC{'TDx.pm'} = 1; require Exporter; our @ISA = 'Exporter';
  our @EXPORT = qw(all); push @EXPORT, 'is' . 'a';
  sub all { bless [@_], 'TDA' }
  *{'TDx::is' . 'a'} = sub { @_ == 1 ? bless([@_], 'TDI') : UNIVERSAL::isa($_[0], $_[1]) };
}
use TDx;
my $o = bless [], 'Q';
print ref(isa('Q')), " ", (isa($o, 'Q') ? 1 : 0), (isa($o, 'R') ? 1 : 0), " ", ref(all(isa('Q'), 2)), "\n";
print $o->isa('Q') ? 1 : 0, UNIVERSAL::isa($o, 'Q') ? 1 : 0, "\n";
{ use feature 'isa'; print "infix ", ($o isa Q ? 1 : 0), ($o isa R ? 1 : 0), "\n"; }
{ package None; my $r = eval { isa('Q', 'R'); 1 }; print $r ? "lived" : $@ =~ /^Undefined subroutine &None::isa/ ? "undefined sub" : $@, "\n"; }
P

# #7527: which sub of `WORD1 WORD2 ...' perl calls (toke.c S_intuit_method), one
# program per block.  `new' before a word asked nothing about a `sub new' of its
# own package, so `new blessed $me' was the method call; a class the compiler
# cannot see (later in the file, made by an eval) stays the class.
both_agree(<<'P', '#7527 the WORD1 WORD2 table: a method of the class, or the sub');
no strict; no warnings;
{ package M1; print '1 ';   # n01_new_class
  package Foo1; sub new { my $c = shift; bless [@_], $c } package M1; my $o = new Foo1; print ref($o), scalar(@$o), "\n"; }
{ package M2; print '2 ';   # n02_new_class_parens
  package Foo2; sub new { my $c = shift; bless [@_], $c } package M2; my $o = new Foo2(1); print ref($o), "@$o\n"; }
{ package M3; print '3 ';   # n03_new_qual_bare
  package Foo3::Bar; sub new { my $c = shift; bless [@_], $c } package M3; my $o = new Foo3::Bar 1, 2; print ref($o), "@$o\n"; }
{ package M4; print '4 ';   # n04_new_qual_parens
  package Foo4::Bar; sub new { my $c = shift; bless [@_], $c } package M4; my @l = (new Foo4::Bar(1), 2); print scalar(@l), ref($l[0]), "\n"; }
{ package M5; print '5 ';   # n05_new_blessed_declared
  package Foo5; use Scalar::Util 'blessed'; sub new { my $c = shift; bless { a => [@_] }, $c } sub k { my $me = shift; my $c = new blessed $me; $c } package M5; print ref(Foo5->new->k), "\n"; }
{ package M6; print '6 ';   # n10_new_declared_here
  package Foo6; sub new { my $c = shift; bless [@_], $c } package Bar6; sub new { "own(@_)" } my $o = new Foo6 1; print ref($o) || $o, "\n"; }
{ package M7; print '7 ';   # n11_new_lower_known
  package foo7; sub new { my $c = shift; bless [@_], $c } package M7; my $o = new foo7 1; print ref($o), "@$o\n"; }
{ package M8; print '8 ';   # n13_new_caps
  package CGIX8; sub new { my $c = shift; bless [@_], $c } package M8; my $o = new CGIX8; print ref($o), "\n"; }
{ package M9; print '9 ';   # n14_new_fat
  sub f { my %h = @_; join ',', map { "$_=$h{$_}" } sort keys %h } print f(new => 1, old => 2), "\n"; }
{ package M10; print '10 ';   # n15_new_declared_fat
  package P10; sub new { "n(@_)" } my @x = (new Foo => 1); print "@x\n"; }
{ package M11; print '11 ';   # n16_new_declared_arg_sub
  package P11; sub new { "n(@_)" } sub low { "l(@_)" } my $x = new low 5; print "$x\n"; }
{ package M12; print '12 ';   # m02_meth_scalar_parens
  package Foo12; sub meth { "m(" . ref(shift) . "@_)" } package M12; my $obj = bless [], 'Foo12'; my $r = meth $obj (1); print "$r\n"; }
{ package M13; print '13 ';   # m03_meth_class
  package Foo13; sub meth { "m(@_)" } package M13; my $r = meth Foo13 1, 2; print "$r\n"; }
{ package M14; print '14 ';   # m04_declared_word_class
  package Foo14; sub meth { "m(@_)" } package M14; sub meth { "own(@_)" } my $r = meth Foo14 1, 2; print "$r\n"; }
{ package M15; print '15 ';   # m05_declared_word_scalar
  sub meth { "own(@_)" } my $x = 5; my $r = meth $x, 1; print "$r\n"; }
{ package M16; print '16 ';   # m06_declared_word_undef_class
  no strict; sub meth { "own(@_)" } my $r = meth Unknown; print "$r\n"; }
{ package M17; print '17 ';   # m08_declared_and_class_is_sub
  package Foo17; sub meth { "m(@_)" } package M17; sub Foo17 { "subFoo(@_)" } sub meth { "own(@_)" } my $r = meth Foo17 1; print "$r\n"; }
{ package M18; print '18 ';   # m10_upper_word_declared
  package Foo18; sub METH { "m(@_)" } package M18; sub METH { "own(@_)" } my $r = METH Foo18 1, 2; print "$r\n"; }
{ package M19; print '19 ';   # m11_fat_after_class
  sub meth { "own(@_)" } my $r = meth Foo => 1; print "$r\n"; }
{ package M20; print '20 ';   # m12b_star_proto
  package Foo20; sub meth { "m(@_)" } package M20; sub meth (*;@) { "own(@_)" } my $r = meth Foo20, 1; print "$r\n"; }
{ package M21; print '21 ';   # m15_qual_parens
  package A21::B; sub meth { "m(@_)" } package M21; my $r = meth A21::B(1, 2); print "$r\n"; }
{ package M22; print '22 ';   # m16_lower_class
  package low22; sub meth { "m(@_)" } package M22; my $r = meth low22 1; print "$r\n"; }
{ package M23; print '23 ';   # m17_import
  package lowmod23; sub import { shift; print "imp(@_)\n" } package M23; import lowmod23 1, 2; }
{ package M24; print '24 ';   # m18_in_list
  package Foo24; sub meth { "m(@_)" } package M24; my @l = (meth Foo24, 'x'); print join('|', @l), "\n"; }
{ package M25; print '25 ';   # m19_imported_second
  package Foo25; sub meth { "m(@_)" } package M25; use Scalar::Util 'blessed'; sub meth { "own(" . ($_[0] // 'u') . ")" } my $o = bless [], 'Foo25'; my $r = meth blessed $o; print "$r\n"; }
{ package M26; print '26 ';   # p01_print_block
  my $fh = \*STDOUT; print {$fh} "a", "b\n"; }
{ package M27; print '27 ';   # p02_print_scalar
  my $fh = \*STDOUT; print $fh "a", "b\n"; }
{ package M28; print '28 ';   # p03_print_word
  print STDOUT "a", "b\n"; }
{ package M29; print '29 ';   # p04_print_word_parens
  print STDOUT ("a", "b\n"); }
{ package M30; print '30 ';   # p05_print_lower_handle
  open(my $d, '>&', \*STDOUT); no strict; open(out, '>&', \*STDOUT); $| = 1; print out "x\n"; close out; }
{ package M31; print '31 ';   # p06_print_sub_word
  sub Foo { "sub(@_)" } print Foo "x"; print "\n"; }
{ package M32; print '32 ';   # p08_print_class_new
  package Foo32; sub new { my $c = shift; bless [@_], $c } package M32; print ref(new Foo32 1), "\n"; }
{ package M33; print '33 ';   # s01_sort_word
  sub by { $b <=> $a } my @r = sort by 1, 3, 2; print "@r\n"; }
{ package M34; print '34 ';   # s02_sort_scalar
  my $by = sub { $b <=> $a }; my @r = sort $by 1, 3, 2; print "@r\n"; }
{ package M35; print '35 ';   # s03_sort_word_parens
  sub by { $b <=> $a } my @r = sort by (1, 3, 2); print "@r\n"; }
{ package M36; print '36 ';   # s04_sort_sub_call
  sub lst { (3, 1, 2) } my @r = sort(lst()); print "@r\n"; }
{ package M37; print '37 ';   # s05_sort_fat
  my @r = sort by => 'a'; print "@r\n"; }
{ package M38; print '38 ';   # later_bare
  my $o = new Foo38; print ref $o, "\n"; package Foo38; sub new { my $c = shift; bless [@_], $c } }
{ package M39; print '39 ';   # later_parens
  my $o = new Foo39(1); print ref $o, "@$o\n"; { package Foo39; sub new { my $c = shift; bless [@_], $c } } }
{ package M40; print '40 ';   # later_qual
  my $o = new Foo40::Bar 1, 2; print ref $o, "@$o\n"; { package Foo40::Bar; sub new { my $c = shift; bless [@_], $c } } }
{ package M41; print '41 ';   # eval_class
  eval q{package Foo41; sub new { my $c = shift; bless [@_], $c } 1} or die; my $o = new Foo41 1, 2; print ref $o, "@$o\n"; my $p = new Foo41; print ref $p, "\n"; my $q = new Foo41(3); print "@$q\n"; }
{ package M42; print '42 ';   # own_new_eval_class
  package K42; BEGIN { eval q{package Ev42; sub new { "ev(@_)" } 1} } sub new { "own(@_)" } sub t { my $i = new Ev42 1, 2; $i } package M42; print K42->t, "\n"; }
{ package M43; print '43 ';   # own_new_self
  package K43; sub new { my $c = shift; bless [@_], $c } sub twin { my $o = new K43 5; $o->[0] } package M43; print K43->twin, "\n"; }
{ package M44; print '44 ';   # own_new_class_and_sub
  package Foo44; sub new { "foo(@_)" } package K44; sub Foo44 { "subFoo(@_)" } sub new { "own(@_)" } my $x = new Foo44 1; print "$x\n"; }
{ package M45; print '45 ';   # own_new_const
  package Foo45; sub new { "foo(@_)" } package K45; use constant CLS => 'Foo45'; sub new { "own(@_)" } my $x = new CLS; print "$x\n"; }
{ package M46; print '46 ';   # own_new_core_word
  package K46; sub new { "own(@_)" } my $x = new lc 'ABC'; print "$x\n"; my $y = new ref []; print "$y\n"; }
{ package M47; print '47 ';   # own_new_imported
  package K47; use Scalar::Util qw(blessed reftype); sub new { "own(" . join(',', map { $_ // 'u' } @_) . ")" } my $x = new blessed(bless [], 'Z'); print "$x\n"; my $y = new reftype [], 2; print "$y\n"; }
# s555o (#6636 #7870 #7871): an ALL-CAPS method word, `Foo::', a class only `require'd, and the readings that stay
sub t(&) { my $c = shift; my $r = eval { $c->(); 1 }; print 'DIED ', $@ =~ s/ at .*//sr, "\n" if !$r }
{ package N48; print '48 '; package Foo48; sub METH { "m(@_)" } package N48; main::t { my $r = METH Foo48 1, 2; print "$r\n" }; }
{ package N49; print '49 '; package Foo49; sub meth { "m(@_)" } package N49; main::t { my $r = meth Foo49:: 1; print "$r\n" }; }
{ package N50; print '50 '; package Plain50::Master; sub PRELOAD { my $c = shift; "preload $c @_" } package Plain50; sub PRELOAD { my $c = shift; "p $c @_" } package N50;
  main::t { my $r = PRELOAD Plain50::Master qw(a b); print "$r\n" }; }
{ package N51; print '51 '; main::t { my $r = PRELOAD Plain50::Master 'e'; print "$r\n" }; }
{ package N52; print '52 '; main::t { my $r = PRELOAD Plain50 'h'; print "$r\n" }; }
{ package N53; print '53 '; main::t { my $r = PRELOAD Plain50; print "$r\n" }; }
{ package N54; print '54 '; main::t { my @r = (PRELOAD Plain50, 'x'); print "@r\n" }; }
{ package N55; print '55 '; main::t { my @r = (PRELOAD Plain50('y'), 'x'); print "@r\n" }; }
{ package N56; print '56 '; main::t { my $r = PRELOAD Plain50::Master('y') . '!'; print "$r\n" }; }
{ package N57; print '57 '; main::t { my $r = METH Foo48:: 1, 2; print "$r\n" }; }
{ package N58; print '58 '; main::t { my $r = meth Foo49::; print "$r\n" }; }
{ package N59; print '59 '; main::t { my @r = (meth Foo49::(1), 2); print "@r\n" }; }
{ package N60; print '60 '; package Foo60; sub new { my $c = shift; "new(@_)" } package N60; main::t { my $r = new Foo60:: 1; print "$r\n" }; }
{ package N61; print '61 '; main::t { my $r = new Foo60::(1, 2) ; print "$r\n" }; }
{ package N62; print '62 '; sub chk { "chk(@_)" } main::t { my $r = chk Foo60::, 1; print "$r\n" }; }
{ package N63; print '63 '; sub chk { "chk(@_)" } main::t { my $r = chk Unseen::Pkg, 1; print "$r\n" }; }
{ package N64; print '64 '; sub chk { "chk(@_)" } main::t { my $r = chk 'Foo60', 1; print "$r\n" }; }
{ package N65; print '65 '; main::t { print STDOUT Foo60->new(3), "\n" }; }
{ package N66; print '66 '; open(LOG66, '>&', \*STDOUT); main::t { print LOG66 Foo60->new(4), "\n" }; close LOG66; }
{ package N67; print '67 '; sub Foo67 { "sub(@_)" } main::t { print STDOUT Foo67 "x"; print "\n" }; }
{ package N68; print '68 '; use constant DEBUG => 7; main::t { my @r = (DEBUG, Foo60->new(5)); print "@r\n" }; }
{ package N69; print '69 '; package P69; sub mk { return Foo60->new(6) } package N69; main::t { print P69::mk(), "\n" }; }
{ package N70; print '70 '; package Srt70; sub cmp { $_[0] } sub num { $::a <=> $::b } package main; main::t { my @r = sort Srt70::num 3, 1, 2; print "@r\n" }; }
{ package N71; print '71 '; main::t { my $i = 0; LINE: for my $x (1, 2, 3) { $i++; next LINE if $x < 3 } print "$i\n" }; }
{ package N72; print '72 '; main::t { my %h = (METH => Foo48, k => 1); print join(',', map { "$_$h{$_}" } sort keys %h), "\n" }; }
{ package N74; print '74 '; main::t { my $r = do { METH Foo48 5 }; print "$r\n" }; }
{ package N75; print '75 '; sub ret { return METH Foo48 6 } main::t { print ret(), "\n" }; }
{ package N76; print '76 '; main::t { print METH Foo48 7; print "\n" }; }
{ package N77; print '77 '; main::t { print PRELOAD Plain50; print "\n" }; }
{ package N78; print '78 '; main::t { my $x = 1 && METH Foo48 8; print "$x\n" }; }
{ package N79; print '79 '; main::t { my $x = METH Foo48 9 or die; print "$x\n" }; }
{ package N80; print '80 '; main::t { if (METH Foo48 1) { print "yes\n" } }; }
{ package N81; print '81 '; sub PRELOAD { "own(@_)" } main::t { my $r = PRELOAD Plain50 'h'; print "$r\n" }; }
{ package N82; print '82 '; sub HND(*;@) { "own(@_)" } main::t { my $r = HND Plain50, 'h'; print "$r\n" }; }
{ package N85; print '85 '; package # hide from pause
    Hid85::Master;
  sub PRE { my $c = shift; "pre $c @_" } package N85; main::t { my $r = PRE Hid85::Master qw(open close); print "$r\n" }; }
{ package N86; print '86 '; package Low86; sub import { shift; print "imp(@_)\n" } package N86; main::t { import Low86 qw(a b); }; }
{ package N87; print '87 '; main::t { import Low86; }; }
{ package N88; print '88 '; main::t { import Low86 (1, 2); }; }
{ package N89; print '89 '; main::t { import Low86:: 5; }; }
{ package N91; print '91 '; opendir DIR91, '.'; main::t { my @f = readdir DIR91; print @f ? "f\n" : "none\n" }; closedir DIR91; }
{ package N92; print '92 '; main::t { my @l = (1, METH Foo48 2, 3); print scalar(@l), "@l\n" }; }
{ package N93; print '93 '; main::t { my $r = METH Foo48 map { $_ + 1 } 1, 2; print "$r\n" }; }
{ package N94; print '94 '; main::t { my $h = { a => METH Foo48 1 }; print "$h->{a}\n" }; }
{ package N95; print '95 '; main::t { PRELOAD Plain50::Master 'st'; print "st\n" }; }
{ package N96; print '96 '; main::t { meth Foo49:: 1; print "st\n" }; }
{ package N97; print '97 '; main::t { my $r = lc METH Foo48 1; print "$r\n" }; }
{ package N98; print '98 '; main::t { print {*STDOUT} METH Foo48 1; print "\n" }; }
package Foo99; sub new { my $c = shift; "new($c @_)" } sub METH { "m(@_)" } sub check { "cm(@_)" } sub name { "name(@_)" } package main;
{ package N99; print '99 '; sub check { "own(@_)" } main::t { print check('Foo99', 1), "\n" }; }
{ package N100; print '100 '; sub check { "own(@_)" } main::t { print check(Foo99->new), "\n" }; }
{ package N101; print '101 '; sub check { "own(@_)" } main::t { my $r = check Unseen::Pkg, 1; print "$r\n" }; }
{ package N102; print '102 '; sub check { "own(@_)" } main::t { my $r = check Foo99, 1; print "$r\n" }; }
{ package N103; print '103 '; sub check { "own(@_)" } main::t { my $r = check Foo99 => 1; print "$r\n" }; }
{ package N104; print '104 '; open(OUT, '>&', \*STDOUT); main::t { print OUT Foo99->new(1), "\n" }; main::t { print OUT Foo99::new('x'), "\n" }; close OUT; }
{ package N105; print '105 '; sub op { open(LATE, '>&', \*STDOUT) } sub wr { print LATE Foo99->name, "\n"; close LATE } main::t { op(); wr() }; }
{ package N106; print '106 '; main::t { print STDOUT Foo99->name . "\n" }; }
{ package N107; print '107 '; main::t { my $r = sub { return Foo99->new(2) }->(); print "$r\n" }; }
{ package N108; print '108 '; use constant VERBOSE => 0; main::t { my @r = (VERBOSE ? Foo99->new : Foo99->name); print "@r\n" }; }
{ package N109; print '109 '; use constant LST => qw(a b); main::t { my @r = (LST, Foo99::); print "@r\n" }; }
{ package N110; print '110 '; main::t { my $x = bless [], Foo99::; print ref $x, "\n" }; }
{ package N111; print '111 '; main::t { my $x = bless [], Foo99; print ref $x, "\n" }; }
{ package N112; print '112 '; main::t { my %h = (Foo99:: => 1, a => 2); print join(',', sort keys %h), "\n" }; }
{ package N113; print '113 '; main::t { my $r = Foo99::->new(3); print "$r\n" }; }
{ package N114; print '114 '; main::t { my $r = ref Foo99::; print "[$r]\n" }; }
{ package N115; print '115 '; main::t { my $r = lc Foo99::; print "[$r]\n" }; }
{ package N116; print '116 '; main::t { print Foo99::, "\n" }; }
{ package N117; print '117 '; sub wa { "wa(@_)" } main::t { my $r = wa 'a', Foo99::; print "$r\n" }; }
{ package N118; print '118 '; sub wa(*) { "wa(@_)" } main::t { my $r = wa Foo99::; print "$r\n" }; }
{ package N119; print '119 '; package P21; sub TIESCALAR { my $x = 5; bless \$x } sub FETCH { ${$_[0]} } package N119; main::t { tie my $s, P21::; print "$s\n" }; }
{ package N120; print '120 '; use Scalar::Util 'reftype'; main::t { my $r = reftype bless {}, Foo99; print "$r\n" }; }
{ package N121; print '121 '; my @l = sort { $a <=> $b } 3, 1; OUTER: for (@l) { next OUTER if $_ == 1; print "$_\n" } }
{ package N122; print '122 '; main::t { my @r = map { METH Foo99 $_ } 1, 2; print "@r\n" }; }
{ package N123; print '123 '; main::t { my $r = METH Foo99 1 if 1; print "$r\n" }; }
{ package N124; print '124 '; main::t { my $r = (METH Foo99) . 'z'; print "$r\n" }; }
{ package N125; print '125 '; main::t { my $r = new Foo99::; print "$r\n" }; }
{ package N126; print '126 '; main::t { printf STDOUT Foo99->new("%s") . "\n", 1 }; }
{ package N127; print '127 '; sub ONE () { 1 } main::t { my $r = ONE + 1; print "$r\n" }; }
{ package N130; print '130 '; sub can { 'own' } main::t { require Text::Tabs; my $r = can Text::Tabs 'expand'; print ref($r) || $r, "\n" }; }
{ package N131; print '131 '; BEGIN { eval 'package Late131::Base; sub PRELOAD { my $c = shift; "preload $c @_" } sub fmt { "fmt(@_)" } 1' or die $@ }   # #8056: a class the compiler cannot see
  main::t { my $r = PRELOAD Late131::Base qw(a b); print "$r\n" }; }
{ package N132; print '132 '; main::t { print PRELOAD Late131::Base 7; print "\n" }; }
{ package N133; print '133 '; BEGIN { eval 'open(EXT133, ">&", \*STDOUT); 1' or die $@ } $| = 1; main::t { print EXT133 Late131::Base::fmt "x"; close EXT133; print "\n" }; }
{ package N134; print '134 '; main::t { print STDOUT Late131::Base::fmt("y"), "\n" }; }
P

# #7651: the infix `isa' behind print's first operand and before a parenthesis.
both_agree(<<'P', '#7651 infix isa: say $o isa Q, $o isa ("Q"); a declared sub isa stays the call');
use v5.36; no warnings;
my $o = bless [], 'Q'; my $c = 'Q';
say $o isa Q ? 1 : 0; print $o isa Q, "\n"; print STDOUT $o isa Q, "\n";
my $x = $o isa ("Q") ? 1 : 0; my $y = $o isa ($c . '') ? 1 : 0; print "$x$y\n";
print "and\n" if $o isa ("Q") && 1;
if ($o isa Q) { my @r = ($o isa Q, 5); print "@r\n" }
my $fh = \*STDOUT; print $fh "x\n"; print $fh lc "ABC\n";
{ package Own; no feature 'isa'; sub isa { "own(@_)" } my $r = isa 1, 2; print "$r ", isa('Q'), "\n" }
P
