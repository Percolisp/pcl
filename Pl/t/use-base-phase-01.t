#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# use-base-phase-01.t -- task #3860 (RULED s528): `use base` / `use parent`
# push @ISA at BEGIN time, at the statement's own source position.
#
# base.pm and parent.pm run inside the `use`, i.e. at compile time.  PCL
# emitted the @ISA push in the RUN-time stream, so a call that ran BEFORE the
# package section saw an empty @ISA ("Can't locate object method new via
# package Blurb"), and so did code after a `use base` inside
# `BEGIN { package X; ... }` -- where, in addition, the push named the READER
# package's @ISA (main's), because the inner (in-package :X) does not take
# effect while the BEGIN form is read.  The push now goes inside `p-BEGIN` in
# the definitions bucket (what a user-written `BEGIN { push @ISA, ... }` gets),
# and a scheduled block sets _seam_outer_pkg like a do{}/eval{} body does.
#
# The first three rows are the filing's three probes (Pod-Simple fake-closers /
# xhtml20 / xhtml25 shapes).  The last row runs a program TWICE through `pcl`
# with its cache on: the second run is the cached fasl, where a p-BEGIN fires
# at the fasl's load (measured s528, the ruling's premise).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use File::Path qw(make_path);
use FindBin qw($RealBin);
use lib "$RealBin/../../tools/lib";
use PCLPaths ();   # cache_root -- where the saved core the #6480 row links in lives

my $project_root = "$RealBin/../..";
my $pcl_bin      = "$project_root/pcl";

plan skip_all => "pcl not found"  unless -x $pcl_bin;
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;

plan tests => 20;

my $dir = tempdir(CLEANUP => 1);
my $n = 0;

sub write_pl {
    my ($code) = @_;
    my $f = "$dir/p" . ++$n . ".pl";
    open(my $fh, '>', $f) or die "$f: $!";
    print $fh $code;
    close $fh;
    return $f;
}

# PCL_XSERVER= : the gate's transpile server does not carry -I (task #4041).
sub run_pcl { my ($f) = @_; return `PCL_XSERVER= $pcl_bin $f 2>&1 </dev/null` }

sub both_agree {
    my ($code, $desc) = @_;
    my $f    = write_pl($code);
    my $perl = `perl $f 2>&1 </dev/null`;
    my $pcl  = run_pcl($f);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- the filing's three probes --------------------------------------------
both_agree(<<'PL', '`use base` is in force ABOVE its package section, like a BEGIN push');
print "[@Foo::ISA] [@Bar::ISA]\n";
package Foo; use base "File::Spec";
package Bar; BEGIN { push our @ISA, "File::Spec" }
PL
both_agree(<<'PL', '`use base` inside `BEGIN { package X; }` pushes X\'s @ISA, and X->new resolves');
BEGIN { package MyX; use base "Pod::Simple::XHTML"; sub start_code { 1 } }
print "isa=@MyX::ISA\n"; my $p = MyX->new; print ref($p), "\n";
PL
both_agree(<<'PL', 'SUPER::new through a parent\'s OWN @ISA, called above the section');
my $p = Blurb->new; print ref($p), "\n";
package Blurb; use base qw/Pod::Simple::Methody/;
sub new { my $n = shift->SUPER::new(@_); $n }
PL

# ---- the same rule for the other spellings and positions ------------------
both_agree(<<'PL', '`use parent -norequire` is in force above its section too');
print "[@P1::ISA]\n";
package Q1; sub hi { "q1" }
package P1; use parent -norequire, "Q1";
package main; print P1->hi, "\n";
PL
both_agree(<<'PL', 'a BEGIN after the `use parent` sees the parent, one before does not');
BEGIN { print "begin:[@Z::ISA]\n" }
package Z; use parent "File::Spec";
BEGIN { print "after:[@Z::ISA]\n" }
PL
both_agree(<<'PL', '`use base` inside a sub body runs at compile time, not when the sub runs');
sub f { package W; use base "File::Spec"; 1 }
print "[@W::ISA]\n";
PL
both_agree(<<'PL', 'a block-scoped `package` + `use base` pushes that package\'s @ISA only');
{ package Y; use base "File::Spec"; }
print "[@Y::ISA] [@main::ISA]\n";
PL
both_agree(<<'PL', 'an inherited method through a grandparent, called above the section');
package Base1; sub new { my $c = shift; return bless {}, $c } sub hi { "base-hi" }
package Mid; our @ISA = ('Base1');
package main;
my $p = Kid->new; print ref($p), " ", $p->hi, "\n";
package Kid; use base qw/Mid/;
sub new { my $n = shift->SUPER::new(@_); $n }
PL
both_agree(<<'PL', 'two `use parent` lines keep their order');
package M2; use parent -norequire, "A1"; use parent -norequire, "B1";
package main; print "[@M2::ISA]\n";
PL

# ---- a cached program run (the fasl) sees the BEGIN-time push --------------
{
    my $f = write_pl(<<'PL');
my $p = Blurb2->new; print ref($p), " [@Blurb2::ISA]\n";
package Blurb2; use base qw/Pod::Simple::Methody/;
sub new { my $n = shift->SUPER::new(@_); $n }
PL
    my $perl = `perl $f 2>&1 </dev/null`;
    my $t = time - 60;
    utime($t, $t, $f);                       # old enough to be cached
    my $run1 = run_pcl($f);
    my $run2 = run_pcl($f);
    is($run1, $perl, 'cached program: the first run (perl: ' . ($perl =~ s/\n/\\n/gr) . ')');
    is($run2, $perl, '... and the second run, from the compiled file');
}

# ---- #4040 (s530a): `use base` skips a parent the class already isa; `use parent` does not ----
both_agree(<<'PL', '`use base` skips an already-isa parent (a repeat, one already inherited, a BEGIN @ISA); `use parent` pushes twice; repeated parents never reach CLOS twice');
package Super; sub new { bless {}, shift } sub hi { "super" }
package Sub; our @ISA = ('Super');
package A; sub a { "a" }
package X; use base "File::Spec"; use base "File::Spec";
package Y; use base qw(Sub Super);
package Z; use parent -norequire, "Super", "Super";
package W; use base qw(Super); use base qw(Sub);
package V; BEGIN { our @ISA = ('Super') } use base 'Super', 'Sub';
package U; use base qw(A A);
package main;
print "X [@X::ISA]\nY [@Y::ISA]\nZ [@Z::ISA]\nW [@W::ISA]\nV [@V::ISA]\nU [@U::ISA]\n";
print "hi ", Y->new->hi, " ", W->new->hi, " ", U->a, "\n";
PL
both_agree(<<'PL', 'the skip asks the ->isa METHOD (an overriding isa is honoured), qualified packages, a BEGIN-nested use base');
package Foo; sub new { bless {}, shift } sub who { "foo" }
package Foo::Bar; use base 'Foo'; use base 'Foo';
package Odd; sub isa { 1 } sub who { "odd" }
package Q; use base 'Odd'; use base 'Foo';
package R; BEGIN { package R; use base 'Foo' } use base 'Foo';
package main;
print "1 [@Foo::Bar::ISA] ", Foo::Bar->new->who, "\n";
print "2 [@Q::ISA]\n";
print "3 [@R::ISA]\n";
PL
# #4521 (s536b): `use parent` / `use base` in a do BLOCK, an eval BLOCK or an
# anonymous sub that switches package -- the use's compile-phase forms (the
# parent's package, the CLOS class) went in FRONT of the block's
# `(lambda ...)`, i.e. into the `funcall`'s argument list, and the run died
# `The function common-lisp:nil is undefined`.
both_agree(<<'PL', '#4521 use parent / use base inside a do / eval BLOCK / anon sub that switches package');
package Q::Base; sub m { "Q::Base::m" } sub new { bless {}, shift }
package main;
my @r = do { package Q::Kid4; use parent -norequire, "Q::Base"; 7 }; print "1 @r ", Q::Kid4->m, "\n";
my $e = eval { package Q::Kid5; use parent -norequire, "Q::Base"; 8 }; print "2 $e ", Q::Kid5->m, "\n";
my $b = do { package Q::Kid6; use base "Q::Base"; 9 }; print "3 $b ", Q::Kid6->m, "\n";
sub mk { return do { package Q::Kid8; use parent -norequire, "Q::Base"; "k8" } } print "4 ", mk(), " ", Q::Kid8->m, "\n";
my $s = sub { package Q::Anon; use parent -norequire, "Q::Base"; "anon" }; print "5 ", $s->(), " ", Q::Anon->m, "\n";
my @l = map { do { package Q::Kid9; use base "Q::Base"; $_ * 2 } } 1, 2; print "6 @l ", Q::Kid9->new->m, "\n";
print "7 [@Q::Kid4::ISA] [@Q::Kid6::ISA]\n";
PL

# ---- #6972 (s553h): the parent is LOADED at the `use` line's own position ----
# perl runs the `use` lines of a file in source order; PCL loaded the parent in
# the head of the package section, ahead of the `use lib` that finds it, and the
# failure was swallowed.  Row 1: `use lib`, then `use base` / `use parent`, in
# main and after a `package`; row 2: the other writers of @INC.
{
    make_path("$dir\/l6972\/lib", "$dir\/l6972\/lib2");
    my %file = (
        "lib\/MyB1.pm"   => 'package MyB1; print "load MyB1\\n"; sub one { 1 } sub new { bless {}, shift } 1;',
        "lib\/MyB2.pm"   => 'package MyB2; use base "MyB1"; sub two { 2 } 1;',
        "lib\/AddInc.pm" => "package AddInc; sub import { unshift \@INC, '$dir\/l6972\/lib2' } 1;",
        "lib2\/MyC.pm"   => 'package MyC; print "load MyC\\n"; sub c { "c" } 1;',
    );
    for my $p (sort keys %file) {
        open(my $fh, '>', "$dir\/l6972\/$p") or die "$p: $!";
        print $fh $file{$p};
        close $fh;
    }
}
both_agree(<<"PL", '#6972 `use lib` above `use base` / `use parent` is in force when the parent loads');
use lib "$dir\/l6972\/lib"; use base "MyB1"; BEGIN { print "after \@main::ISA\\n" }
print \$INC{"MyB1.pm"} ? "inc\\n" : "noinc\\n"; print main->one, "\\n";
package K; use lib "$dir\/l6972\/lib"; use parent "MyB1"; BEGIN { print K->can("one") ? "can\\n" : "cannot\\n" }
package main; print K->new->one, " ", ref(K->new), "\\n";
PL
both_agree(<<"PL", '#6972 a BEGIN unshift \@INC and an import that changes \@INC come first too');
BEGIN { unshift \@INC, "$dir\/l6972\/lib" } use AddInc; use parent qw(MyB1 MyC); BEGIN { print "after \@main::ISA\\n" }
package D; BEGIN { \$INC{"D.pm"} = 1 } use base "MyC"; sub d { \$_[0]->c x 2 }
package main; print main->one, main->c, D->d, "\\n";
PL

# ---- #6480 (s550c): row 2's program loads from a COLD module cache in a 640 MB heap ----
# CI's 1 GB heap ran out (`Heap exhausted during garbage collection`, in
# SB-C::CONSTRAINT-PROPAGATE under COMPILE-FILE) when row 2 compiled the
# Pod::Simple chain from an EMPTY module cache: MAIN-READY-141 needed 934 MB,
# -142 964 MB (the reviewing session's bisection, 16 MB steps).  s550c's
# out-of-line cold half of %p-viv-root (#6153, cl/pcl-runtime.lisp
# %P-VIV-ROOT-SLOW) took it to 484 MB: every hash-chain store through a
# lexical root had put two type tests and an assignment on that variable,
# and constraint propagation is quadratic in their count.  This row runs the
# load from a fresh private cache (only the saved core linked in) at 640 MB,
# a third under the default, so a slide back toward the edge fails HERE and
# not as a heap abort on CI.  It fails on 04e9e8e6 (Heap exhausted at 640).
# One cold compile of the chain: ~40 s.
{
    my $cache = tempdir(CLEANUP => 1);     # rmtree unlinks the link, never its target
    chmod 0700, $cache;
    my $core = PCLPaths::cache_root() . '/core';
    make_path($core) if !-d $core;
    symlink($core, "$cache/core") or die "symlink $core: $!";
    my $f = write_pl(<<'PL');
BEGIN { package MyX; use base "Pod::Simple::XHTML"; sub start_code { 1 } }
print "isa=@MyX::ISA\n"; my $p = MyX->new; print ref($p), "\n";
PL
    my $perl = `perl $f 2>&1 </dev/null`;
    my $err  = "$dir/err-6480";
    my $pcl  = `PCL_CACHE_DIR='$cache' PCL_XSERVER= PCL_DYNAMIC_SPACE_MB=640 $pcl_bin $f 2>'$err' </dev/null`;
    is($pcl, $perl, '#6480 the cold load of row 2\'s program (Pod::Simple::XHTML) fits a 640 MB heap (perl: '
                    . ($perl =~ s/\n/\\n/gr) . ')')
      or diag(do { open my $h, '<', $err; my @l = grep { /Heap exhausted|PCL:|error/i } <$h>; join '', @l[0 .. ($#l < 2 ? $#l : 2)] });
}

# #7810 #7818: a literal string is the same string in every spelling, for each
# reader of a compile-time name (TokenUtils::literal_value).  q{} and qq{} gave
# a class no parent, and "F\x6fo" was read as written.
{
    my %spell = (s => "'%s'", d => '"%s"', q => 'q{%s}', qq => 'qq{%s}', qw => 'qw(%s)', x => '"%s"');
    my %use = (
        parent => 'package K%1$s; use parent -norequire, %2$s; print "@K%1$s::ISA ", K%1$s->hi;',
        base   => 'package K%1$s; use base %2$s; print "@K%1$s::ISA ", K%1$s->hi;',
        isa    => 'package K%1$s; our @ISA = %2$s; print "@K%1$s::ISA ", K%1$s->hi;',
        isap   => 'package K%1$s; our @ISA = (%2$s); print "@K%1$s::ISA ", K%1$s->hi;',
        vars   => 'package K%1$s; use strict; use vars %2$s; $Foo = 3; print $K%1$s::Foo;',
        const  => 'package K%1$s; use constant %2$s => 7; print Foo + 1;',
        glob   => 'package K%1$s; BEGIN { *{%2$s} = sub ($$) { join "-", @_ } } my @a = (1, 2, 3); print Foo(@a, 5);',
        import => 'package K%1$s; use List::Util %2$s; print sum(1, 2);',
    );
    my $code = "package Foo; sub hi { 'hi' } package main;\n";
    for my $u (sort keys %use) {
        for my $s (sort keys %spell) {
            # `use constant qw(Foo) => 7' and `*{qw(Foo)}' name something else,
            # and `*{q{...' is an element of %q
            next if $u =~ /^(?:const|glob)\z/ && $s =~ /^q/;
            my $name = $u eq 'import' ? 'sum' : $u eq 'vars' ? '$Foo' : 'Foo';
            $name =~ s/^\$/\\\$/ if $s =~ /^(?:d|qq|x)\z/;
            $name =~ s/o\z/\\x6f/, $name =~ s/m\z/\\x6d/ if $s eq 'x';
            $code .= '{ ' . sprintf($use{$u}, "$u$s", sprintf($spell{$s}, $name)) . " print \" $u $s\\n\" }\n";
        }
    }
    $code .= 'BEGIN { eval "sub tw (\$\$) { join q(-), \@_ }" } my @a = (1, 2, 3); print tw(@a, 5), "\n";' . "\n";
    both_agree($code, '#7818 a literal name in six spellings x its readers');
}

# #7442 #6625: an argument list that is not all literals is EVALUATED at the
# `use`, by the general `use MODULE LIST' road: a variable a BEGIN set, a
# constant, a slice, a call, an interpolated name.  @ISA stayed empty, or held
# the constant's NAME.  The parent is a FILE here, so its load is seen too.
{
    make_path("$dir/ub/Ub");
    for my $m (qw(ParA ParB)) {
        open(my $h, '>', "$dir/ub/Ub/$m.pm") or die $!;
        print $h "package Ub::$m; sub hi { \"$m(\$_[0])\" } 1;\n";
        close $h;
    }
    my %arg = (
        var => '$main::p', dq => '"$main::p"', paren => '($main::p)', arr => '@main::l', lex => '$lex',
        part => '"Ub::${main::n}"', elem => '$main::h{k}', call => 'main::pick()', mixed => 'qw(Ub::ParB), $main::p',
        const => 'main::CONE', clist => 'main::CLIST', slice => '(main::CLIST)[0]', lslice => '(qw(Ub::ParA Ub::ParB))[1]',
        nest => '(("Ub::ParA"), (("Ub::ParB")))', map => '(map { "Ub::$_" } qw(ParA ParB))', cat => '"Ub::" . "ParB"',
    );
    my $code = "use lib '$dir/ub';\n" . <<'PL';
BEGIN { $main::p = 'Ub::ParA'; $main::n = 'ParB'; @main::l = ('Ub::ParA', 'Ub::ParB'); %main::h = (k => 'Ub::ParB') }
my $lex; BEGIN { $lex = 'Ub::ParB' }
sub pick { 'Ub::ParA' }
use constant CONE => 'Ub::ParA'; use constant CLIST => ('Ub::ParB', 'Ub::ParA');
sub show { my ($p) = @_; no strict 'refs'; print "$p [@{\"${p}::ISA\"}] ", eval { $p->hi } // "DIED", "\n" }
PL
    for my $k (sort keys %arg) {
        $code .= "{ package B$k; use base $arg{$k}; main::show('B$k') }\n"
               . "{ package P$k; use parent $arg{$k}; main::show('P$k') }\n"
               . "{ package N$k; BEGIN { require Ub::ParA; require Ub::ParB } use parent -norequire, $arg{$k}; main::show('N$k') }\n";
    }
    $code .= <<'PL';
{ package Own; use constant PARENT => 'Ub::ParB'; use base PARENT; main::show('Own') }
eval q{ package Ev; use constant PARENT => 'Ub::ParA'; use base PARENT; main::show('Ev'); 1 } or print "Ev $@";
print eval q{ package No; BEGIN { $main::q = 'No::Such' } use parent $main::q; 1 } ? "ok\n" : "no parent: " . ($@ =~ /^(Can't locate \S+)/)[0] . "\n";
PL
    both_agree($code, '#7442 #6625 `use base` / `use parent` with a computed argument list');
}

# #8691: classes that load each other in a CIRCLE.  perl's base.pm asks
# `%{"Base::"}' after its require, and the base class is still loading: its
# stash is not empty, because the `use' that started the circle left the glob
# BEGIN there.  The class as a bare word, computed, a constant, in `use parent',
# from a BEGIN block, in a circle of three; and a class that really IS empty or
# has no file dies at the `use' as in perl.  INVERSE: 8840c506f dies "Base class
# package ... is empty" in each circle.
{
    my %file = (
        'CaBase'   => 'package CaBase; use strict; use warnings; use CaKid; sub new { bless {}, shift } sub who { "who " . ref shift } 1;',
        'CaKid'    => 'package CaKid; use base CaBase; 1;',
        'CaPage'   => 'package CaPage; use base CaBase; 1;',
        'Cb/Base'  => 'package Cb::Base; use Cb::Kid; sub new { bless {}, shift } sub who { "who " . ref shift } 1;',
        'Cb/Kid'   => 'package Cb::Kid; use constant P => "Cb::Base"; use base P; 1;',
        'Cc/Base'  => 'package Cc::Base; BEGIN { require Cc::Kid } sub new { bless {}, shift } sub who { "who " . ref shift } 1;',
        'Cc/Kid'   => 'package Cc::Kid; my $p; BEGIN { $p = "Cc::Base" } use base $p; 1;',
        'Cd/Base'  => 'package Cd::Base; use strict; use Cd::Kid; sub new { bless {}, shift } sub who { "who " . ref shift } 1;',
        'Cd/Kid'   => 'package Cd::Kid; use parent Cd::Base; 1;',
        'Ce/A'     => 'package Ce::A; use Ce::B; use Ce::C; sub new { bless {}, shift } sub who { "who " . ref shift } 1;',
        'Ce/B'     => 'package Ce::B; use base Ce::A; use Ce::C; 1;',
        'Ce/C'     => 'package Ce::C; use base Ce::B; 1;',
        'CfEmpty'  => 'package CfEmpty; 1;',
        'CfPragma' => 'package CfPragma; use strict; 1;',
    );
    make_path(map { "$dir/circ/$_" } qw(Cb Cc Cd Ce));
    for my $m (sort keys %file) {
        open(my $h, '>', "$dir/circ/$m.pm") or die $!;
        print $h "$file{$m}\n";
        close $h;
    }
    both_agree("use lib '$dir/circ';\n" . <<'PL', '#8691 `use base` between classes that load each other in a circle');
for my $c (qw(CaPage Cb::Base Cc::Base Cd::Base Ce::A)) { eval "use $c; 1" or print "$c: ", $@ =~ /^(.*)/, "\n" }
for my $c (qw(CaPage CaKid Cb::Kid Cc::Kid Cd::Kid Ce::B Ce::C)) { no strict 'refs'; print "$c [@{\"${c}::ISA\"}] ", eval { $c->new->who } // 'DIED', "\n" }
for my $c (qw(CfEmpty CfPragma CfNone)) { print "$c: ", eval "package K$c; use base $c; 1" ? "ok\n" : $@ =~ /^(.*)/, "\n" }
PL
}
