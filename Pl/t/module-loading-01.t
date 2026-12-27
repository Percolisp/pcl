#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# module-loading-01.t -- what is true WHILE a file is being loaded (s556g;
# ir-spec 9.0e): its %INC entry (#8621), the package its code before a
# `package' line is compiled in (#8654), a `use' inside the argument of
# another `use' (#8659, #8629), and the `use lib' paths the compiler reads
# (#3201).  Every program runs twice in this file's own module cache: COLD
# (its modules are compiled) and WARM (their fasls are loaded).  A module is
# compiled once for every program, so both must be perl's answer.
#
# The expected texts are perl 5.40.3's, checked against the live perl too.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use File::Path qw(make_path);
use File::Basename qw(dirname);
use Cwd ();
use FindBin qw($RealBin);
use lib "$RealBin/../../tools/lib";
use PCLSbcl ();

my $root = Cwd::abs_path("$RealBin/../..");
my $pcl  = "$root/pcl";
plan skip_all => "pcl not found"  if !-x $pcl;
plan skip_all => "sbcl not found" if !`which sbcl 2>/dev/null`;

my $cache = tempdir(CLEANUP => 1);
my $core  = PCLSbcl::cached_core("$root/cl/pcl-runtime.lisp");

sub run_in {
    my ($dir, @cmd) = @_;
    local %ENV = %ENV;
    delete @ENV{qw(PCL_NO_FASL_CACHE PCL_COMPILE_DIRS PCL_NO_COMPILE_DIRS PERL5LIB
                   PCL_OPT PCL_NO_CACHE PCL_NO_RAW_VERDICT PCL_FACTS)};
    $ENV{PCL_CACHE_DIR} = $cache;
    $ENV{PCL_CORE}      = $core if $core;
    my $out = `cd '$dir' && @cmd 2>&1`;
    return $out;
}

# NAME, { FILE => TEXT, ... } with main.pl among them, perl's output, and the
# cache states to run it in (default both; `cold` alone for a row about the
# program's own parse).
sub loads {
    my ($name, $files, $want, @caches) = @_;
    @caches = qw(cold warm) if !@caches;
    my $dir = Cwd::abs_path(tempdir(CLEANUP => 1));
    for my $f (sort keys %$files) {
        make_path(dirname("$dir/$f"));
        open my $fh, '>', "$dir/$f" or die "$f: $!";
        print $fh $files->{$f};
        close $fh;
    }
    subtest $name => sub {
        is(run_in($dir, $^X, 'main.pl'), $want, 'perl');
        is(run_in($dir, $pcl, 'main.pl'), $want, "PCL, $_ cache") for @caches;
    };
    return;
}

# --- #8621: the entry is there before the file is compiled ------------------

loads('$INC{NAME} in the BEGIN block and in the body', {
    'lib/My/Mod.pm' => <<'E', 'lib/My/Mod/Priv.pm' => "package Priv; sub v { 'priv' } 1;\n",
package My::Mod;
my $dir; BEGIN { ($dir = $INC{'My/Mod.pm'}) =~ s/\.pm$//; unshift @INC, $dir }
use Priv;
our $body = exists $INC{'My/Mod.pm'} ? 'set' : 'unset';
sub v { "$body " . Priv::v() . ' ' . ($dir =~ m{lib/My/Mod\z} ? 'dir' : "no dir <$dir>") } 1;
E
    'main.pl' => "use lib './lib'; use My::Mod; print My::Mod::v(), qq{\\n};\n",
}, "set priv dir\n");

loads('a require of the file from inside it answers 1; what the file does to its entry stands', {
    'lib/M.pm' => "package M; print 'r=', scalar(require M), qq{\\n}; 1;\n",
    'lib/D.pm' => "package D; print qq{run\\n}; delete \$INC{'D.pm'}; 1;\n",
    'lib/E.pm' => "package E; print defined \$INC{'E.pm'} ? 1 : 0, qq{\\n}; die qq{no\\n}; 1;\n",
    'main.pl'  => <<'E',
use lib './lib'; use M; require D; require D;
print eval { require E; 1 } ? "ok" : "died", "\n";
print exists $INC{'E.pm'} ? 1 : 0, defined $INC{'E.pm'} ? 1 : 0, "\n";
E
}, "r=1\nrun\nrun\n1\ndied\n10\n");

# --- #8654: the loader's package --------------------------------------------

my $part = "sub one { 'one in ' . __PACKAGE__ } our \$g = __PACKAGE__; 1;\n";
loads('a file without a package line is compiled in the package of its require', {
    'part.pl' => $part,
    'main.pl' => <<'E',
package Zz; require "./part.pl"; package main;
print Zz::one(), " $Zz::g ", defined &main::one ? 1 : 0, "\n";
E
}, "one in Zz Zz 0\n");

loads('the same file loaded by two programs from two packages: no program\'s package is in the other\'s code', {
    'part.pl'  => $part,
    'other.pl' => qq{package Other; require "./part.pl"; print one(), "\\n";\n},
    'plain.pl' => qq{require "./part.pl"; print main::one(), "\\n";\n},
    'main.pl'  => <<'E',
package Zz; require "./part.pl"; print one(), "\n"; $| = 1;
system $^X, $_ for "other.pl", "plain.pl";
E
}, "one in Zz\none in Other\none in main\n");

loads('code before the package line is the loader\'s, code after it is not', {
    'lib/T.pm' => "sub before { __PACKAGE__ } package T; sub after { __PACKAGE__ } 1;\n",
    'main.pl'  => <<'E',
package Zz; use lib './lib'; use T; package main; print Zz::before(), T::after(), "\n";
E
}, "ZzT\n");

# --- #8659, #8629: a use inside a use, a use alone in an eval block ---------

loads('a use inside the argument of a use has imported before the argument runs', {
    'main.pl' => <<'E',
use constant K => do { package P1; use List::Util qw(sum); sum(1, 2) };
use constant OUT => do { use constant IN => 3; IN + 1 };
print K, OUT, IN, "\n";
E
}, "343\n");

loads('eval { use M LIST } in a sub of a module imports into the module', {
    'lib/Ex.pm' => <<'E',
package Ex; use base 'Exporter'; our @EXPORT_OK = ('trav'); sub trav { $_[0]->($_[1]) } 1;
E
    'lib/Lk.pm' => <<'E',
package Lk; sub chk { eval { use Ex qw(trav) }; print trav(sub { 7 }, 1), "\n" } 1;
E
    'main.pl' => "use lib './lib'; use Lk; Lk::chk();\n",
}, "7\n");

# --- #3201: the paths the compiler computes ---------------------------------

# With the module found at transpile time f0 takes one argument and f1 a block.
my $mod = <<'E';
package TagMod; use Exporter 'import'; our @EXPORT_OK = qw(f0 f1);
our %EXPORT_TAGS = (all => \@EXPORT_OK);
sub f0 ($) { "f0(@_)" } sub f1 (&@) { my $c = shift; join '-', map $c->($_), @_ } 1;
E
my $use = <<'E';
use TagMod qw(:all); print f0 "a", "|"; print "|", f1 { "<$_[0]>" } 1, 2; print "\n";
E
my %path = (
    'use FindBin; use lib "$FindBin::Bin/lib";'                                => 'a qualified variable',
    'use FindBin qw($Bin); use lib "$Bin/lib";'                                => 'an imported variable',
    'use File::Basename; use lib dirname(__FILE__) . "/lib";'                  => 'a call and a concatenation',
    q{use File::Spec; use lib File::Spec->catdir(File::Spec->curdir, 'lib');}  => 'class methods',
    'use FindBin; BEGIN { unshift @INC, "$FindBin::Bin/lib" }'                 => 'unshift @INC in a BEGIN block',
);
loads("use lib by $path{$_}: the module's prototypes are known",
      { 'lib/TagMod.pm' => $mod, 'main.pl' => "$_\n$use" }, "f0(a)||<1>-<2>\n", "cold")
    for sort keys %path;

# The variable is the program's own when the program declares it: not read,
# and the run-time @INC finds the module all the same.
loads('a declared variable of the same name is not the module\'s', {
    'lib/TagMod.pm' => $mod,
    'main.pl'       => <<'E',
our $Bin; BEGIN { $Bin = "." } use lib "$Bin/lib"; use TagMod qw(f0); print f0("a"), "\n";
E
}, "f0(a)\n");

done_testing();
