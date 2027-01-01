#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# module-prototype-scan-01.t — task #478: the prototype pre-scan reads EVERY
# module, not every module except a list of names.
#
# Pl::Parser::_extract_module_prototypes used to return undef for any module
# matching /^Test2::/ or /^Test::/ (except Test::More) — a compile-time cost
# measure that cost correctness, because a `(&)` prototype such a module
# declares never reached the block-form parser:
#
#     use Test2::Whatever;  my $r = blk { 42; };   # statement DROPPED
#     use Test2::Whatever;  my $r = blk { 43 };    # (pl-blk 43) — the block's
#                                                  # VALUE where perl passes a
#                                                  # CODE REF: silent wrong
#
# That was 79 of the 83 drops in the cpan-t census population, and a CPAN
# module name inside Pl/ is CLAUDE.md 9a's hard stop besides.
#
# THE ROWS ARE THE GUARD, and they are keyed on the MECHANISM, not on a real
# dist: each builds its own two-line module in a temp lib and differs from the
# next ONLY in the package name.  That is the discriminating measurement the
# task was filed from — `Test2::Fake` dropped and `My::Blk2` ran — so a
# re-introduced name list fails here whatever names it lists.  Every
# expectation is the live `perl` answer.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use File::Path qw(make_path);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 30;

my $libdir = tempdir(CLEANUP => 1);

# One fixture module per package name, identical but for the name.
sub make_module {
    my ($pkg) = @_;
    (my $rel = $pkg) =~ s{::}{/}g;
    my $path = "$libdir/$rel.pm";
    my ($dir) = $path =~ m{^(.*)/[^/]+$};
    make_path($dir);
    open my $fh, '>', $path or die "$path: $!";
    print $fh <<"PM";
package $pkg;
use strict; use warnings;
require Exporter;
our \@ISA = qw(Exporter);
our \@EXPORT = qw(blk twice);
sub blk (&)   { return "<" . \$_[0]->() . ">" }
sub twice (&) { my \$c = shift; return \$c->() + \$c->() }
1;
PM
    close $fh;
    return;
}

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
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# The two spellings, against a module whose name the old list matched.
sub both_spellings {
    my ($pkg, $why) = @_;
    make_module($pkg);
    both_agree(<<"PL", "$pkg: block body ENDING IN A SEMICOLON ($why)");
use lib '$libdir';
use $pkg;
my \$r = blk { 42; };
print "r=\$r\\n";
PL
    both_agree(<<"PL", "$pkg: block body with NO semicolon ($why)");
use lib '$libdir';
use $pkg;
my \$s = twice { 21 };
print "s=\$s\\n";
PL
}

both_spellings('Test2::PclGuard',       'the /^Test2::/ half of the old skip');
both_spellings('Test::PclGuard',        'the /^Test::/ half of the old skip');
both_spellings('Test2::Deep::PclGuard', 'a deeper Test2:: name');
both_spellings('My::PclGuard',          'the CONTROL: never skipped, must not move');

# #1285 (s543aa): the OTHER half of #478 -- a sub with NO prototype.  After the
# name of a sub perl knows, `{` stands where a TERM is expected and is the
# ANONYMOUS HASH constructor (`blk { 42 }` is blk({42})); only a `&` slot
# makes a block-form call.  PCL passed the block's VALUE (`:1` / `:4` where
# perl has one HASH).  The module face (the sub IMPORTED: its prototype fact,
# here its ABSENCE, crosses `use`) and the one-file face, beside a `(&)` sub
# of the same module that must stay a block.  INVERSE: both rows fail on
# 9b762281.
{
    my $path = "$libdir/My/NoProto.pm";
    make_path("$libdir/My");
    open my $fh, '>', $path or die "$path: $!";
    print $fh <<'PM';
package My::NoProto;
require Exporter;
our @ISA = qw(Exporter);
our @EXPORT = qw(nb withb);
sub nb { return ref($_[0]) . ":" . scalar(@_) }
sub withb (&) { return "<" . $_[0]->() . ">" }
1;
PM
    close $fh;
}
both_agree(<<"PL", 'an IMPORTED no-prototype sub followed by a brace takes an anonymous hash');
use lib '$libdir';
use My::NoProto;
sub go { return nb { 42 } }
print go(), " ", nb { 'k' => 1, 'j' => 2 }, " ", withb { 7 }, "\\n";
PL
both_agree(<<'PL', 'a declared no-prototype sub followed by a brace takes an anonymous hash');
sub show { return scalar(@_) . " " . (ref $_[0] || 'plain') }
my $k = 'x';
print join("|", show { 'a' => 1, 'b' => 2 }), "|", show { $k => 1 }, "|", show {}, "\n";
print show { 'a', 1 }, 2; print "|"; sub one ($) { ref($_[0]) || 'plain' } print one { 'a' => 1 }; print "\n";
my @l = map { $_ * 2 } 1, 2; print "@l ", (sort { $b <=> $a } 3, 1, 2), " ", do { 5 }, "\n";
PL

# #7422 (s555k): the same brace after an import the static reading knew nothing
# of.  Row 1: the export list spelled without qw() (`our @EXPORT = 'one'`,
# `('two', 'three')`).  Row 2: a sub no scan can see (a glob installed by a
# computed name, exported by a hand-written import) -- with a comma after the
# brace it is read as a sub with no prototype.  A `(&@)` import and
# a print handle block stay blocks.  INVERSE: both rows fail on 0365bb714.
{
    for my $m (['Str', q{our @EXPORT = 'one'; our @EXPORT_OK = ('blk'); push @EXPORT, 'blk';}, 'one'],
               ['List', q{our @EXPORT = ('two', 'three', 'blk');}, 'two']) {
        open my $fh, '>', "$libdir/My/Ex$m->[0].pm" or die $!;
        print $fh "package My::Ex$m->[0]; require Exporter; our \@ISA = 'Exporter'; $m->[1]\n"
          . "sub $m->[2] { ref(\$_[0]) . ':' . scalar(\@_) } sub blk (&\@) { my \$c = shift; join '+', \$c->(), \@_ } 1;\n";
        close $fh;
    }
    open my $fh, '>', "$libdir/My/ExGlob.pm" or die $!;
    print $fh <<'PM';
package My::ExGlob;
sub import { my $to = caller; for my $n (map { "g$_" } 1, 2) { *{"${to}::$n"} = sub { ref($_[0]) . ':' . scalar(@_) } } }
1;
PM
    close $fh;
}
both_agree(<<"PL", '#7422: a brace after an import whose export list is no qw()');
use lib '$libdir';
use My::ExStr; use My::ExList;
sub f { \@_ } my \%h = (a => 1);
print one { f(1, 2) }; print " ", one({ f(1, 2) }), " ";
print two { map { \$_ => 1 } 1 .. 2 }, 'x'; print " "; print two { \%h }; print " "; print two {}; print " ";
print blk { f(1, 2) } 5; print "\\n";
PL
both_agree(<<"PL", '#7422: a comma after the brace of an unknown name');
use lib '$libdir';
use My::ExGlob;
sub f { \@_ } my \$fh = \\*STDOUT;
print g1 { f(1, 2) } => {}; print " "; print g2 { f(a => 1) }, 1, 2; print " ";
print { \$fh } "h", "\\n";
PL

# #8656 (s556j): the walk skipped a module by NAME PREFIX (`IO::', `File::',
# `Carp', `B::', `Exporter', ...), so a user's own IO::Util lost its prototypes.
# The skip is now the claim of one of PCL's own shims about its own file
# (`# pcl-shim: no-parse-facts').  INVERSE: every row fails on 2609b018d.
make_module($_) for my @prefixed = qw(IO::PclGuard File::PclGuard Carp::PclGuard Exporter::PclGuard
                                      B::PclGuard strictures::PclGuard Data::Dumper::PclGuard);
both_agree(<<"PL", "#8656: the prototypes of $_ are read") for @prefixed;
use lib '$libdir';
use $_;
my \$s = twice { 21 };
print "s=\$s ", blk { 42; }; print "\\n";
PL
{
    # The claim itself: a shim that makes it declares no prototype.
    my @claim;
    for my $f (glob("$project_root/lib/*.pm $project_root/lib/*/*.pm $project_root/lib/*/*/*.pm")) {
        open my $fh, '<', $f or die "$f: $!";
        my $text = do { local $/; <$fh> };
        close $fh;
        next if $text !~ /^# pcl-shim: no-parse-facts\b/m;
        $text =~ s/^__(?:END|DATA)__\n.*//ms;
        $text =~ s/^=\w.*?^=cut\b[^\n]*//msg;
        push @claim, "$f states a parse fact: $1"
            if $text =~ /^(\s*sub\s+\w+\s*\([^\n]*|[^#\n]*:\s*prototype\([^\n]*)/m;
        push @claim, 'seen';
    }
    is(join('; ', grep { $_ ne 'seen' } @claim), '', 'no shim that claims no-parse-facts states one');
    ok(scalar(@claim), 'some shim makes the claim');
}

# #8652 #8666 #8657 (s556j): WHOSE prototype, WHOSE word.  A record belongs to
# the package it was registered in; an import list written without parentheses
# restricts as the one with them does; a package a used file declares is known.
# INVERSE: each row fails on 2609b018d.
{
    my %file = (
        'My/OwnA.pm' => q{package My::OwnA; use Exporter 'import'; our @EXPORT = qw(exc); sub exc (&) { 'A' . $_[0]->() } 1;},
        'My/OwnB.pm' => q{package My::OwnB; sub import { my $c = caller; no strict 'refs';
            *{"${c}::exc"} = sub { print 'exc(', join('|', @_), ")\n" } } 1;},
        'My/Args.pm' => q{package My::Args; sub import { print "args: @_[1..$#_]\n" } 1;},
        'My/Ok.pm'   => q{package My::Ok; use Exporter 'import'; our @EXPORT_OK = qw(all one); sub all (&@) { 1 } sub one ($) { "one$_[0]" } 1;},
        'My/Err.pm'  => q{package My::Err; sub new { my $c = shift; bless [@_], $c } sub throw { my ($c, $t) = @_; die "$c: $t\n" }
            package My::Err::Simple; our @ISA = 'My::Err'; 1;},
        'My/Def.pm'  => q{package My::Def; use Exporter 'import'; our @EXPORT = qw(other); our @EXPORT_OK = qw(LIM twice);
            use constant LIM => 10; sub twice ($) { 2 * $_[0] } sub other { 4 } 1;},
        'My/Outer.pm' => q{package My::Outer; use My::Err; 1;},
        'My/Two.pm'   => q{package My::Two; use Exporter 'import'; our @EXPORT = qw(open wrap);
            package My::Two::Ex; use overload '""' => sub { "ex" }, 'bool' => sub { 1 }; sub wrap { "ex" }
            package My::Two; sub open (*;$@) { "open<$_[0]>" } sub wrap (&@) { my $c = shift; $c->() . "@_" } 1;},
    );
    for my $f (sort keys %file) {
        open my $fh, '>', "$libdir/$f" or die $!;
        print $fh $file{$f}, "\n";
        close $fh;
    }
}
both_agree(<<"PL", '#8652: the prototype of one package\'s import is not another package\'s');
use lib '$libdir';
use My::OwnA;
{ package TE; use My::OwnB; exc PLAIN => "d", "e"; }
package TF; use My::OwnB; exc "a", "b";
package main; print exc { 3 }; print "\\n";
PL
both_agree(<<"PL", '#8666: -WORD of a name a module could export and this file did not import is its text');
use lib '$libdir';
use My::Ok 'one'; use My::Args -all;
my \$x = -all; print "\$x ", one(3), "\\n";
PL
both_agree(<<"PL", '#8666: an @EXPORT_OK name is not imported by a use with no list');
use lib '$libdir';
use My::Def; no strict;
print -LIM, " ", -twice, " ", -other, " "; my \@l = (-LIM, 1); print "\@l\n";
PL
both_agree(<<"PL", '#8657: CLASS(ARGS) after a method name, where a used file declares CLASS second');
use lib '$libdir';
use My::Outer;
sub f { throw My::Err::Simple("bad") if \$_[0]; 5 }
eval { f(1); 1 } or print \$@; print f(0), " ", ref(new My::Err::Simple("x", 1)), "\\n";
PL
# The gate's finds (s557).  INVERSE: fail on the batch without them, where the
# flat table no longer answered for a record under the wrong package.
both_agree(<<"PL", 'a used file with two packages and a `use overload ... => sub {...}` between: each sub is its own package\'s');
use lib '$libdir';
use My::Two;
print open(FH, "<", "x"), " ", wrap { "b" } 1, 2; print "\\n";
PL
both_agree(<<"PL", '#8666: a () sub of a used module that this file did not import is its text, in every value slot');
use lib '$libdir';
use My::Def;
my \$x = LIM; my \@l = (LIM, 1); print "\$x \@l ", (10 == LIM ? "same" : "other"), " ", My::Def::LIM, "\\n";
PL
# s557: a pass over the whole document (the token repairs, the `local' splits) runs
# before any `package' is entered; it asks for the package the WORD stands in, not
# main.  `use Math::Trig' died of it: `pi2/360' became `pi2 m/...'.
# INVERSE: each row fails on b2cead3df.
{
    my %file = (
        'My/Pi.pm' => q{package My::Pi; use Exporter 'import'; our $VERSION = 2; my @pi = qw(pia pib);
            our @EXPORT = qw(pid); our @EXPORT_OK = (@pi, 'pil'); our %EXPORT_TAGS = (pi => [@pi]);
            sub pia () { 4 } sub pib () { 2 * pia } sub pil () { 3 } sub pid () { 5 } 1;},
        'My/Trig.pm' => q{package My::Trig; use My::Pi 1.5; use My::Pi 1.5 qw(:pi); use Exporter 'import'; our @EXPORT = qw(dr rd);
            sub dr () { pib/360 }
            sub rd () { 360/pib } 1;},
    );
    for my $f (sort keys %file) {
        open my $fh, '>', "$libdir/$f" or die $!;
        print $fh $file{$f}, "\n";
        close $fh;
    }
}
both_agree(<<"PL", 'a () sub imported by a :tag after a VERSION, in a module\'s own package: the / after it divides');
use lib '$libdir'; use My::Trig; print dr, " ", rd, "\\n";
PL
both_agree(<<"PL", '... by an \@EXPORT_OK name, by \@EXPORT, and in a `package NAME {}\' block');
use lib '$libdir';
package T1; use My::Pi 'pil';
print "", pil/360, " ", 360/pil, "\\n";
package T2; use My::Pi;
print "", pid/360, " ", 360/pid, "\\n";
package T3 { use My::Pi 1.5 ':pi'; print "", pia/8, " ", 8/pia, "\\n"; }
PL
both_agree(<<"PL", '... and the x, the % and the glob < after it are the operators');
use lib '$libdir';
package T1; use My::Pi 'pil'; sub x { "X" }
my \@a = (pil x 2, 1); print "\@a\\n"; my \$m = pil %.5e1; print "\$m\\n";
print "less\\n" if pil <4; print "more\\n" if 4> pil;
PL
