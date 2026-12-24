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

plan tests => 12;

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
# computed name, exported by a hand-written import) -- the comma after the
# brace settles it: an indirect-object block takes none.  A `(&@)` import and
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
