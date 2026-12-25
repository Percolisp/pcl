#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# feature-pragma-01.t — the core feature-enabling pragmas (#360).
#
# Whether `try` / `signatures` are IN EFFECT at a token is PPI's decision, and
# PPI got two of perl's three spellings wrong: `use experimental 'try'` came
# back as `signatures => 0`, and a VERSION BUNDLE (`use v5.40`) answered
# signatures only — so `use v5.40; try {…} catch ($e) {…}` lexed like the
# no-feature case and the whole statement was DROPPED (announced, rc 0).
# `Pl::Parser::_pcl_feature_include_cb` is the table that answers instead,
# through PPI's own `custom_feature_include_cb` hook.
#
# Three layers here, and each catches a different kind of drift:
#
#   1. THE TABLE vs the RUNNING PERL.  The bundle thresholds are static on
#      purpose — PCL must compile `use v5.40; try` the same way whatever perl
#      it runs under — so they are re-derived here from `%feature::feature_bundle`
#      and a perl that disagrees fails a row instead of drifting silently.
#   2. THE CALLBACK's answers, per spelling, including the `no` forms.
#   3. END TO END vs perl: the same source run both ways.  This is the layer
#      that would have caught #360 in the first place; the callback can be
#      right and the lowering still wrong.
#
# The INVERSE matters as much as the feature: with `try` off, `try {…} catch
# {…};` is Try::Tiny's ordinary sub call and must stay one.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use lib "$RealBin/../..";
use PCLCore;
use FindBin ();
use lib "$FindBin::RealBin/../..";
use Pl::VendorPPI;   # PPI, from vendor/PPI/lib (s527a)
use Pl::Parser;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 55;

# ---- 1. the table is perl's -----------------------------------------------

SKIP: {
    no warnings 'once';   # feature.pm is required, so the hash is read-only here
    my %bundle = do { local $@; eval { require feature; %feature::feature_bundle } };
    skip "this perl exposes no %feature::feature_bundle", 2 if !%bundle;
    for my $feat (qw(signatures try)) {
        # The lowest NUMBERED bundle that contains the feature — "all" and the
        # unnumbered aliases are not thresholds.
        my @have = sort { $a <=> $b }
                   map  { /^([0-9]+\.[0-9]+)$/ ? $1 : () }
                   grep { grep { $_ eq $feat } @{ $bundle{$_} } } keys %bundle;
        skip "this perl has no bundle carrying $feat", 1 if !@have;
        # 5.39 -> 5.039: perl spells its bundles major.minor, the table
        # spells the same version as one comparable number.
        my ($maj, $min) = split /\./, $have[0];
        is(sprintf("%.3f", $Pl::Parser::PCL_FEATURE_BUNDLE{$feat}),
           sprintf("%.3f", $maj + $min / 1000),
           "$feat threshold matches this perl's lowest bundle ($have[0])");
    }
}

# ---- 2. the callback, per spelling ----------------------------------------

sub mods_for {
    my ($src) = @_;
    my $doc = PPI::Document->new(\$src,
        custom_feature_include_cb => \&Pl::Parser::_pcl_feature_include_cb);
    my ($inc) = @{ $doc->find('PPI::Statement::Include') || [] } or return undef;
    return $inc->feature_mods;
}

is_deeply(mods_for('use v5.40;'),  { signatures => 'perl', try => 'perl', defer => 0, class => 0 },
    'use v5.40 enables try AND signatures');
is_deeply(mods_for('use v5.36;'),  { signatures => 'perl', try => 0, defer => 0, class => 0 },
    'use v5.36 enables signatures and leaves try OFF (its bundle has no try)');
is_deeply(mods_for('use 5.036;'),  { signatures => 'perl', try => 0, defer => 0, class => 0 },
    'the decimal spelling of a bundle answers the same');
is_deeply(mods_for('use 5.010;'),  { signatures => 0, try => 0, defer => 0, class => 0 },
    'an old bundle turns both OFF — a version bundle REPLACES the feature set');
is_deeply(mods_for(q{use feature 'try';}), { try => 'perl' },
    'use feature try');
is_deeply(mods_for(q{use experimental 'try';}), { try => 'perl' },
    'use experimental try (PPI alone answered signatures => 0 here)');
is_deeply(mods_for('use experimental qw(signatures try);'),
    { signatures => 'perl', try => 'perl' }, 'both, in one list');
is_deeply(mods_for(q{no feature 'try';}), { try => 0 }, 'no feature try');
is_deeply(mods_for(q{no experimental 'try';}), { try => 0 }, 'no experimental try');
is(mods_for('use strict;'), undef, 'an unrelated pragma is left to PPI');
is(mods_for('require v5.40;'), undef, 'require enables nothing');
is_deeply(mods_for(q{use experimental 'refaliasing';}), {},
    'a feature outside the table changes NOTHING — falling through to PPI here '
  . 'would answer signatures => 0 and silently disable signatures');
# defer is in the table since s527f (PPI's Lexer builds `defer BLOCK` as a
# compound under it, §52); it is in NO numbered bundle (only :all).
is_deeply(mods_for(q{use experimental 'defer';}), { defer => 'perl' },
    'use experimental defer enables defer and says nothing about the others');
is_deeply(mods_for(q{use feature 'defer';}), { defer => 'perl' }, 'use feature defer');
# class likewise (PPI §53): `use v5.38` alone does NOT enable it (probed:
# `use v5.38; class Foo;` is a syntax error), `use experimental 'class'` does.
is_deeply(mods_for(q{use experimental 'class';}), { class => 'perl' },
    'use experimental class enables class and says nothing about the others');

# A feature BUNDLE NAME (#2692): `:5.NN`, `:all`, `:default` add (or remove)
# exactly what `use v5.NN` of that version holds, and reset nothing else.
is_deeply(mods_for(q{use feature ':5.40';}), { signatures => 'perl', try => 'perl' },
    'use feature :5.40 enables try and signatures (the -E prefix)');
is_deeply(mods_for(q{use feature ':5.36';}), { signatures => 'perl' },
    'use feature :5.36 enables signatures and says NOTHING about try');
is_deeply(mods_for(q{use feature ':5.40.1';}), { signatures => 'perl', try => 'perl' },
    'a third version component is ignored, as perl does');
is_deeply(mods_for(q{use feature ':all';}), { signatures => 'perl', try => 'perl', defer => 'perl', class => 'perl' },
    'use feature :all');
is_deeply(mods_for(q{use feature ':default';}), {},
    ':default holds neither');
is_deeply(mods_for(q{no feature ':5.40';}), { signatures => 0, try => 0 },
    'no feature :5.40 turns both off');
is_deeply(mods_for(q{no feature;}), { signatures => 0, try => 0, defer => 0, class => 0 },
    'a bare no feature resets to the default bundle');

# ---- 3. end to end, against perl -------------------------------------------

sub run_cl {
    my ($pl_file) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl $pl_file");
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

# The ORACLE is the host perl.  Two facts about the HOST, not about PCL, can
# leave a row without one (the stock-machine rehearsal, s440: CI's perl is
# 5.38): the program's `use v5.NN` -- or its `use feature ':5.NN'` bundle
# (s509: the three #2692 rows failed CI on exactly that) -- is newer than the
# host perl, or the program's CPAN fixture (Try::Tiny) is not installed.  A row that needs a
# newer perl carries the output PROBED on one ($probed, perl 5.40.3, s440)
# and is compared against that -- the #360 shape stays asserted on every
# host; a row whose fixture is missing SKIPS, naming the module (CI installs
# the fixture, so the row runs there).
sub test_src {
    my ($name, $code, $probed) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $perl_out = `perl $pl_file 2>&1`;
    my $expected = $perl_out;
    my $via      = 'perl';
    if ($perl_out =~ /^Perl v([\d.]+) required--this is only v([\d.]+)/m
        || $perl_out =~ /^Feature bundle "([\d.]+)" is not supported by Perl ([\d.]+)/m) {
        if (!defined $probed) {
            SKIP: { skip "$name: the host perl is $2, the program needs $1, and no probed output is given", 1 }
            return;
        }
        ($expected, $via) = ($probed, "the output probed on perl >= $1 (host perl is $2)");
    }
    elsif ($perl_out =~ /^Can't locate (\S+)\.pm in \@INC/m) {
        (my $mod = $1) =~ s{/}{::}g;
        SKIP: { skip "$name: $mod not installed (the CPAN module is this row's oracle fixture)", 1 }
        return;
    }
    my $cl_out = run_cl($pl_file);
    is($cl_out, $expected, $name) or diag("$via: [$expected]\nPCL:  [$cl_out]");
}

my $TRY = qq{try { die "boom\\n" } catch (\$e) { print "caught: \$e" }\nprint "after\\n";\n};

test_src('use v5.40 + try/catch — the #360 shape, a whole-statement DROP before',
    qq{use v5.40;\nno warnings;\n$TRY}, "caught: boom\nafter\n");
test_src('use experimental "try" + try/catch',
    qq{use experimental 'try';\nno warnings;\n$TRY});
test_src('use feature "try" + try/catch (the spelling that already worked)',
    qq{use feature 'try';\nno warnings;\n$TRY});
test_src('use feature ":5.40" + try/catch (#2692: was a whole-statement DROP)',
    qq{use feature ':5.40';\nno warnings;\n$TRY}, "caught: boom\nafter\n");
test_src('use feature ":5.40" in a BLOCK: outside it try is a sub call again',
    qq{{ use feature ':5.40'; no warnings;\n$TRY}\nsub try { print "subtry\\n" } try();\n},
    "caught: boom\nafter\nsubtry\n");

# The INVERSE: with the feature off, `try`/`catch` are ordinary subs.
my $TINY = qq{use Try::Tiny;\ntry { die "boom\\n" } catch { print "caught: \$_" };\nprint "after\\n";\n};

test_src('no pragma at all: Try::Tiny keeps working', $TINY);
test_src('use v5.36: try is NOT in that bundle, so Try::Tiny keeps working',
    qq{use v5.36;\n$TINY});
test_src('no feature "try" after use v5.40 turns it back off',
    qq{use v5.40;\nno feature 'try';\n$TINY}, "caught: boom\nafter\n");
test_src('signatures still come from the bundle',
    qq{use v5.36;\nsub add (\$x, \$y) { \$x + \$y }\nprint add(2,3), "\\n";\n});

# ---- 4. a STRING EVAL inherits the site's features (#364) ------------------
#
# perl's feature pragmas are lexical and `eval STRING` inherits them.  PCL
# compiles the eval text in a separate process, on the bare string, so the SITE
# has to say — the features ride the server request next to the capture alist
# and join the eval cache key.

test_src('eval STRING inherits `use feature "try"` from its site', <<'PERL');
use feature 'try';
no warnings;
my $r = eval q{ try { die "boom\n" } catch ($e) { "caught:$e" } };
print "r=[$r] err=[$@]\n";
PERL

test_src('…and inherits it from a version bundle', <<'PERL', "r=[caught:boom\n] err=[]\n");
use v5.40;
no warnings;
my $r = eval q{ try { die "boom\n" } catch ($e) { "caught:$e" } };
print "r=[$r] err=[$@]\n";
PERL

test_src('…and from a feature BUNDLE NAME (#2692)', <<'PERL', "r=[caught:boom\n] err=[]\n");
use feature ':5.40';
no warnings;
my $r = eval q{ try { die "boom\n" } catch ($e) { "caught:$e" } };
print "r=[$r] err=[$@]\n";
PERL

test_src('an eval with NO feature leaves `try` an ordinary sub call', <<'PERL');
no warnings;
sub try { my ($blk) = @_; "called-try:" . $blk->() }
my $r = eval q{ try(sub { 7 }) };
print "r=[$r] err=[$@]\n";
PERL

# THE CACHE: the same eval TEXT under two different feature scopes must not
# share an entry.  Both orders, because a cache bug shows in only one of them.
test_src('same eval text, two feature scopes — feature scope first', <<'PERL');
no warnings;
my $code = 'try { 42 } catch ($e) { 0 }';
my $with    = do { use feature 'try'; eval $code };
my $without = eval $code;
print "with=", (defined $with ? $with : "undef"),
      " without=", (defined $without ? $without : "undef"), "\n";
PERL

test_src('same eval text, two feature scopes — plain scope first', <<'PERL');
no warnings;
my $code = 'try { 42 } catch ($e) { 0 }';
my $without = eval $code;
my $with    = do { use feature 'try'; eval $code };
print "with=", (defined $with ? $with : "undef"),
      " without=", (defined $without ? $without : "undef"), "\n";
PERL

# ---- 4. the core-pragma NAME TABLES, and the REAL experimental.pm ----------
#
# `lib/experimental.pm` used to be a PCL shim, standing on two blockers.  Both
# are gone: #817 made `$_ = f($_) for values %h` alias (the module's
# `$_ = version->new($_) for values %min_version`), and #840 populated the
# three tables the module builds its whole dispatch from —
# `keys %warnings::Offsets`, `keys %warnings::NoOp`, `keys %feature::feature`.
# With them empty every pragma fell past the "is this a known feature /
# category" arms into a version check and croaked "Need perl 5.34.0 or later
# for feature try" on a perl whose $] is 5.040003.  The shim is DELETED, so
# these rows guard the real module.

{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh qq{my %h = (a => 2);\n\$_ = \$_ * 10 for values %h;\nprint \$h{a}, "\\n";\n};
    close $fh;
    my $got = run_cl($pl_file);
    chomp(my $g = $got);
    is($g, '20', '`$_ = ... for values %h` aliases into the hash (#817)');
}

# The tables as PCL answers them, dumped from a PCL run: one "KIND\tkey\tvalue"
# line each.  A hash READ cannot trigger the lazy extension load a CALL does,
# so these live in the runtime rather than a lib/ shim — which is exactly what
# this dump measures (nothing here calls a warnings:: sub first).
#
# The oracle is the SAME FILE run by perl, in its own process, never this
# harness's `%warnings::Offsets` — `warnings::register` ADDS a category per
# registering package, so by the time PPI and File::Temp are loaded the
# harness's copy carries entries (Tie::Hash => 160, …) a fresh perl has not.
my ($dump_out, $dump_file);
my %pcl_tables;
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
require feature; require warnings;
print "F\t$_\t$feature::feature{$_}\n"   for sort keys %feature::feature;
print "O\t$_\t$warnings::Offsets{$_}\n"  for sort keys %warnings::Offsets;
print "N\t$_\t$warnings::NoOp{$_}\n"     for sort keys %warnings::NoOp;
PERL
    close $fh;
    $dump_file = $pl_file;
    $dump_out  = run_cl($pl_file);
    for my $line (split /\n/, $dump_out) {
        next if $line !~ /^([FON])\t([^\t]*)\t(.*)$/;
        $pcl_tables{$1}{$2} = $3;
    }
}

# Load-bearing names, asserted on every host: these are the ones the real
# experimental.pm dispatches on, and the ones a `no warnings '...'` names.
is(join(",", map { exists $pcl_tables{F}{$_} ? $_ : "MISSING($_)" }
              qw(try signatures say state switch class current_sub)),
   "try,signatures,say,state,switch,class,current_sub",
   '%feature::feature carries perl\'s feature names (#840)');
is(join(",", map { exists $pcl_tables{O}{$_} ? $_ : "MISSING($_)" }
              qw(all uninitialized experimental experimental::try experimental::class)),
   "all,uninitialized,experimental,experimental::try,experimental::class",
   '%warnings::Offsets carries perl\'s warning categories (#840)');
is(join(",", map { exists $pcl_tables{N}{$_} ? $_ : "MISSING($_)" }
              qw(experimental::signatures experimental::smartmatch)),
   "experimental::signatures,experimental::smartmatch",
   '%warnings::NoOp carries the no-longer-warning categories (#840)');

# THE DRIFT ROW.  The tables are static on purpose — PCL answers for its
# target perl whatever perl it runs under — so the comparison is only
# meaningful against a 5.40.x host (CI's is 5.38, s440).
SKIP: {
    my $hostv = sprintf("%.6f", $]);
    skip "the host perl is $], not 5.40.x — the tables are 5.40's", 1
        if $hostv !~ /^5\.040/;
    my $perl_out = `perl $dump_file 2>&1`;
    is($dump_out, $perl_out,
        'the three tables are line-for-line this 5.40 perl\'s (a drift fails here)');
}

# THE RUNTIME HALF of the same table (task #875).  The static mirror above is
# only what perl starts with: `warnings::register_categories` ALLOCATES, and a
# module that declares its own category as it loads produces a key no static
# table can carry.  `version.pm` is that module, and its registration is the
# whole difference between perl's 81 keys and PCL's 80 after `require
# experimental` — which is how this was found.
#
# `$BYTES` is in the same row because it is not free-standing trivia: perl's
# invariant is $LAST_BIT == $BYTES*8, so the stale 12 this runtime carried
# would have put the first runtime category at bit 96, on top of
# "deprecated::goto_construct".  Same 5.40 host gate as the drift row.
SKIP: {
    my $hostv = sprintf("%.6f", $]);
    skip "the host perl is $], not 5.40.x — the offsets are 5.40's", 1
        if $hostv !~ /^5\.040/;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
use warnings;
print "BYTES\t$warnings::BYTES\n";
print "base\t", scalar(keys %warnings::Offsets), "\n";
require version;
print "version\t", (defined $warnings::Offsets{version}
                    ? $warnings::Offsets{version} : "MISSING"), "\n";
warnings::register_categories("Zed::One", "Zed::Two", "all");
print "one\t$warnings::Offsets{'Zed::One'}\n";
print "two\t$warnings::Offsets{'Zed::Two'}\n";
print "all\t$warnings::Offsets{'all'}\n";
print "keys\t", scalar(keys %warnings::Offsets), "\n";
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'register_categories allocates like perl, and version.pm declares its own (#875)');
}

# #1689 / #871 (s550f): a version requirement is CHECKED, against the perl PCL
# answers as -- 5.40.3, one source for $], $^V and every requirement.  The
# programs print only what any perl from 5.36 to 5.98 prints alike (CI's perl
# is 5.38): the message up to its "--this is only" tail.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
sub try_it { my $r = eval $_[0]; (my $e = $@) =~ s/(--this is (?:only )?v[\d.]+, stopped).*/$1/s;
             $e =~ s/v[\d.]+, stopped\z/VER/; print "$_[0]: ", ($e eq '' ? "r=$r" : $e), "\n" }
try_it($_) for 'use 5.006; 1', 'use 5.6.1; 1', 'use v5.10; 1', 'use 5.010_001; 1', 'use v5.36; 1',
               'use 7; 1', 'use v5.99.0; 1', 'use 5.6; 1', 'use 5.8; 1', 'no 5.006; 1', 'no 7; 1',
               'no v5.10; 1', 'require 7; 1', 'require v5.36; 2';
print "new\n" if $] >= 5.036 && $^V ge v5.36.0;
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'use VERSION / no VERSION / require VERSION are checked against the perl PCL answers as (#1689, #871)');
}
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
BEGIN { for (qw(VNum VStr VNone VOwn)) { $INC{"$_.pm"} = 1 } }
BEGIN { package VNum; our $VERSION = 1.0; sub import { print "VNum import(@_[1..$#_])\n" } }
BEGIN { package VStr; our $VERSION = '1.20'; }
BEGIN { package VNone; sub import { print "VNone import\n" } }
BEGIN { package VOwn; our $VERSION = '0.5'; sub VERSION { print "VOwn::VERSION($_[1])\n"; 7 }
        sub import { print "VOwn import\n" } }
sub try_it { my $r = eval $_[0]; (my $e = $@) =~ s/ at \(eval \d+\).*//s;
             print "$_[0]: ", ($e eq '' ? "r=$r" : $e), "\n" }
try_it($_) for 'use VNum 1.0; 1', 'use VNum 1.10; 1', 'use VNum 0.5 qw(a b); 1', 'use VNum 2 qw(a); 1',
               'use VNum 2 (); 1', 'use VNum 1.0_1; 1', 'use VStr 1.2; 1', 'use VStr 1.3; 1',
               'use VNone; 1', 'use VNone 1; 1', 'use VOwn 3; 1', 'use List::Util 1.2 qw(sum); sum(1,2)';
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'use MODULE VERSION calls MODULE->VERSION(VERSION) after the load, before the import (#1689)');
}
# #6644 (s552b): perl's version reading is about what is written AGAINST the
# number (toke.c S_force_version): white space, `;`, `{`, `}` or the end make
# it the VERSION, a comma or `=>` written against it make it a list element.
# `use M 0.001006 -setup => 1` (the Sub::Exporter family) passed the version
# to import and lost `-setup`.  Both routes: the file's own `use` lines and a
# string eval's.  Fails on bb622291.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
BEGIN { $INC{"VDash.pm"} = 1 }
BEGIN { package VDash; our $VERSION = '1.5'; sub VERSION { print "VDash::VERSION($_[1])\n"; shift->SUPER::VERSION(@_) }
        sub import { shift; print "VDash import(@_) n=", scalar(@_), "\n" } }
use VDash 0.001006 -setup => 1;
use VDash 1.2 -foo, 'bar';
use VDash 1.2,'x';
sub try_it { my $r = eval $_[0]; (my $e = $@) =~ s/ at .*//s;
             print "$_[0]: ", ($e eq '' ? "r=$r" : $e), "\n" }
try_it($_) for 'use VDash 1.2 - 3; 1', 'use VDash 1.2=>"x"; 1', 'use VDash 1.2 +3; 1',
               'use VDash 0.5 -setup => 1; 1', 'use VDash 1.2 (); 1', 'use VDash 9.9 -foo; 1';
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'use MODULE VERSION -word: the number is the version unless a comma or => is written against it (#6644)');
}
# A class's OWN VERSION that hands its @_ on -- `shift->SUPER::VERSION(@_)`
# (the shape of a widely used option parser) or `UNIVERSAL::VERSION($c, @_)`:
# UNIVERSAL::VERSION took the raw @_ vector as the requirement, an EMPTY one
# too, and died "Invalid version format" -- `use X 2.24 qw(...)` killed a
# valid program at its first line (s550f review).  Its arguments flatten now,
# like isa / can / DOES (#3280).
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
BEGIN { $INC{"VSup.pm"} = $INC{"VFun.pm"} = 1 }
BEGIN { package VSup; require Exporter; our @ISA = ('Exporter'); our $VERSION = 2.57; our $req;
        sub VERSION { $req = $_[1] if @_ > 1; shift->SUPER::VERSION(@_) }
        sub import { shift; print "VSup import(@_)\n" } }
BEGIN { package VFun; our $VERSION = '1.20'; sub VERSION { my $c = shift; UNIVERSAL::VERSION($c, @_) } }
sub try_it { my $r = eval $_[0]; (my $e = $@) =~ s/ at .*//s;
             print "$_[0]: ", ($e eq '' ? "r=$r" : $e), "\n" }
try_it($_) for 'VSup->VERSION', 'VSup->VERSION(2.3)', 'use VSup 2.24 qw(:config no_ignore_case); 1',
               'use VSup 2.3; 1', 'use VSup 99; 1', 'VFun->VERSION', 'VFun->VERSION(1.1)',
               'VFun->VERSION(1.3)', 'UNIVERSAL::VERSION("VSup", 2)', 'UNIVERSAL::VERSION()';
print "req=$VSup::req\n";
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'an own VERSION that passes @_ to SUPER:: / UNIVERSAL::VERSION: the args flatten (s550f review)');
}
# A shipped shim of a module perl 5.40.3 ships carries THAT perl's $VERSION
# (the s550f review ruling; the static table is Pl/t/core-deps-01.t section
# 4): requirements every perl since 5.36 meets run.  The expected text is
# fixed -- CI's perl is older than the one PCL answers as.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
use Cwd 3.0; use Carp 1.52; use POSIX 2.0 (); use Config 0; use Errno 1.0;
use File::Spec::Functions 3.0; use Time::HiRes 1.97 ();
print "ran, Config ", ($Config::VERSION == $] ? "is" : "is not"), " \$]\n";
PERL
    close $fh;
    is(run_cl($pl_file), "ran, Config is \$]\n",
       'core shims meet the requirements perl meets: perl 5.40.3\'s $VERSION each (s550f review)');
}
# A pragma PCL lowers itself skips a version perl accepts (s550f review): `use
# overload 1.0 LIST` read the 1.0 as a key without a value and died "The
# value ...", and `use overload 1 (...)` / `1.00 ()` were dropped.  The one
# reader of a module VERSION (use_module_version_token) now tells the
# handler-list reader which token to skip.  The other pragmas already did.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh <<'PERL';
package S1; use overload 1.0 q("") => sub { "s1" }, '+' => sub { 42 }; sub new { bless {}, shift }
package S2; use overload 1 ('""' => sub { "s2" });
package S3; use overload 1.00 (); sub new { bless {}, shift }
package main;
use strict 1.0; use warnings 1.0; use utf8 1.0; { use integer 1.0; } use bytes 1.0;
use constant 1.0 X => 3; use vars 1.0 qw($v1); use lib 0.5; use parent 0.2 -norequire, 'S1';
my $a = S1->new; print "$a ", $a + 1, " X=", X, "\n";
print bless({}, 'S2') . "\n";
print ref(S3->new), " ", (overload::Overloaded(S3->new) ? "ov" : "plain"), " ", main->new, "\n";
PERL
    close $fh;
    is(run_cl($pl_file), scalar `perl $pl_file 2>&1`,
       'a pragma lowered by PCL skips a version perl accepts: use overload 1.0 LIST (s550f review)');
}

# The shim is gone: what loads is the REAL module, from perl's own lib.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh qq{require experimental;\n}
            . qq{print "V=\$experimental::VERSION IN=", }
            . qq{(\$INC{"experimental.pm"} =~ m{/lib/experimental\\.pm\$} ? "pcl-shim" : "real"), "\\n";\n};
    close $fh;
    chomp(my $g = run_cl($pl_file));
    my $perl_g = `perl $pl_file 2>&1`;
    chomp $perl_g;
    is($g, $perl_g,
        'the REAL experimental.pm loads under PCL, same VERSION as perl (#840)');
}

# ---- 5. a feature turned on by a MODULE's import (#7444) -------------------
#
# `sub import { feature->import('try') }` (Feature::Compat::Try) turns the
# feature on in the scope of the `use` line.  PCL reads the fact from the
# module's own import sub; the statement used to be DROPPED ("no bundle
# threshold for feature 'try'").  Outside that scope `try` stays a sub.
{
    my $dir = File::Temp::tempdir(CLEANUP => 1);
    for my $m ([TryOn => q{sub import { require feature; feature->import(qw( try )) }}],
               [TryUser => q{use TryOn; sub f { try { die "m\n" } catch ($e) { return "user $e" } }}]) {
        open my $mh, '>', "$dir/$m->[0].pm" or die "$dir/$m->[0].pm: $!";
        print $mh "package $m->[0]; $m->[1] 1;\n";
        close $mh;
    }
    test_src('a module\'s feature->import("try") turns try/catch on (#7444)', <<"PERL");
no warnings; use lib '$dir'; use TryOn;
sub f { try { die "x\\n" } catch (\$e) { return "caught \$e" } } print f();
for my \$i (1, 2) { try { die "l\$i\\n" if \$i == 1; print "ok \$i\\n" } catch (\$e) { print "c \$e"; next } }
print eval q{ my \$r = 0; try { die "ev\\n" } catch (\$x) { \$r = "in eval \$x" } \$r };
use TryUser; print TryUser::f();
PERL
    test_src('... in the scope of the `use` line only', <<"PERL");
no warnings; use lib '$dir';
sub try(&;\@) { my (\$c, \@h) = \@_; my \@r = eval { \$c->() }; if (\$\@) { \$_ = \$\@; return \$h[0]->() } \@r }
sub catch(&;\@) { \@_ }
print "a ", (try { die "x\\n" } catch { "c \$_" });
{ use TryOn; try { die "y\\n" } catch (\$e) { print "b \$e" } }
print "c ", (try { die "z\\n" } catch { "c \$_" });
PERL
    # A name the table does not hold still dies, and says which.
    my $doc = Pl::Parser::_ppi_new("1;\n");
    eval { Pl::Parser::feature_regions_of($doc, 'nosuch') };
    is($@, "PCL internal: feature 'nosuch' is not in the feature table (Pl::Parser %FEATURE_SINCE)\n",
       'an unknown feature name dies in one line naming it');
}
