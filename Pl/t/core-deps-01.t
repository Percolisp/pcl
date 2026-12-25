# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# core-deps-01.t — PCL depends on exactly PPI and Moo; nothing else that is
# not core perl (s440).  Since s527a PPI is VENDORED (vendor/PPI/lib, loaded
# through Pl::VendorPPI), so its own files are in this repository and only
# ITS non-core dependencies (tools/lib/PCLVendor.pm ppi_deps(): Clone,
# Params::Util, Safe::Isa, Task::Weaken -- section 3 below checks the list)
# are installed; they are in the closure below because the vendored PPI
# loads them.
#
# The first CI run (s439) failed because three Pl/*.pm files imported
# Data::Dump for their debug dumps: present on every dev machine via a distro
# package, absent on a stock runner, so the INSTALLED pl2cl died at compile
# time ("Can't locate Data/Dump.pm") — a failure the local rehearsal in a
# sanitized HOME could not see, because the dev perl is the dev perl.  This
# file is the static version of a stock machine:
#
#   1. the compiler (every Pl/**/*.pm, tools/lib/*.pm) and what the three
#      runners import are LOADED under the running perl, and every file that
#      pulls in must be (a) in this repository, (b) core for this perl, or
#      (c) PPI's or Moo's own namespace, or loaded by PPI / a Moo class with
#      has-new-with-extends (their dependency closure).  Anything else is a
#      dependency the README does not name and the installer does not check.
#
#   2. a test file's `use X` (anywhere — transpile subjects included) whose X
#      is a real installed module that is neither core nor in that closure is
#      flagged, UNLESS the file declares it as a FIXTURE with the guard
#      `eval { require X; 1 }` (the SKIP convention of misc-fixes-01.t,
#      pcl-dash-m-01.t, transpile-test-07.t: the row skips where the CPAN
#      module is absent and CI installs it so the row still runs).  A name
#      that does not resolve under this perl at all (`use TestMod` inside a
#      transpile subject) is a local fixture and is not flagged.

use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);
use Cwd qw(abs_path);
use File::Find;
use File::Temp qw(tempfile);
use Module::CoreList;

my $root = abs_path("$RealBin/../..");
my $perl = $^X;

# Run perl code in a child; return the sorted %INC paths it ended with.
sub child_inc {
    my ($label, $code) = @_;
    my ($efh, $err) = tempfile(UNLINK => 1);
    my $prog = $code . '; print "$_\n" for sort values %INC';
    my @out = qx{$perl -I"$root" -I"$root/tools/lib" -e '$prog' 2>"$err"};
    my $stderr = do { local $/; open my $e, '<', $err; <$e> // '' };
    is($?, 0, "$label: child perl loaded cleanly") or diag($stderr);
    chomp @out;
    return @out;
}

sub path_to_module {
    my ($rel) = @_;
    $rel =~ s/\.pm$//;
    $rel =~ s{/}{::}g;
    return $rel;
}

my @inc_dirs = grep { !ref } @INC;

# The module name a %INC path stands for, by the @INC dir it was found under.
sub module_of {
    my ($path) = @_;
    for my $dir (@inc_dirs) {
        next if index($path, "$dir/") != 0;
        return path_to_module(substr($path, length($dir) + 1)) if $path =~ /\.pm$/;
        return undef;                       # .ph / .pl / .al helper files
    }
    return undef;
}

# ---- 1. the closure of the two declared dependencies, exercised
my %closure = map { $_ => 1 } child_inc('PPI+Moo closure',
    'require Pl::VendorPPI; require PPI::Dumper; require PPI::Document;'
  . 'package CoreDeps::R; use Moo::Role; requires "x";'
  . 'package CoreDeps::T; use Moo; has x => (is => "rw"); has y => (is => "lazy", builder => sub { 1 });'
  . 'package CoreDeps::U; use Moo; extends "CoreDeps::T"; with "CoreDeps::R"; around x => sub { my $o = shift; $o->(@_) };'
  . 'package main; CoreDeps::U->new(x => 1)->y');
ok(scalar(keys %closure) > 10, "PPI+Moo closure loaded (" . scalar(keys %closure) . " files)");

sub allowed {
    my ($path) = @_;
    return 'repo'    if index(abs_path($path) // $path, $root) == 0;
    return 'closure' if $closure{$path};
    my $mod = module_of($path);
    return 'helper'  if !defined $mod;                            # .ph/.pl/.al next to a core module
    return 'core'    if Module::CoreList::is_core($mod, undef, $]);
    return 'dep-namespace' if $mod =~ /^(?:PPI|Moo)(?:::|$)/;
    return "NOT CORE: $mod ($path)";
}

# ---- 2. the compiler + the runners' own imports
my @mods;
find(sub { push @mods, path_to_module(substr($File::Find::name, length("$root/"))) if /\.pm$/ }, "$root/Pl");
@mods = grep { !/^Pl::t::/ } @mods;                 # the gate's helpers are not the compiler
for my $f (qw(pl2cl runpcl pcl)) {
    open my $fh, '<', "$root/$f" or die "$f: $!";
    while (<$fh>) { push @mods, $1 if /^use\s+([A-Z][\w:]*)/ }
    close $fh;
}
push @mods, path_to_module((split m{/}, $_)[-1]) for glob "$root/tools/lib/*.pm";
my %seen;
@mods = grep { !$seen{$_}++ } @mods;
my @loaded = child_inc('compiler + runners', join('; ', map { "require $_" } @mods));
my @bad = grep { /^NOT CORE/ } map { allowed($_) } @loaded;
is_deeply(\@bad, [], "the compiler + runners load only repo / core / PPI+Moo files")
    or diag("offenders:\n  " . join("\n  ", @bad));

# ---- 3. the test files
my %flag;
my %resolves;                                        # module -> installed path or ''
for my $t (sort(glob("$root/Pl/t/*.t"), glob("$root/Pl/t/*.pm"))) {
    open my $fh, '<', $t or die "$t: $!";
    my $text = do { local $/; <$fh> };
    close $fh;
    my %names = map { $_ => 1 } $text =~ /^\s*use\s+([A-Z][\w:]*)/mg;
    for my $m (sort keys %names) {
        next if $m =~ /^(?:Pl|PCL|Pcl)/ || $m =~ /^(?:PPI|Moo)(?:::|$)/;
        next if Module::CoreList::is_core($m, undef, $]);
        if (!exists $resolves{$m}) {
            (my $file = "$m.pm") =~ s{::}{/}g;
            my ($dir) = grep { -f "$_/$file" } @inc_dirs;
            $resolves{$m} = $dir ? "$dir/$file" : '';
        }
        next if $resolves{$m} eq '';                 # a local fixture: not installed here either
        next if index($resolves{$m}, $root) == 0;    # resolved from the repo
        next if $closure{ $resolves{$m} };
        next if $text =~ /eval \{ require \Q$m\E; 1 \}/;   # a declared CPAN fixture (SKIP guard)
        push @{ $flag{$m} }, substr($t, length("$root/"));
    }
}
is_deeply(\%flag, {}, "no test file imports an installed-but-non-core module without a fixture guard")
    or diag(join("\n", map { "$_: @{$flag{$_}}" } sort keys %flag));

# ---- 3. THE ONE LIST of the vendored PPI's dependencies (task #3924)
# tools/lib/PCLVendor.pm ppi_deps() is the list; the installer's remedy reads
# it.  (a) Every non-core module the vendored PPI loads must be on it (or be a
# sub-module of one, Params::Util::PP), so a new upstream `use` fails HERE,
# not on a stock CI runner -- the s528 incident was PPI master's hard
# `use YAML::PP`.  (b) The three places that cannot read a Perl table must
# name exactly it: the README's cpanm line, ci.yml's apt line and the install
# matrix's apt line.
{
    require "$root/tools/lib/PCLVendor.pm";
    my @deps = PCLVendor::ppi_deps();
    my %mod  = map { $_->[0] => 1 } @deps;
    my @ppi  = child_inc('vendored PPI alone',
        'require Pl::VendorPPI; require PPI; require PPI::Dumper; require PPI::Document;'
      . 'my $d = PPI::Document->new(\q{my $x = 1; sub f { 2 } print f();}); $d->index_locations;'
      . '$d->find(q{PPI::Token})');
    my @extra;
    for my $path (@ppi) {
        next if index($path, "$root/") == 0;                    # PCL's own, and vendor/PPI
        my $m = module_of($path) // next;
        next if Module::CoreList::is_core($m, undef, $]);
        next if $mod{$m} || grep { index($m, "${_}::") == 0 } keys %mod;
        push @extra, $m;
    }
    is_deeply(\@extra, [], 'the vendored PPI loads no non-core module that ppi_deps() does not list')
        or diag("add it to tools/lib/PCLVendor.pm ppi_deps() and to the install lines: @extra");

    my $slurp = sub { open my $fh, '<', "$root/$_[0]" or die "$_[0]: $!"; local $/; <$fh> };
    my ($cpanm) = $slurp->('README.md') =~ /^sudo cpanm --notest Moo (.*)$/m;
    is(join(' ', sort split ' ', $cpanm // ''), join(' ', sort keys %mod),
       "README's cpanm line installs exactly ppi_deps()");
    for my $f ('.github/workflows/ci.yml', 'tools/install-matrix/deps.sh') {
        my $text = $slurp->($f);
        my @missing = grep { $text !~ /\b\Q$_->[1]\E\b/ } @deps;
        is_deeply(\@missing, [], "$f installs every ppi_deps() package")
            or diag(join(' ', map { $_->[1] } @missing));
        unlike($text, qr/\blibyaml-pp-perl\b/, "$f does not install YAML::PP (PPI loads it only on demand)");
    }
}

# ---- 4. every shipped shim of a module perl 5.40.3 ships carries THAT perl's
# $VERSION (the s550f review ruling, s551).  PCL answers as perl 5.40.3
# (*p-perl-version*), and `use Module VERSION` is checked (#1689), so a shim
# whose $VERSION is absent or lower turns a valid program into a dead one at
# its first line, where a shim missing one function of that version fails
# only at that function.  The table is checked in: CI's perl is older and
# cannot be asked.  A shim that is not in the table must be named in
# %no_perl_version with its reason, so a new shim cannot arrive without one.
# Where the running perl's Module::CoreList knows 5.040003, the table itself
# is checked against it.
{
    my %perl_5_40_3 = (
        'B' => '1.89', 'B::Deparse' => '1.76', 'Carp' => '1.54',
        'Compress::Raw::Zlib' => '2.212', 'Config' => '5.040003', 'Cwd' => '3.91', 'Data::Dumper' => '2.189',
        'Digest::MD5' => '2.58_01', 'Digest::SHA' => '6.04', 'Encode' => '3.21',
        'English' => '1.11', 'Errno' => '1.38', 'Fcntl' => '1.18', 'File::Glob' => '1.42',
        'File::Spec' => '3.91', 'File::Spec::Functions' => '3.91', 'File::Spec::Unix' => '3.91', 'Hash::Util' => '0.32', 'Hash::Util::FieldHash' => '1.27',
        'IO' => '1.55', 'IO::Handle' => '1.55', 'List::Util' => '1.63',
        'MIME::Base64' => '3.16_01', 'Math::BigInt::Calc' => '2.003002', 'POSIX' => '2.20',
        'PerlIO::encoding' => '0.31', 'Scalar::Util' => '1.63', 'Socket' => '2.038',
        'Storable' => '3.32', 'Sub::Util' => '1.63', 'Test::Builder' => '1.302199', 'Test::Builder::Module' => '1.302199',
        'Test::Builder::Tester' => '1.302199', 'Test::More' => '1.302199', 'Test::Simple' => '1.302199', 'Test::Tester' => '1.302199',
        'Test2::API' => '1.302199',
        'Time::HiRes' => '1.9777', 'Unicode::Normalize' => '1.32', 'attributes' => '0.36', 'autodie' => '2.37',
        'bigint' => '0.67', 'bignum' => '0.67', 'bigrat' => '0.67', 'bytes' => '1.09', 'charnames' => '1.50',
        'constant' => '1.33', 'diagnostics' => '1.40', 'mro' => '1.29',
        'version' => '0.9930', 'warnings' => '1.70',
    );
    my %no_perl_version = (
        'Clone'         => 'a CPAN module: perl does not ship it',
        'Try::Tiny'     => 'a CPAN module: perl does not ship it',
        'B::Hooks::EndOfScope' => 'a CPAN module: perl does not ship it',
        'Package::Stash::PP' => 'a CPAN module: perl does not ship it',
        'indirect' => 'a CPAN module: perl does not ship it',
        'multidimensional' => 'a CPAN module: perl does not ship it',
        'bareword::filehandles' => 'a CPAN module: perl does not ship it',
        'Test::Builder::Extra' => "PCL's own second file of Test::Builder (s555ae): perl has none",
        'PCL::'         => "PCL's own namespace (the facts overlays, lib/PCL/Facts/)",
    );
    my @problems;
    my %shim;
    find(sub { $shim{ path_to_module(substr($File::Find::name, length("$root/lib/"))) } = $File::Find::name
                   if /\.pm\z/ }, "$root/lib");
    for my $m (sort keys %shim) {
        my $want = $perl_5_40_3{$m};
        if (!defined $want) {
            push @problems, "$m: a shim in neither the table nor the exceptions"
                unless $no_perl_version{$m} || grep { /::\z/ && index($m, $_) == 0 } keys %no_perl_version;
            next;
        }
        open my $fh, '<', $shim{$m} or die "$shim{$m}: $!";
        my $src = do { local $/; <$fh> };
        close $fh;
        my ($have) = $src =~ /^\s*(?:our\s+)?\$(?:\Q$m\E::)?VERSION\s*=\s*['"]?([\w.]+)/m;
        push @problems, "$m: \$VERSION " . ($have // 'ABSENT') . ", perl 5.40.3's is $want"
            if ($have // '') ne $want;
    }
    push @problems, map { "$_: in the table, but lib/ has no shim" } grep { !$shim{$_} } sort keys %perl_5_40_3;
    if (my $cl = $Module::CoreList::version{5.040003}) {
        push @problems, map { "$_: the table says $perl_5_40_3{$_}, Module::CoreList's 5.040003 says "
                                  . ($cl->{$_} // 'undef') }
                        grep { ($cl->{$_} // '') ne $perl_5_40_3{$_} } sort keys %perl_5_40_3;
    }
    is_deeply(\@problems, [], "every shim of a module perl 5.40.3 ships has that perl's \$VERSION (s550f review)")
        or diag(join("\n", @problems));
}

done_testing();
