#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# file-spec-01.t — s481b: `File::Spec->canonpath` in PCL's shim.
#
# PCL ships `lib/File/Spec.pm`, a Unix-only subset of the real module (its own
# header says "keep it in sync with the real File::Spec::Unix as methods are
# needed").  `canonpath` was one of the missing ones, and it is not a corner:
# `Path::Tiny::_path` — the constructor EVERY Path::Tiny object goes through —
# calls it, so all 30 of that dist's test files died at load with
#
#     Can't locate object method "canonpath" via package "File::Spec"
#
# where perl runs 29 of them for 1779 assertions (#1607's measurement, s481b).
#
# canonpath TIDIES a path textually and resolves nothing: `..` stays put except
# at the very front of an absolute path, where perl collapses it because `/`
# has no parent.  The expectations below are real perl 5.40.3's File::Spec,
# case for case, and the two `..` rows are the ones a "simplify the path"
# guess gets wrong.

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

plan tests => 11;

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = PCLCore::transpile("$pl2cl $pl_file");
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# One launch, twelve cases: every line is real perl's answer for that input.
is(run_cl(<<'PERL'), <<'OUT',
use File::Spec;
for my $c ('a//b', 'a/./b', './a/b', '/../../x', '/..', 'a/b/', '/', './',
           'foo/../bar', '', 'a///./b//', '/a/./../b') {
  printf "[%s] -> [%s]\n", $c, File::Spec->canonpath($c);
}
PERL
[a//b] -> [a/b]
[a/./b] -> [a/b]
[./a/b] -> [a/b]
[/../../x] -> [/x]
[/..] -> [/]
[a/b/] -> [a/b]
[/] -> [/]
[./] -> [.]
[foo/../bar] -> [foo/../bar]
[] -> []
[a///./b//] -> [a/b]
[/a/./../b] -> [/a/../b]
OUT
   'canonpath agrees with real File::Spec 5.40.3 on twelve paths');

is(run_cl(<<'PERL'), "undef\n",
use File::Spec;
my $r = File::Spec->canonpath(undef);
print defined $r ? "defined" : "undef", "\n";
PERL
   'canonpath(undef) returns undef, as File::Spec::Unix does (`return unless defined`)');

# The Path::Tiny shape that found this: a constructor calling canonpath.
is(run_cl(<<'PERL'), "a/b\n",
use File::Spec;
package Tiny;
sub new { my ($c, $p) = @_; bless { canon => File::Spec->canonpath($p) }, $c }
sub canon { $_[0]{canon} }
package main;
print Tiny->new('./a//./b/')->canon, "\n";
PERL
   'a class constructor may call it as a class method, which is how Path::Tiny does');

# Inverse: the methods that were already there still answer the same.
is(run_cl(<<'PERL'), "/ . .. a/b 1 \n",
use File::Spec;
print File::Spec->rootdir, " ", File::Spec->curdir, " ", File::Spec->updir,
      " ", File::Spec->catfile('a', 'b'),
      " ", File::Spec->file_name_is_absolute('/x'),
      " ", File::Spec->file_name_is_absolute('x'), "\n";
PERL
   'inverse: rootdir / curdir / updir / catfile / file_name_is_absolute unchanged');

# ── s492c, task #2007: catdir DROPPED the leading empty component ──────────
# `catdir("", "tmp")` was "tmp" where perl says "/tmp" — the empty part at the
# front is what says ROOT.  File::Temp builds a tempdir's parent as
# `catdir($volume, @dirs[0..$#dirs-1])` over a split absolute path, so the
# commonest call in the module, `tempdir(CLEANUP => 1)`, died "Parent
# directory (tmp) does not exist".  catdir/catfile are now File::Spec::Unix's
# own shape (join with a trailing empty part, then canonpath), and abs2rel is
# the real algorithm.  Expectations are real perl 5.40.3's.
is(run_cl(<<'PERL'), "[/tmp] [/tmp] [a/b] [/] [] [/etc/passwd] [a/b/c]\n",
use File::Spec;
my @d = File::Spec->splitdir("/tmp/XXXX");
print "[", File::Spec->catdir("", "", "tmp"), "] [", File::Spec->catdir("", @d[0..$#d-1]),
      "] [", File::Spec->catdir("a", "", "b"), "] [", File::Spec->catdir(""),
      "] [", File::Spec->catdir(), "] [", File::Spec->catfile("", "etc", "passwd"),
      "] [", File::Spec->catfile("a", "b", "c"), "]\n";
PERL
   'catdir keeps the LEADING empty component, which is root (perl-probed)');

is(run_cl(<<'PERL'), "[b/c] [../c] [.] [b]\n",
use File::Spec;
print "[", File::Spec->abs2rel("/a/b/c", "/a"), "] [", File::Spec->abs2rel("/a/c", "/a/b"),
      "] [", File::Spec->abs2rel("/a", "/a"), "] [", File::Spec->abs2rel("/a/b", "/a"), "]\n";
PERL
   'abs2rel exists and is File::Spec::Unix\'s algorithm');

is(run_cl(<<'PERL'), "dir file name-ok\n",
use File::Temp qw(tempdir tempfile);
my $d = tempdir(CLEANUP => 1);
my ($fh, $fn) = tempfile("pcl-gXXXXXX", TMPDIR => 1, UNLINK => 1, SUFFIX => ".txt");
print +(-d $d ? "dir" : "no-dir"), " ", (-f $fn ? "file" : "no-file"), " ",
      ($fn =~ m{^/tmp/pcl-g\w{6}\.txt$} ? "name-ok" : $fn), "\n";
PERL
   'File::Temp::tempdir/tempfile work again (they died in catdir)');

# ── s540e, task #4985: canonpath's FAST PATH ────────────────────────────────
# A path none of the six substitutions can touch comes back as it is (and the
# same path plus the ONE trailing slash catdir's join always adds comes back
# without it) -- 1.53 -> ~0.5 us a call under PCL.  A pure speed change: the
# answers are the full body's, so this row holds the paths on both sides of
# the guard's edge (a trailing slash, `./`, `/.hidden`, `x/..`, `/...`, a
# newline before the end) against real perl 5.40.3, and catdir / catfile over
# clean parts.  The guard's equivalence with the six substitutions was checked
# on every string of up to 8 characters over `/ . a \n` (s540e probe).
is(run_cl(<<'PERL'), <<'OUT',
use File::Spec;
for my $c ('a', 'a/', './', '.', '..', '../', '/a/', 'a/.b', '/.hidden', 'a/b/c.txt', '/a//b/',
           "a/\n", 'x/..', '/a/b', 'a/./', '...', '/...', '/./') {
  (my $s = File::Spec->canonpath($c)) =~ s/\n/\\n/g;
  (my $e = $c) =~ s/\n/\\n/g;
  print "[$e]>[$s] ";
}
print "\n";
print join(' ', map { "[$_]" } File::Spec->catdir('t', 'data'), File::Spec->catdir('.', 'a'),
  File::Spec->catdir('a', '/'), File::Spec->catdir('/', ''), File::Spec->catdir('..'),
  File::Spec->catfile('t', 'data', 'x.json'), File::Spec->catfile('.', 'a'),
  File::Spec->catfile('a', 'b', ''), File::Spec->catfile('/usr', 'lib')), "\n";
PERL
[a]>[a] [a/]>[a] [./]>[.] [.]>[.] [..]>[..] [../]>[..] [/a/]>[/a] [a/.b]>[a/.b] [/.hidden]>[/.hidden] [a/b/c.txt]>[a/b/c.txt] [/a//b/]>[/a/b] [a/\n]>[a/\n] [x/..]>[x/..] [/a/b]>[/a/b] [a/./]>[a] [...]>[...] [/...]>[/...] [/./]>[/] 
[t/data] [a] [a] [/] [..] [t/data/x.json] [./a] [a/b/] [/usr/lib]
OUT
   'canonpath fast path: the answers either side of the guard are perl\'s (#4985)');

# ── s555l, #7424: File::Spec IS-A File::Spec::Unix, as perl's is ────────────
# The shim answered for File::Spec only: @ISA was empty, File::Spec::Unix did
# not exist (core Module::Load::Conditional died in check_install), and a
# subclass got its own name as catfile's first part (#4582).  Both rows run the
# same program under perl.
sub same_as_perl {
    my ($code, $name) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1); print $fh $code; close $fh;
    is(run_cl($code), scalar(`$^X $file 2>&1`), $name);
}
same_as_perl(<<'PERL', 'File::Spec inherits File::Spec::Unix; subclasses and callers of the Unix class (#7424, #4582)');
use File::Spec;
print "[@File::Spec::ISA] ", (File::Spec->isa('File::Spec::Unix') ? "isa" : "not"), " ", (exists $INC{'File/Spec/Unix.pm'} ? "inc" : "no"), "\n";
my ($os) = $File::Spec::ISA[0] =~ /::(\w+)$/; print "$os ", File::Spec::Unix->catfile('a', 'b'), "\n";
{ package Sub; our @ISA = ('File::Spec'); }
print join(' ', Sub->catfile('a', 'b'), Sub->catdir('x', 'y'), Sub->join('q', 'r')), "\n";
{ package Over; our @ISA = ('File::Spec::Unix'); sub canonpath { my $s = shift; "<" . $s->SUPER::canonpath(@_) . ">" } }
print Over->catfile('a', 'b'), " ", Over->catdir('a', 'b'), "\n";
require File::Spec::Win32; print File::Spec::Win32->catfile('a', 'b', 'c.txt'), "\n";
use Module::Load::Conditional qw(check_install);
print check_install(module => 'File::Basename') ? "found" : "none", " ", check_install(module => 'No::Such::Module') ? "found" : "none", "\n";
PERL
same_as_perl(<<'PERL', 'every File::Spec::Unix method answers as perl\'s does (#7424)');
use File::Spec::Unix; use File::Spec::Functions qw(:ALL);
my $c = 'File::Spec::Unix';
$ENV{PATH} = '/bin::/usr/bin:'; $ENV{TMPDIR} = '/no/such/dir'; chdir '/usr';
sub s { join ',', map { defined $_ ? "<$_>" : 'undef' } @_ }
my %a = (
  abs2rel => [['/a/b/c', '/a'], ['x/y', 'z'], ['/a', '/a/b/../c'], ['/a/b', '/'], ['/', '/'], ['a']],
  canonpath => [['a//b/'], ['/../../x'], ['./'], [undef], ['///a']],
  case_tolerant => [[]], curdir => [[]], updir => [[]], rootdir => [[]], devnull => [[]], tmpdir => [[]], path => [[]],
  catdir => [['a', '..', 'b'], ['', 'x'], []], catfile => [['a', 'b', 'c.t'], ['f'], [], ['a/', '/b']],
  catpath => [['v', 'a', 'b'], ['', 'a/', 'b'], ['', '', 'b'], ['', 'a', ''], ['', 'a', '/b']],
  file_name_is_absolute => [['/a'], ['a'], [''], ["\n/a"]], no_upwards => [['.', '..', 'a', '.b'], [], ["..\n", '...']],
  rel2abs => [['a'], ['./x', '/base'], ['/a//b/'], ['..', 'rel'], ['x', '']], splitdir => [['a/b//c/'], ['/a'], [''], ['a']],
  splitpath => [['/a/b'], ['a/..'], ['a/b/.'], ['a/b', 1], ['f'], [''], ['..'], ["x\n/y/z"]],
  _collapse => [['a/../b'], ['/a/b/../../c/f'], ['../a/x']],
);
for my $m (sort keys %a) {
  for my $x (@{ $a{$m} }) {
    print "$m(", &s(@$x), ") = ", &s($c->$m(@$x)), ' ; ', &s(scalar $c->$m(@$x)), $m =~ /^_/ ? '' : ' ; ' . &s(&{"main::$m"}(@$x)), "\n";
  }
}
delete $ENV{PATH}; print "no PATH: ", scalar(my @p = $c->path), "\n";
PERL

# rel2abs answers canonpath of the joined path (#7404, s555f): it used to join
# only, and to give an absolute path back as it came.  Method and function; a
# base that is '' (the cwd), relative, or unclean; abs2rel and catdir beside it.
{
    my $code = <<'PERL';
use File::Spec; use File::Spec::Functions qw(rel2abs); chdir "/";
print join(" ", map { "[" . File::Spec->rel2abs($_, "/base") . "]" . (rel2abs($_, "/base") eq File::Spec->rel2abs($_, "/base") ? "" : "!") }
  "./x", "a/", "/a/", "/a//b", "/a/./b", ".", "", "..", "../x", "a//b", "/", "//", "./"), "\n";
print join(" ", map { "[" . File::Spec->rel2abs("x", $_) . "]" } "/base/", "", "rel", "./rel/", "/", "/b//c", undef), "\n";
print join(" ", map { "[" . File::Spec->rel2abs($_) . "]" } "x", "./x", ".", "/tmp/", "/a/../b"), "\n";
print join(" ", map { "[" . File::Spec->abs2rel(@$_) . "]" } ["/a/b/", "/a"], ["/a//b", "/a/./"], ["x/", "."], ["./x"]), " [", File::Spec->catdir("a", ".", "b/"), "]\n";
PERL
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1); print $fh $code; close $fh;
    is(run_cl($code), scalar(`$^X $file 2>&1`), 'rel2abs cleans the path as perl does (#7404)');
}
