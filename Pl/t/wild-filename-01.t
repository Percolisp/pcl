#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Task #755: a perl filename is a LITERAL string.  CL's namestring parser
# reads `*' `?' `[' as WILD components and `\' as an escape, so any path
# operation on such a name used to die ("Can't find the truename of wild
# pathname") or touch the WRONG file.  The runtime now routes every
# user-filename -> pathname conversion through the one seam %p-literal-path
# (sb-ext:parse-native-namestring).  glob() keeps its own wildcard parsing
# of the PATTERN by design (guarded by Pl/t/glob-01.t) -- but its RESULTS are
# filenames, so they are rendered by the one literal leaf-name renderer
# %p-dirent-name, which readdir shares (#755's output half + #800).
# Also guards the p-unlink/p-rename upgrades that rode along: unlink(2)
# removes a dangling symlink and answers EISDIR on a directory instead of
# crashing; rename(2) replaces an existing target.
#
# The oracle is REAL PERL run on the same program at test time.

use strict;
use warnings;
use Test::More tests => 23;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $pl2cl = './pl2cl';
my $runtime = 'cl/pcl-runtime.lisp';
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

my $prog = <<'PROG';
my $d = "/tmp/pcl_wildt_$$";
mkdir $d or die "mkdir: $!";
chdir $d or die "chdir: $!";
for my $n ("q_?_n", "b_[x]_n", "t_~_n", "s_\\_n", "*") {
    open my $fh, ">", $n or die "open($n): $!";
    print $fh "V:$n";
    close $fh;
    print "e($n)=", (-e $n ? 1 : 0), " s=", (-s $n), "\n";
    open my $in, "<", $n or die "reopen($n): $!";
    my $l = <$in>;
    close $in;
    print "r($n)=$l\n";
}
symlink("q_?_n", "*ln") or die "symlink: $!";
print "l=", (-l "*ln" ? 1 : 0), "\n";
rename("b_[x]_n", "out_*") or die "ren: $!";
print "ren=", (-e "out_*" ? 1 : 0), (-e "b_[x]_n" ? 1 : 0), "\n";
mkdir "d_*_ir" or die "mkdir wild: $!";
open my $sf, ">", "d_*_ir/in.txt" or die "open inner: $!";
close $sf;
open my $wf, ">", "d_*_ir/en*[t]ry?" or die "open wild inner: $!";
close $wf;
opendir(my $dh, "d_*_ir") or die "opendir: $!";
my @e = sort readdir($dh);
closedir $dh;
print "rd=[@e]\n";
# #800: a glob RESULT is a filename too, so the matched leaf comes back
# LITERALLY.  The escaped leaf also fed glob's own filter regex, so `gq`
# below (a `?` pattern over a name that CONTAINS `?`) used to match nothing.
my @g = sort glob("*");
print "gall=[@g]\n";
print "gq=[", join("|", sort glob("q_?_n")), "]\n";
print "gout=[", join("|", sort glob("out_*")), "]\n";
my $gex = 0;
$gex += (-e $_ ? 1 : 0) for @g;
print "gex=$gex/", scalar(@g), "\n";
symlink("/nope_$$", "dang") or die "symlink dang: $!";
print "dang=", unlink("dang"), "\n";
my $u = unlink("d_*_ir");
print "udir=$u\n";
unlink "d_*_ir/in.txt", "d_*_ir/en*[t]ry?";
rmdir "d_*_ir" or die "rmdir wild: $!";
my $cnt = 0;
$cnt += unlink($_) for ("q_?_n", "t_~_n", "s_\\_n", "*", "*ln", "out_*");
print "cnt=$cnt\n";
chdir "/";
rmdir $d or die "rmdir: $!";
print "done\n";
PROG

my ($fh, $pl_file) = tempfile(SUFFIX => '.pl');
print $fh $prog;
close $fh;

# Oracle: real perl on the same program.
my $perl_out = `perl $pl_file 2>&1`;

# PCL side.
my $cl_code = PCLCore::transpile(qq{$pl2cl --no-cache $pl_file});
my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp');
print $cl_fh $cl_code;
close $cl_fh;
my $pcl_out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
$pcl_out =~ s/^;.*\n//gm;
$pcl_out =~ s/PCL Runtime loaded\n?//g;
$pcl_out =~ s/STYLE-WARNING.*\n//g;
unlink $pl_file, $cl_file;

# The oracle must itself have run to completion, or every keyed compare
# below would pass vacuously on undef == undef.
like($perl_out, qr/^done$/m, 'perl oracle ran the battery to completion');

# Targeted rows first, so a failure names the broken area.
my %perl = map { /^([^=]+)=(.*)$/ ? ($1 => $2) : () } split /\n/, $perl_out;
my %pcl  = map { /^([^=]+)=(.*)$/ ? ($1 => $2) : () } split /\n/, $pcl_out;

is($pcl{'e(*)'},  $perl{'e(*)'},  'a file named only "*" is created and -e finds it');
is($pcl{'r(*)'},  $perl{'r(*)'},  'reading the "*" file returns its own content');
is($pcl{'r(s_\\_n)'}, $perl{'r(s_\\_n)'}, 'a literal backslash in a name is a character, not an escape');
is($pcl{'l'},     $perl{'l'},     '-l sees a symlink whose name contains a wildcard char');
is($pcl{'ren'},   $perl{'ren'},   'rename with wildcard chars in both names');
is($pcl{'rd'},    $perl{'rd'},    'readdir: wild-named dir listed, wild-named entries UNESCAPED (#755 output half)');
is($pcl{'gall'},  $perl{'gall'},  'glob RESULTS carry wild characters literally (#800 output half)');
is($pcl{'gq'},    $perl{'gq'},    'a `?` pattern MATCHES a name containing `?` -- the escaped leaf broke the filter too');
is($pcl{'gout'},  $perl{'gout'},  'a `*` pattern matches a name containing `*`');
is($pcl{'gex'},   $perl{'gex'},   'every name glob returns names an existing file (round trip)');
is($pcl{'dang'},  $perl{'dang'},  'unlink removes a DANGLING symlink (unlink(2), not probe-file)');
is($pcl{'udir'},  $perl{'udir'},  'unlink of a directory answers 0/EISDIR instead of crashing');
is($pcl{'cnt'},   $perl{'cnt'},   'unlink count over all wildcard-char names');

is($pcl_out, $perl_out, 'full wildcard-filename battery matches perl byte for byte');

# ---- STRINGS FROM AND TO THE SYSTEM ARE BYTES (#8540, #2685; s556e; ir-spec
# 2.6b) ----  Each program runs in its own directory under perl and under PCL;
# the names ON DISK are read by THIS perl (the oracle) after it, so a runtime
# that is only consistent with itself fails.
use File::Temp qw(tempdir);
sub on_disk { opendir my $d, $_[0] or die; return join ' ', map { sprintf '%vd', $_ } sort grep { !/^\./ } readdir $d }
sub bytes_row {
    my ($name, $code, @args) = @_;
    my ($pfh, $pf) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $pfh 'use File::Temp (); chdir shift; $| = 1; sub v { sprintf "%d:%vd", length $_[0], $_[0] }' . "\n$code"; close $pfh;
    my @res;
    for my $how (['perl'], ["$RealBin/../../pcl"]) {
        my $d = tempdir(CLEANUP => 1);
        local $ENV{PCL_BYTES_ROW} = "caf\xc3\xa9";
        open my $o, '-|', 'sh', '-c', 'exec "$@" 2>&1', 'sh', @$how, $pf, $d, @args or die;
        my $out = do { local $/; <$o> }; close $o;
        push @res, $out . "disk: " . on_disk($d) . "\n";
    }
    is($res[1], $res[0], $name);
}
my ($cafe, $smile) = ("caf\xc3\xa9", "\xe2\x98\xba");
bytes_row('#8540: a UTF-8 name in undecoded source is written once, not doubly encoded; mkdir, symlink, rename too',
    qq{open my \$f, ">", "na\xc3\xafve.txt" or die; mkdir "d$cafe"; symlink "$cafe", "s$cafe"; rename "na\xc3\xafve.txt", "$cafe"; }
  . qq{print -e "$cafe" ? 1 : 0, -d "d$cafe" ? 1 : 0, " ", v(readlink "s$cafe"), "\\n";});
# Right on the base too: it GUARDS the sink's reading (a name of decoded text whose
# letters are all below 256 is written as UTF-8, never as one Latin-1 byte).
bytes_row('a `use utf8` literal name with a Latin-1-range letter goes out as UTF-8',
    qq{use utf8; open my \$f, ">", "$cafe" or die; close \$f; print -e "$cafe" ? 1 : 0, "\\n"; print length("$cafe"), "\\n";});
bytes_row('#2685: @ARGV and %ENV hold bytes, and the decode idiom decodes them',
    q{use Encode; my $n = decode("UTF-8", $ARGV[0]); print v($ARGV[0]), " ", v($n), " ", v(decode_utf8($ENV{PCL_BYTES_ROW})), "\n";}
  . q{ open my $f, ">", $ARGV[0] or die; print -e $n ? "found\n" : "not found\n"; print -e encode_utf8($n) ? "found\n" : "not found\n";}
  . q{ my $x = $ARGV[1]; print utf8::decode($x) ? 1 : 0, " ", ord($x), "\n";}, $cafe, $smile);
bytes_row('a name with a character above 255 is its UTF-8 octets',
    q{my $n = "\x{263a}\xe9"; open my $f, ">", $n or die; close $f; print -e $n ? 1 : 0, " ", v(glob("*")), "\n"; mkdir "d$n"; chdir "d$n"; require Cwd; print((Cwd::getcwd() =~ m{([^/]+)\z}) ? v($1) : 0, "\n");});
bytes_row('a UTF-8 name goes round: readdir -> -e -> open -> rename -> unlink',
    q{open my $f, ">", $ARGV[0] or die; close $f; opendir my $d, "." or die; my ($n) = grep { !/^\./ } readdir $d; print v($n), $n eq $ARGV[0] ? " same" : " other", "\n";}
  . q{ print -e $n ? 1 : 0, open($f, "<", $n) ? 1 : 0, rename($n, "$n$n") ? 1 : 0, " ", v(glob "c*"), " ", unlink("$n$n"), "\n";}, $cafe);
bytes_row('a child gets the bytes: system, exec, backticks and an environment value',
    qq{my \$p = 'printf "%vd\\n", \$ARGV[0] // \$ENV{ZZ}'; system "perl", "-e", \$p, "$cafe"; system "perl", "-e", \$p, "\\x{263a}"; }
  . qq{{ no warnings; \$ENV{ZZ} = "\\x{263a}" } system "perl", "-e", \$p; print v(\$ENV{ZZ}), " ", v(`echo $cafe`), "\\n"; exec "perl", "-e", \$p, "$cafe";});
bytes_row('a module in a non-ASCII directory loads, twice (the second from the cache)',
    qq{mkdir "$cafe"; open my \$f, ">", "$cafe/PclBytesRow.pm"; print \$f "package PclBytesRow; sub f { __FILE__ } 1;"; close \$f; }
  . qq{print v(do { my \$o = `"\$ARGV[0]" -I"$cafe" -MPclBytesRow -e "print PclBytesRow::f()"`; \$o =~ s{.*/(?=caf)}{}s; \$o }), "\\n" for 1 .. 2;},
    "$RealBin/../../pcl");
bytes_row('#8569: %ENV downgrades text below 256 (a stored value reads back equal), key and local too',
    qq{my \$p = 'printf "%vd\\n", \$ENV{ZZ}'; use utf8; \$ENV{ZZ} = "$cafe"; print v(\$ENV{ZZ}), \$ENV{ZZ} eq "$cafe" ? " same" : " other", "\\n"; system "perl", "-e", \$p; }
  . qq{{ local \$ENV{ZZ} = "\x{c3}\x{a9}\x{c3}\x{a9}"; print v(\$ENV{ZZ}), "\\n"; system "perl", "-e", \$p } \$ENV{"Q$cafe"} = 3; print v(grep /^Qc/, keys %ENV), \$ENV{"Q$cafe"}, exists \$ENV{"Q$cafe"} ? 1 : 0, "\\n";});
