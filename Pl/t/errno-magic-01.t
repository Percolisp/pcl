#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# errno-magic-01.t — task #561: the COMPUTED magics reach the glob path, and
# %! exists.
#
# `$!` worked, but it was not backed by an ordinary glob slot an alias could
# reach: ordinary emission reads it through an ACCESSOR (%SPECIAL_VARS: '$!' =>
# ['p-errno-string']), so no |$!| variable existed, p-glob-copy's `boundp` said
# no, and `*Y = *!; print $Y` printed "" where perl prints the strerror text.
# `%!` did not exist at all — `keys %!` was an unbound CL variable and the
# whole file died at LOAD.  t/re/reg_namedcapture.t is exactly that file.
#
# The fix is the shape `|$.|` already had: a defvar'd box holding a
# p-magic-cell whose getter/setter ARE p-errno-string and its setf, so the box
# and the accessor read one state; and a REAL hash on |%!| whose VALUES are
# magic cells over *p-errno-table*, so keys/values/each/exists are ordinary
# hash operations and only the element read is computed.  ZERO glob-path
# changes were needed: a scalar glob slot's value IS the p-box, so an alias is
# box aliasing once the variable exists.
#
# WHAT THE ROWS PIN.  The dualvar must survive the alias in BOTH directions
# ($Y+0 is the errno, "$Y" is the message); a write THROUGH the alias must
# reach C errno; `local $!` must still restore; %! must answer perl's own
# values ($!{NAME} is the errno NUMBER when $! holds it and 0 otherwise —
# never 1, and always defined) and its STORE must die as Errno's tied hash
# does.  Every expectation is the live `perl` answer, so a row that drifts
# reports what perl said.
#
# BOUNDARY, probed and deliberately NOT pinned: perl's `*! = *src` REPLACES
# the glob and $! becomes src's plain scalar; PCL's plain $! keeps computing,
# because its emission never reads the slot (docs/ir-spec.md §8).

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

plan tests => 12;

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

# ---- the #561 scalar half --------------------------------------------------

both_agree(<<'PL', '#561: *Y = *{"!"} and *Z = *! both alias the errno scalar');
no strict 'refs';
$! = 2;
print "1 direct=[$!]\n";
our $Y; *Y = *{"!"};
print "2 symref=[$Y]\n";
our $Z; *Z = *!;
print "3 star=[$Z]\n";
PL

both_agree(<<'PL', '#561: the DUALVAR survives the alias in both directions');
no strict 'refs';
$! = 13;
our $Y; *Y = *!;
print "1 str=[$Y] num=", $Y+0, "\n";
my $r = \$Y;
print "2 through-ref=[$$r] num=", $$r+0, "\n";
PL

both_agree(<<'PL', '#561: a WRITE through the alias sets C errno');
no strict 'refs';
$! = 2;
our $Y; *Y = *!;
$Y = 13;
print "1 errno=", $!+0, " str=[$!]\n";
PL

both_agree(<<'PL', '#561: `local $!` still saves and restores');
$! = 2;
{
  local $!;
  print "1 inside=", $!+0, "\n";
  $! = 5;
  print "2 inside-after-write=", $!+0, "\n";
}
print "3 restored=", $!+0, "\n";
PL

# ---- the %! half -----------------------------------------------------------

both_agree(<<'PL', '#561: %! element values are perl\'s (the NUMBER, or 0 — never 1)');
$! = 2;
print "1 ENOENT=[", $!{ENOENT}, "] true=", ($!{ENOENT} ? 1 : 0),
      " num=", $!{ENOENT}+0, "\n";
print "2 EACCES=[", $!{EACCES}, "] true=", ($!{EACCES} ? 1 : 0),
      " defined=", (defined $!{EACCES} ? 1 : 0), "\n";
$! = 13;
print "3 EACCES-now=[", $!{EACCES}, "] ENOENT-now=[", $!{ENOENT}, "]\n";
print "4 exists-EACCES=", (exists $!{EACCES} ? 1 : 0),
      " exists-BOGUS=", (exists $!{NOSUCHERRNONAME} ? 1 : 0), "\n";
print "5 aliased-numbers EAGAIN/EWOULDBLOCK: "; $! = 11;
print $!{EAGAIN}, "/", $!{EWOULDBLOCK}, "\n";
PL

both_agree(<<'PL', '#561: keys/values/each see one real entry per errno name');
$! = 2;
my @k = sort keys %!;
print "1 first5=", join(",", @k[0..4]), "\n";
my @v = values %!;
my $t = 0; for my $x (@v) { $t++ if $x }
print "2 same-count=", (scalar(@v) == scalar(@k) ? 1 : 0), " true=$t\n";
my $c = 0; while (my ($kk, $vv) = each %!) { $c++ }
print "3 each-count-matches=", ($c == scalar(@k) ? 1 : 0), "\n";
print "4 bool=", (%! ? 1 : 0), " has-ENOENT=", ((grep { $_ eq 'ENOENT' } @k) ? 1 : 0), "\n";
PL

# NOT pinned here: `$!` AFTER the failed store.  perl's own die path
# (Carp::confess) makes syscalls that clobber C errno, so perl reads 0 where
# PCL still reads 2 — perl's error machinery, not a semantic of %!.
both_agree(<<'PL', '#561: a STORE into %! is fatal, as Errno\'s tied hash is');
$! = 2;
my $ok = eval { $!{ENOENT} = 1; 1 };
print "1 write-ok=", ($ok ? 1 : 0), " msg=[", ($@ =~ /ERRNO hash is read only/ ? "read-only" : "OTHER"), "]\n";
$! = 2;
print "2 unchanged=[", $!{ENOENT}, "]\n";
PL

both_agree(<<'PL', '#561: *Y = *! reaches %! too — t/re/reg_namedcapture.t:26');
no strict 'refs';
$! = 2;
our %W; *W = *!;
print "1 gt0=", (0 < keys(%W) ? 1 : 0), "\n";
print "2 through-alias ENOENT=[", $W{ENOENT}, "] EACCES=[", $W{EACCES}, "]\n";
PL

# ---- #4284 (s536h): the status variables after a read ----------------------
# A read that REACHES END OF FILE clears $! (perlio.c's unix layer), once per
# EOF until a seek; read / sysread / syswrite / truncate clear it before they
# run (pp_sysread / pp_syswrite / pp_truncate SETERRNO(0,0)); getc at EOF is
# EBADF; eof() keeps $!; an in-memory handle keeps it.  PCL left $! as the
# last failed call had set it for all of them.
both_agree(<<'PL', '#4284: $! after reads that reach end of file, read/sysread/syswrite/truncate, getc, eof');
my $f = "/tmp/pcl-eof4284-$$.txt";
open(my $w, ">", $f) or die; print $w "a\nb\n"; close $w;
sub nz { -d "/nonexist-pcl-4284" }
my ($h, $buf, $n, $x, @a);
open($h, "<", $f) or die; nz(); @a = <$h>; print "1 list=", 0+$!, "\n"; nz(); @a = <$h>; print "2 again=", 0+$!, "\n"; close $h;
open($h, "<", $f) or die; $x = <$h>; nz(); $x = <$h>; print "3 buffered=", 0+$!, "\n"; $x = <$h>; print "4 eof-read=", 0+$!, "\n"; close $h;
open($h, "<", $f) or die; @a = <$h>; nz(); seek($h, 0, 1); $x = <$h>; print "5 after-seek=", 0+$!, "\n"; close $h;
open($h, "<", $f) or die; $x = <$h>; $x = <$h>; nz(); my $e = eof($h); print "6 eof=$e err=", 0+$!, "\n"; $x = <$h>; print "7 read-after-eof()=", 0+$!, "\n"; close $h;
open($h, "<", $f) or die; nz(); $n = read($h, $buf, 1); print "8 read=$n err=", 0+$!, "\n"; close $h; open($h, "<", $f) or die; nz(); $n = sysread($h, $buf, 1); print "9 sysread=$n err=", 0+$!, "\n"; close $h;
open($h, "<", $f) or die; @a = <$h>; nz(); my $c = getc($h); print "10 getc-eof=", (defined $c ? 1 : 0), " err=", 0+$!, "\n"; close $h;
open($h, ">>", $f) or die; nz(); $n = syswrite($h, "z"); print "11 syswrite=$n err=", 0+$!, "\n"; close $h;
nz(); $n = truncate($f, 1); print "12 truncate=$n err=", 0+$!, "\n";
my $s = "q\n"; open(my $m, "<", \$s) or die; nz(); @a = <$m>; print "13 in-memory=", 0+$!, "\n";
unlink $f;
PL

# A PROGRAM FILE is read to its end by perl's lexer, so a BEGIN-time ENOENT is
# gone when the run phase starts -- unless the file stops at __END__ (no EOF
# read).  `do FILE` that finds its file clears $! as require does (#4166).
both_agree(<<'PL', '#4284: a program file\'s run phase starts with $! = 0; do FILE clears it');
BEGIN { -d "/nonexist-pcl-4284" }
print "1 run-phase=", 0+$!, "\n";
my $f = "/tmp/pcl-do4284-$$.pl"; open(my $w, ">", $f) or die; print $w "1;\n"; close $w;
-d "/nonexist-pcl-4284"; do $f; print "2 do=", 0+$!, "\n"; unlink $f;
PL
both_agree(<<'PL', '#4284: a program that stops at __END__ keeps the BEGIN-time $!');
BEGIN { -d "/nonexist-pcl-4284" }
print "1 run-phase=", 0+$!, "\n";
__END__
tail
PL

# #6332 (s550e): `$! = $copy` where $copy holds a COPY of $! -- the dualvar
# (errno number + strerror string) -- gives the errno back.  The setter read
# the box's STRING half as a number, 0: core IO::Socket::connect's
# `$err = $!; ...; $! = $err if $err` left $! EMPTY after every refused
# IO::Socket::INET->new, so `... or die "...: $!"` lost its reason.  Row 4 is
# that shape with an open that fails, then an _error-style restore.
both_agree(<<'PL', '#6332: $! = a copy of $! restores the errno (IO::Socket::connect)');
$! = 111; my $e = $!; $! = 0; $! = $e; print "1 copy=", 0+$!, " [$!]\n";
my %h = (e => $e); $! = 0; $! = $h{e}; print "2 elem=", 0+$!, "\n";
{ local $! = $e; print "3 local=", 0+$!, "\n"; }
sub conn { my $err; if (!open(my $f, "<", "/nonexistent-pcl-6332/x")) { $err = $!; $@ = "open: $!"; } $! = $err if $err; $err ? undef : 1 }
sub fail { my $err = shift; { local($!); $! = 0; } $! = $err; return undef }
my $r = conn() || fail($!); print "4 chain=", 0+$!, " ", ($!{ENOENT} ? "ENOENT" : "-"), " [$@]\n";
PL
