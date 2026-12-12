#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/run-dist-t.pl under `timeout`: a t file that never ends must leave NO
# process behind (task #3064).  Before the fix `timeout` killed the perl
# wrapper and its SBCL kept spinning, orphaned, for hours (seven of them on
# the box at once, s513i) -- the SBCL ignores TERM while it is hung in Lisp
# code.  The children now run in their own SESSION (PCLProc::run_isolated),
# and a signal to the wrapper reaps that session, ending in KILL.
#
# NOT part of the Pl/t gate (it measures the harness).  Run it directly:
#   prove tools/t/run-dist-t.t
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);

my $root = "$RealBin/../..";
plan skip_all => 'sbcl not found' if !`which sbcl 2>/dev/null`;
plan tests => 13;

my $dist = tempdir(CLEANUP => 1);
mkdir "$dist/t" or die "$dist/t: $!";
open my $t, '>', "$dist/t/hang.t" or die;
# The file IGNORES TERM, as the hung SBCL does (that is what made the orphans).
print $t "\$SIG{TERM} = 'IGNORE'; print \"1..1\\n\"; print \"ok 1\\n\"; my \$i = 0; while (1) { \$i++ }\n";
close $t;

# The wrapper's pid names its SBCL's input file (/tmp/run-dist-t_PID.lisp).
my $tpid = fork() // die "fork: $!";
if (!$tpid) {
  open STDOUT, '>', '/dev/null'; open STDERR, '>', '/dev/null';
  exec 'timeout', 20, "$root/tools/run-dist-t.pl", '--rows', $dist, 't/hang.t';
  exit 127;
}
my ($wrapper, $saw_sbcl);
for (1 .. 190) {
  select undef, undef, undef, 0.1;
  $wrapper //= (child_pids($tpid))[0];
  $saw_sbcl ||= $wrapper && procs_matching("run-dist-t_$wrapper.lisp");
  last if $saw_sbcl;
}
waitpid($tpid, 0);
my $rc = $? >> 8;
select undef, undef, undef, 0.5;

is($rc, 124, 'the hung file is timed out (rc 124)');
ok($saw_sbcl, 'its SBCL was running before the timeout')
  or diag('never saw an sbcl for the wrapper -- the row below proves nothing');
my @left = procs_matching("run-dist-t_" . ($wrapper // 'none') . ".lisp");
is(scalar(@left), 0, 'and nothing that ran it is left alive');
kill 'KILL', @left;   # never leave an orphan behind, even on failure

# CWD = the dist root (#1575): a t-file that reads a RELATIVE fixture passes
# however the operator's shell stands, as it does under `prove` in the dist.
my $rdist = tempdir(CLEANUP => 1);
mkdir "$rdist/t" or die "$rdist/t: $!";
open my $fx, '>', "$rdist/t/fixture.txt" or die; print $fx "hello\n"; close $fx;
open my $rt, '>', "$rdist/t/rel.t" or die;
print $rt 'open my $f, "<", "t/fixture.txt" or die "no fixture: $!\n"; my $l = <$f>;'
        . ' print "1..1\n"; print $l eq "hello\n" ? "ok 1\n" : "not ok 1\n";' . "\n";
close $rt;
my $rout = `cd / && "$root/tools/run-dist-t.pl" --rows "$rdist" t/rel.t 2>&1`;
like($rout, qr/^pass=1 fail=0 /m, 'a relative fixture path resolves from the dist root')
  or diag($rout);

# A run that stops short of its plan is not silent (#3282): the TAP layer's
# planned-vs-ran diagnostic reaches the operator although no row failed.
open my $st, '>', "$rdist/t/short.t" or die;
print $st 'print "1..3\n"; print "ok 1\n"; print "# Looks like you planned 3 tests but ran 1.\n";' . "\n";
close $st;
my $sout = `cd / && "$root/tools/run-dist-t.pl" --rows "$rdist" t/short.t 2>&1`;
like($sout, qr/^# Looks like you planned 3 tests but ran 1\./m,
     'a run short of its plan shows its diagnostics') or diag($sout);

sub child_pids {
  my ($ppid) = @_;
  my @out;
  opendir my $d, '/proc' or return;
  for my $p (grep { /^\d+$/ } readdir $d) {
    open my $s, '<', "/proc/$p/stat" or next;
    my $l = <$s> // next;
    my @f = split ' ', substr($l, rindex($l, ')') + 1);
    push @out, $p if $f[1] == $ppid;
  }
  return @out;
}

sub procs_matching {
  my ($needle) = @_;
  my @n;
  opendir my $d, '/proc' or return;
  for my $p (grep { /^\d+$/ && $_ != $$ } readdir $d) {
    open my $c, '<', "/proc/$p/cmdline" or next;
    my $cmd = do { local $/; <$c> } // '';
    push @n, $p if index($cmd, $needle) >= 0;
  }
  return @n;
}

# TAP is read from STDOUT alone (#3241): a stderr line written without its
# newline must not swallow the plan line that follows it on stdout.
open my $gt, '>', "$rdist/t/glue.t" or die;
print $gt '$| = 1; print STDERR "noise without a newline"; print "ok 1\n"; print STDERR "more noise"; print "1..1\n";' . "\n";
close $gt;
my $gout = `cd / && "$root/tools/run-dist-t.pl" --rows "$rdist" t/glue.t 2>/dev/null`;
like($gout, qr/^PLAN\t1\t/m, 'a newline-less stderr line does not hide the plan')
  or diag($gout);

# A random /tmp/<name> in a row DESCRIPTION is written as /tmp/XXXX by the
# board's row writer (RULED s519 #2): the description is the join key.
open my $tt, '>', "$rdist/t/tmpname.t" or die;
print $tt 'print "1..2\n"; print "not ok 1 - Read contents of /tmp/MuB2nxVyim correctly\n";'
        . ' print "not ok 2 - kept /tmp/cpan-board.log\n";' . "\n";
close $tt;
unlink "$rdist/t/glue.t", "$rdist/t/rel.t", "$rdist/t/fixture.txt";
my $rowsf = "$rdist/rows.tsv";
system("cd / && \"$root/tools/cpan-scoreboard.pl\" --rows \"$rowsf\" \"$rdist\" >/dev/null 2>&1");
my $rows = do { open my $rf, '<', $rowsf or die "no rows file: $!"; local $/; <$rf> } // '';
like($rows, qr{\tRead contents of /tmp/XXXX correctly\t.*\n(?s:.*)\tkept /tmp/cpan-board\.log\t}m,
     'a random /tmp component is /tmp/XXXX in the row file, a named one is kept')
  or diag($rows);

# THE TAINT SWITCH (s547a, the CPAN-R rule's AMENDMENT 1; PCLDistPrereq::dist_perl_switches):
# the perl oracle runs a `#!perl -T` file with -T, as `make test` does -- without it
# perl dies at once ("-T" is on the #! line, it must also be used on the command line).
my $tdist = tempdir(CLEANUP => 1);
mkdir "$tdist/t" or die "$tdist/t: $!";
open my $tf, '>', "$tdist/t/taint.t" or die;
print $tf "#!perl -T\n" . 'print "1..1\n"; print ${^TAINT} ? "ok 1\n" : "not ok 1\n";' . "\n";
close $tf;
my $tcache = tempdir(CLEANUP => 1);
my $tout = `cd / && PCL_ORACLE_CACHE="$tcache" "$root/tools/run-dist-t.pl" --oracle-only "$tdist" t/taint.t 2>&1`;
like($tout, qr/^PERL\t1\t\t1\t0\t0$/m, 'the perl oracle runs a `#!perl -T` file tainted (the switch passed, as `make test` does)')
  or diag($tout);

# THE FACES (s550c, #6372; tools/lib/PCLFaces.pm): --rows names what a file
# that does not transpile is -- TRANSPILE-FAIL (pl2cl's exit, still rc 2),
# DIED (no rows: a non-zero exit, or a die at load) -- and counts its distinct
# dropped statements.  The board loads with RECOVERY (s550d): a die at load is
# caught and the run exits 0, so DIED is read from the RECOVERY line.
my $fdist = tempdir(CLEANUP => 1);
mkdir "$fdist/t" or die "$fdist/t: $!";
my %fx = (
  'tfail.t' => "{ package tmp; our \@c = (1,2);\n  package main;\n  { my \@c = (9); }\n  print \"\@c\\n\";\n}\n",
  'drop.t'  => "my \$x = 1;\nsub f :lvalue { \$x }\nprint \"1..1\\n\";\nprint \"ok 1\\n\";\nif (0) { f() = 3 }\n",
  'died.t'  => "use Test::More tests => 1;\ndie \"fixture: dies at load\\n\";\n",
  'gaveup.t' => "print STDERR \"fixture: gives up at load\\n\";\nexit 3;\nprint \"1..1\\nok 1\\n\";\n",
);
for my $n (sort keys %fx) { open my $fh, '>', "$fdist/t/$n" or die; print $fh $fx{$n}; close $fh }
my $fo = `cd / && "$root/tools/run-dist-t.pl" --rows "$fdist" t/tfail.t 2>/dev/null`;
my $frc = $? >> 8;
like($fo, qr/^FACE\tTRANSPILE-FAIL\tPCL: unsupported: `our` alias/m, 'a file pl2cl refuses: FACE TRANSPILE-FAIL with its first line, on STDOUT')
  or diag($fo);
is($frc, 2, 'and the exit status is still 2');
my $do = `cd / && "$root/tools/run-dist-t.pl" --rows "$fdist" t/drop.t 2>/dev/null`;
like($do, qr/^pass=1 fail=0 .*\n(?s:.*)^DROPS\t1$/m, 'a file with one dropped statement runs and reports DROPS 1')
  or diag($do);
my $eo = `cd / && "$root/tools/run-dist-t.pl" --rows "$fdist" t/died.t 2>/dev/null`;
like($eo, qr/^pass=0 fail=0 .*\n(?s:.*)^FACE\tDIED\tfixture: dies at load\n(?s:.*)^RECOVERY\t1\taborted-forms:1: fixture: dies at load/m,
     'a die before the first row, caught by the recovery load: FACE DIED with the abort\'s condition, beside its RECOVERY line')
  or diag($eo);
my $go = `cd / && "$root/tools/run-dist-t.pl" --rows "$fdist" t/gaveup.t 2>/dev/null`;
like($go, qr/^FACE\tDIED\tfixture: gives up at load$/m, 'a file that exits non-zero before its first row: FACE DIED with its first line')
  or diag($go);
