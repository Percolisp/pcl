#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# signals-01.t — %SIG and perl's signal dispositions (task #2107).
#
# Before s494g only ALRM was wired to %SIG: a `$SIG{INT}` / TERM / HUP / USR1
# / CHLD handler never ran, ^C printed an SBCL backtrace and exited 1, SIGTERM
# exited 0 (a supervisor read SUCCESS), and SIGPIPE was ignored, so
# `prog | head -1` ran to the end.  No suite saw it: no suite sends a signal
# from OUTSIDE the process.  This file does, through a helper that waits for
# the program's "ready" line before signalling it (the only honest way).
#
# perl 5.40.3 IS the oracle: every row runs the same program both ways and
# compares stdout AND the wait status (a death BY a signal is not an exit).
# The one row that asserts PCL's own answer is the runtime-owned USR2 (the
# SBCL garbage collector's stop signal on this build): PCL announces that the
# handler is not installed, as docs/not-supported.md "%SIG" says.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use POSIX ":sys_wait_h";
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt      = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 29;

my $workdir = tempdir(CLEANUP => 1);

# The environment on the record, once (task #2376): which SBCL, what the
# runtime derived from it, and what THIS process inherited.  CI run
# 36192024430 failed rows 9-11 on a machine whose SBCL build and inherited
# signal state nobody could see; the annotation now carries both.
{
    my $ver = `sbcl --version 2>&1`; chomp $ver;
    my $form = '(progn (format t "owned:~{ ~A~}~%inherited-ignore:~{ ~A~}~%"'
             . ' (mapcar (quote pcl::%p-signal-name) (sort (copy-list pcl::*p-sig-runtime-owned*) (quote <)))'
             . ' (let ((i (and (boundp (quote pcl::*p-sig-inherited*)) (symbol-value (quote pcl::*p-sig-inherited*)))))'
             . ' (if (listp i) (mapcar (quote pcl::%p-signal-name) i) (list i)))))';
    my $derived = `sbcl @sbcl_rt --eval '$form' --eval '(sb-ext:exit)' 2>&1`;
    $derived =~ s/\n+\z//;
    $derived = substr($derived, 0, 400);
    diag("$ver; runtime-derived: " . join('; ', split /\n/, $derived));
    diag("this test process: " . signal_state());
}

# SigIgn / SigBlk / SigCgt of THIS process (Linux /proc; elsewhere "n/a") plus
# the disposition of each signal NAMEd — a test's diagnostic, not the runtime.
sub signal_state {
    my (@names) = @_;
    my $s = 'no /proc';
    if (-r '/proc/self/status') {
        open(my $fh, '<', '/proc/self/status') or die;
        my %f = map { /^(\w+):\s*(\S+)/ ? ($1 => $2) : () } <$fh>;
        $s = join ' ', map { "$_=" . ($f{$_} // '?') } qw(SigIgn SigBlk SigCgt);
    }
    my %seen;
    for my $n (grep { !$seen{$_}++ } @names) {
        my $num = eval "POSIX::SIG$n()";
        next if !defined $num;
        my $old = POSIX::SigAction->new;
        POSIX::sigaction($num, undef, $old);
        my $h = $old->handler;
        $s .= " $n=" . (ref $h ? 'handler' : $h);
    }
    return $s;
}

sub status_str {
    my ($st) = @_;
    return $st if $st !~ /^-?\d+$/;
    return ($st & 127) ? "signal " . ($st & 127) : "exit " . ($st >> 8);
}

# Write TAG.pl and its transpile; returns (perl argv, PCL argv).
sub prepare {
    my ($tag, $body) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $cl_file = "$workdir/$tag.lisp";
    system("$pl2cl $src > $cl_file 2>/dev/null") == 0 or die "transpile $tag";
    return ([$^X, $src], ['sbcl', @sbcl_rt, '--load', $cl_file]);
}

# Run ARGV to completion: (stdout, stderr, wait status).  Optionally signal it
# once it printed "ready\n" (SIG), or read only ONE line and close the pipe
# (HEAD => 1, the `| head -1` shape).  INHERIT => [NAMES] starts it with those
# signals SIG_IGN, the way `nohup`, a shell's background job or a .NET parent
# (the GitHub Actions runner ignores PIPE) hands them over across exec.
# Reading is bounded (30 s): a program that never exits must fail its row, not
# hang the file.
sub run_one {
    my ($argv, %o) = @_;
    if ($o{inherit}) {
        $argv = [$^X, '-e', 'my $n = shift; $SIG{$_} = "IGNORE" for splice(@ARGV, 0, $n); exec @ARGV or die "exec: $!"',
                 scalar(@{$o{inherit}}), @{$o{inherit}}, @$argv];
    }
    pipe(my $r, my $w) or die;
    my $errf = "$workdir/err.$$." . int(rand(1e9));
    my $pid = fork // die;
    if (!$pid) {
        close $r;
        open STDOUT, '>&', $w or die; open STDERR, '>', $errf or die;
        open STDIN, '<', '/dev/null' or die;
        exec @$argv; die "exec: $!";
    }
    close $w;
    my $out = '';
    my $read_ok = eval {
        local $SIG{ALRM} = sub { die "read timeout\n" };
        alarm 30;
        if ($o{sig}) {
            my $ready = <$r>;
            kill $o{sig}, $pid;
        }
        if ($o{head}) {
            my $l = <$r>; $out = $l // '';
        } else {
            local $/; $out .= <$r> // '';
        }
        alarm 0;
        1;
    };
    alarm 0;
    close $r;
    if (!$read_ok) { kill 'KILL', $pid; $out .= "[no end of output after 30 s]\n" }
    my $st;
    for (1 .. 300) {
        my $k = waitpid($pid, WNOHANG);
        if ($k == $pid) { $st = $?; last }
        select undef, undef, undef, 0.1;
    }
    if (!defined $st) { kill 'KILL', $pid; waitpid($pid, 0); $st = 'still running after 30 s' }
    my $err = do { local $/; my $e; open($e, '<', $errf) ? (<$e> // '') : '' };
    unlink $errf;
    return ($out, $err, status_str($st));
}

# The same program under perl and PCL: stdout and status must agree.
sub same_as_perl {
    my ($tag, $body, $desc, %o) = @_;
    my ($perl, $pcl) = prepare($tag, $body);
    my ($po, $pe, $ps) = run_one($perl, %o);
    my ($co, $ce, $cs) = run_one($pcl, %o);
    is("$cs\n$co", "$ps\n$po", $desc)
        or diag("perl: $ps, stderr [$pe]\nPCL:  $cs, stderr [$ce]\n"
                . "test process: " . signal_state($o{sig} // 'PIPE', @{$o{inherit} // []}));
}

# 1-2: self-signals, deterministic.
same_as_perl('self-basic', <<'PERL', 'INT / TERM / USR1 handlers run on a self-kill and the program continues');
$| = 1; $SIG{INT} = sub { print "caught INT\n" }; $SIG{TERM} = sub { print "caught TERM\n" };
$SIG{USR1} = sub { print "caught $_[0]\n" };
kill "INT", $$; kill "TERM", $$; kill "USR1", $$; print "end\n";
PERL

same_as_perl('self-store', <<'PERL', 'the %SIG store seam: name qualification, named sub, local restore, IGNORE, delete, DEFAULT kills');
$| = 1;
sub named { print "named got $_[0]\n" }
$SIG{USR1} = "named"; print "stored=$SIG{USR1}\n"; kill USR1 => $$;
{ package Q; $SIG{HUP} = "h"; print "in Q: $SIG{HUP}\n"; }
$SIG{HUP} = \&named; kill HUP => $$;
{ local $SIG{USR1} = sub { print "local got $_[0]\n" }; kill USR1 => $$; }
kill USR1 => $$;
$SIG{USR1} = "IGNORE"; kill USR1 => $$; print "ignored ok\n";
my $got = 0; $SIG{USR1} = sub { $got++ }; kill USR1 => $$; kill USR1 => $$; print "count=$got\n";
my $r = eval { local $SIG{USR1} = sub { die "boom\n" }; kill USR1 => $$; 1 }; print "eval: ", ($r ? "no die\n" : "died $@");
my $d = delete $SIG{HUP}; print "deleted ", ref($d), " now ", (defined $SIG{HUP} ? "def" : "undef"), "\n";
@SIG{qw(HUP WINCH)} = (sub { print "slice $_[0]\n" }) x 2; kill HUP => $$; kill WINCH => $$;
$SIG{TERM} = "DEFAULT"; print "term=$SIG{TERM}\n";
$SIG{USR1} = "DEFAULT"; kill USR1 => $$; sleep 1; print "NOT REACHED\n";
PERL

# #5333 (s543l): `local %SIG` keeps the magic -- a handler stored in the scope
# (or by its list) is installed, a bare `local %SIG` leaves the caller's
# handlers and __WARN__ in force (perl's handlers change only by a store),
# and every signal the scope changed is back to the caller's at the exit,
# also through a die (the IGNORE comes back, then DEFAULT kills).  Every
# store-installs line failed on the base: the scope bound a plain table.
same_as_perl('local-sig', <<'PERL', 'local %SIG: a store in the scope installs, the caller\'s handlers stay in force, the exit restores (#5333)');
$| = 1; $SIG{USR1} = 'IGNORE';
{ local %SIG = (USR1 => sub { print "1 handled\n" }); kill 'USR1', $$; select(undef, undef, undef, 0.2); }
print "2 after\n"; kill 'USR1', $$;
$SIG{HUP} = sub { print "o $_[0]\n" };
{ local %SIG; $SIG{HUP} = sub { print "h $_[0]\n" }; kill HUP => $$; select(undef, undef, undef, 0.2); }
kill HUP => $$; select(undef, undef, undef, 0.2);
{ local %SIG; kill HUP => $$; select(undef, undef, undef, 0.2); print "3 bare\n" }
$SIG{__WARN__} = sub { print "W: $_[0]" }; { local %SIG; warn "in\n"; } warn "out\n";
eval { local %SIG = (%SIG, USR1 => sub { die "via usr1\n" }); kill USR1 => $$; select(undef, undef, undef, 0.2); 1 };
print "4 $@"; kill USR1 => $$; kill HUP => $$; select(undef, undef, undef, 0.2);
{ local %SIG; $SIG{USR1} = sub { print "5 inner\n" }; kill USR1 => $$; select(undef, undef, undef, 0.2); }
kill USR1 => $$; print "6 ignored\n"; $SIG{USR1} = "DEFAULT"; kill USR1 => $$; sleep 1; print "NOT REACHED\n";
PERL

# #5333 (s543l, the review's L1): the scope's %SIG is perl's EMPTY hash --
# keys 0, an element undef and not existing, false, an empty copy -- while
# the caller's USR1 handler and __WARN__ stay in force; a store adds its one
# key, `delete` removes it, a `local $SIG{X}` inside leaves no key, the list
# form holds its pairs, a sub's scope is empty each call.  Lines 1-7 failed on
# the batch's first form (a COPY of the caller's view: 67 keys, the caller's
# values); the handler lines failed on the base (a plain empty table: the
# outer handler and __WARN__ were lost and USR1 killed the program).
same_as_perl('local-sig-view', <<'PERL', 'local %SIG: the scope reads perl\'s empty hash while the caller\'s handlers stay in force (#5333)');
$| = 1; no warnings; sub nap { select(undef, undef, undef, 0.2) }
$SIG{USR1} = sub { print "outer\n" }; $SIG{__WARN__} = sub { print "W: $_[0]" };
{ local %SIG; print "1 ", scalar(keys %SIG), " ", (defined $SIG{USR1} ? "def" : "undef"), " ", (exists $SIG{USR1} ? "ex" : "noex"), " ", (defined $SIG{__WARN__} ? "def" : "undef"), " ", (%SIG ? "t" : "f"), "\n";
  my %c = %SIG; print "2 ", scalar(keys %c), "\n"; kill USR1 => $$; nap(); warn "w-in\n";
  $SIG{HUP} = 'IGNORE'; print "3 ", join(",", sort keys %SIG), "\n"; delete $SIG{HUP}; print "4 ", scalar(keys %SIG), "\n";
  { local $SIG{USR1} = sub { print "elem\n" }; kill USR1 => $$; nap(); } print "5 ", scalar(keys %SIG), "\n"; }
{ local %SIG = (USR1 => sub { print "list\n" }); print "6 ", scalar(keys %SIG), "\n"; kill USR1 => $$; nap(); }
sub f { local %SIG; scalar(keys %SIG) } print "7 ", f(), f(), " ", ref($SIG{USR1}), "\n"; kill USR1 => $$; nap();
PERL

# #5380 (s543l): a handler that DIES on a self-kill of a signal SBCL runs
# directly (HUP INT TERM WINCH) unwinds to the enclosing eval with its $@ --
# it ran inside kill's own error handler, which took the die for kill's
# failure and went on (USR1, relayed, was right: the control line); outside
# any eval the program dies by it (exit 255).  Every die line failed on the base.
same_as_perl('kill-die', <<'PERL', 'a handler that dies on a self-kill unwinds to the enclosing eval; outside any eval the program dies (#5380)');
$| = 1;
for my $s (qw(HUP INT TERM WINCH USR1)) {
  my $r = eval { local $SIG{$s} = sub { die "died-$s\n" }; kill $s => $$; "survived" };
  print "$s: ", ($r // "caught $@"); print "\n" if $r;
}
my $r = eval { my $i = eval { 1 }; local $SIG{TERM} = sub { die "outer\n" }; kill TERM => $$; "survived" };
print "nested: ", ($r // "caught $@");
eval { local $SIG{HUP} = sub { die "lineful" }; kill HUP => $$; 1 };
print "line: ", ($@ =~ /^lineful at \S+ line \d+\.$/ ? "has-line" : "[$@]"), "\n";
$SIG{HUP} = sub { die "bye\n" }; kill HUP => $$; print "NOT REACHED\n";
PERL

# #2260 / #5380 (s543l): the same die while a read BLOCKS -- the alarm timeout
# of perlfunc -- leaves the read and its eval, $@ the die, nothing after the
# read runs: readline (scalar and list), read, sysread, getc, eof, accept,
# recv.  Each primitive's generic error arm took the die for its own failure
# (the read then returned and the eval completed with $@ empty: every line
# failed on the base).  A child sends the ALRM after 0.2 s (no row waits a
# whole alarm second).
same_as_perl('block-die', <<'PERL', 'a handler that dies while a read / accept / recv blocks leaves it and its eval (#2260 #5380)');
$| = 1;
use Socket;
sub poke { my $pid = fork // die; if (!$pid) { select(undef, undef, undef, 0.2); kill ALRM => getppid(); exit 0 } $pid }
sub try_op {
  my ($name, $op) = @_;
  my $kid = poke(); my $after = 0;
  my $r = eval { local $SIG{ALRM} = sub { die "T-$name\n" }; $op->(); $after = 1; "done" };
  waitpid($kid, 0);
  print "$name: ", ($r // "caught $@"), ($r ? "\n" : ""), "  after=$after\n";
}
pipe(my $in, my $out) or die;
my ($buf, $c);
try_op("readline", sub { my $l = <$in> });
try_op("list", sub { my @l = <$in> });
try_op("read", sub { read($in, $buf, 10) });
try_op("sysread", sub { sysread($in, $buf, 10) });
try_op("getc", sub { getc($in) });
try_op("eof", sub { eof($in) });
socket(my $s, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die; bind($s, pack_sockaddr_in(0, inet_aton("127.0.0.1"))) or die; listen($s, 1) or die;
try_op("accept", sub { accept($c, $s) });
socket(my $u, PF_INET, SOCK_DGRAM, getprotobyname("udp")) or die; bind($u, pack_sockaddr_in(0, inet_aton("127.0.0.1"))) or die;
try_op("recv", sub { recv($u, $buf, 10, 0) });
PERL

# 6-7: sleep and alarm.
same_as_perl('alarm-sleep', <<'PERL', 'a handler that returns ends sleep early; one that dies leaves an eval');
$| = 1; $SIG{ALRM} = sub { print "alrm $_[0]\n" }; alarm 1; my $s = sleep 5;
print "sleep ", ($s <= 2 ? "early" : "late"), "\n";
my $r = eval { local $SIG{ALRM} = sub { die "timeout\n" }; alarm 1; sleep 5; 1 };
print "eval: ", ($r ? "no\n" : $@);
PERL

same_as_perl('alarm-default', <<'PERL', 'alarm with no handler kills the process by SIGALRM');
$| = 1; print "before\n"; alarm 1; sleep 3; print "NOT REACHED\n";
PERL

# 8-13: EXTERNAL signals, sent after "ready".
my $loop = '$| = 1; print "ready\n"; while (1) { select(undef, undef, undef, 0.05) }';
same_as_perl('ext-int', $loop, 'INT with no handler: death by the signal, quietly', sig => 'INT');
same_as_perl('ext-term', $loop, 'TERM with no handler: death by the signal (it used to EXIT 0)', sig => 'TERM');

my $handlers = '$| = 1; $SIG{INT} = sub { print "caught INT\n"; exit 7 }; $SIG{TERM} = sub { print "caught TERM\n"; exit 8 };'
             . ' $SIG{USR1} = sub { print "caught USR1\n"; exit 9 }; $SIG{HUP} = sub { print "caught HUP\n"; exit 3 };'
             . ' print "ready\n"; while (1) { select(undef, undef, undef, 0.05) }';
same_as_perl('ext-h-int',  $handlers, 'an external INT runs $SIG{INT}',  sig => 'INT');
same_as_perl('ext-h-term', $handlers, 'an external TERM runs $SIG{TERM}', sig => 'TERM');
same_as_perl('ext-h-usr1', $handlers, 'an external USR1 runs $SIG{USR1} (the relay thread)', sig => 'USR1');
same_as_perl('ext-h-sleep',
             '$| = 1; $SIG{HUP} = sub { print "caught HUP\n"; exit 3 }; print "ready\n"; while (1) { sleep 1 }',
             'an external HUP interrupts a sleep and runs $SIG{HUP}', sig => 'HUP');

# 14-15: SIGPIPE.
same_as_perl('pipe-default', 'print "line $_\n" for 1 .. 200000; print STDERR "reached the end\n";',
             'print into a closed pipe kills the producer by SIGPIPE (`| head -1`)', head => 1);
same_as_perl('pipe-ignore', <<'PERL', q{with $SIG{PIPE} = "IGNORE" print returns false and $! is EPIPE}, head => 1);
$| = 1; $SIG{PIPE} = "IGNORE"; my $n = 0;
for (1 .. 200000) { if (!print "line $_\n") { $n++; last } }
exit($n && $!{EPIPE} ? 42 : 1);
PERL

# 16-17: children.
# qx and a command pipe open are left out on purpose: perl lets a reaping
# handler take THEIR child's status ($? = -1); PCL cannot (SBCL reaps a
# run-program child before any Perl handler runs) -- docs/not-supported.md
# "%SIG".
same_as_perl('chld', <<'PERL', "a reaping CHLD handler runs and keeps system()'s status, as in perl");
$| = 1; my $n = 0;
$SIG{CHLD} = sub { while ((my $k = waitpid(-1, 1)) > 0) { $n++ } };
my $rc = system("sh", "-c", "exit 3"); print "system=", $rc >> 8, "\n";
my $pid = fork; if (!$pid) { exit 9 } sleep 1; print "reaped by handler: ", ($n > 0 ? "yes" : "no"), "\n";
PERL

same_as_perl('fork-relay', <<'PERL', 'fork keeps a relayed handler in both processes; a system() child does not inherit the block');
$| = 1; my $got = 0;
$SIG{USR1} = sub { $got++ };
my $rc = system("perl", "-e", 'kill USR1 => $$; sleep 1; print "child SURVIVED\n"');
print "system child: ", ($rc & 127 ? "signal " . ($rc & 127) : "exit " . ($rc >> 8)), "\n";
my $pid = fork; if (!$pid) { kill USR1 => $$; print "child got=$got\n"; exit 0 }
waitpid($pid, 0); kill USR1 => $$; print "parent got=$got\n";
my $pp = $$; my $k = fork; if (!$k) { kill USR1 => $pp; exit 0 } waitpid($k, 0); sleep 2;
print "after external: $got\n";
PERL

# 18: the runtime-owned signal, PCL's own answer (docs/not-supported.md "%SIG").
{
    my (undef, $pcl) = prepare('usr2', '$SIG{USR2} = sub { print "x\n" }; $SIG{USR2} = sub { 1 }; print "ok\n";');
    my ($o, $e, $s) = run_one($pcl);
    my @lines = grep { /\$SIG\{USR2\}/ } split /\n/, $e;
    ok($o eq "ok\n" && $s eq 'exit 0' && @lines == 1 && $lines[0] =~ /^PCL: %SIG: .*SBCL runtime/,
       'a USR2 handler is announced ONCE and not installed (runtime-owned)')
        or diag("stdout=[$o] status=$s stderr=[$e]");
}

# 19: ./runpcl stands in for perl: a signal death is re-raised, not exit 128+N.
{
    my $src = "$workdir/runpcl-term.pl";
    open(my $s, '>', $src) or die; print {$s} 'kill "TERM", $$; sleep 2; print "NOT REACHED\n";'; close $s;
    my ($o, undef, $st) = run_one(["$project_root/runpcl", $src]);
    is("$st|$o", 'signal 15|', './runpcl reports a signal death as one (PCLSbcl::exit_like)');
}

# 20-24: INHERITED ignores (task #2263).  A signal ignored when the process
# started stays ignored and reads back 'IGNORE'; any store into its slot
# replaces the ignore.  SBCL resets INT TERM ALRM CHLD PIPE at start-up, so
# PCL captures the dispositions BEFORE that (cl/pcl-runtime.lisp, "Boot").
# Row 20 is CI run 36192024430's row 11: the GitHub runner is a .NET process,
# and .NET ignores SIGPIPE for every child it starts.
same_as_perl('inh-pipe', 'print "line $_\n" for 1 .. 200000; print STDERR "reached the end\n";',
             'SIGPIPE ignored by the parent: print into a closed pipe fails, the program runs on, "Unable to flush stdout" exits 1',
             head => 1, inherit => ['PIPE']);

same_as_perl('inh-readback', <<'PERL', 'inherited ignores read back as IGNORE and a self-kill of each is survived (CHLD: perl resets it)',
$| = 1; print join(",", map { "$_=" . ($SIG{$_} // "undef") } qw(HUP INT TERM ALRM PIPE CHLD USR1)), "\n";
kill HUP => $$; kill INT => $$; kill TERM => $$; kill PIPE => $$; alarm 1; sleep 2; print "survived\n";
PERL
             inherit => [qw(HUP INT TERM ALRM PIPE CHLD)]);

same_as_perl('inh-bg-int', '$| = 1; print "ready\n"; my $t = time; select(undef, undef, undef, 0.05) while time - $t < 2; print "INT=$SIG{INT}, survived\n";',
             "a shell's background job ignores INT: an external INT does nothing",
             sig => 'INT', inherit => ['INT']);

same_as_perl('inh-store', <<'PERL', 'a store replaces an inherited ignore: a handler runs, DEFAULT kills',
$| = 1; $SIG{INT} = sub { print "caught $_[0]\n" }; kill INT => $$;
$SIG{PIPE} = "DEFAULT"; print "pipe=$SIG{PIPE}\n";
$SIG{TERM} = "DEFAULT"; kill TERM => $$; sleep 1; print "NOT REACHED\n";
PERL
             inherit => [qw(INT TERM PIPE)]);

same_as_perl('inh-pipe-default', '$SIG{PIPE} = "DEFAULT"; print "line $_\n" for 1 .. 200000; print STDERR "reached the end\n";',
             '$SIG{PIPE} = "DEFAULT" under an inherited ignore: the producer dies by SIGPIPE again',
             head => 1, inherit => ['PIPE']);

# 26: #5384 (s543ae) -- 4-arg select ACROSS A CHILD'S EXIT.  SBCL keeps its own
# SIGCHLD handler (run-program), so the kernel interrupted select(2) the moment
# a child exited and PCL handed back -1 / EINTR; perl, owning no CHLD handler,
# is never interrupted.  The program's CHLD is set to DEFAULT first (no
# inherited disposition reaches the row).  An EINTR no Perl handler caused is
# restarted with the time left; a handler that returns still ends the call
# with -1 / EINTR.  Every line failed but the last two on the base 019fd9e6.
# The last line also keeps $s2 in use: a socket never named again is closed by
# a collection although it is in scope, and $s1 then reads end of file (#7355).
same_as_perl('select-chld', <<'PERL', '4-arg select / IO::Select keep waiting across a child\'s exit; a CHLD handler interrupts (#5384)');
$| = 1; $SIG{CHLD} = 'DEFAULT';
use Socket; use IO::Select;
sub kid { my ($d, $w) = @_; my $pid = fork // die; if (!$pid) { select(undef, undef, undef, $d); syswrite $w, "x" if $w; exit 0 } $pid }
socketpair(my $s1, my $s2, AF_UNIX, SOCK_STREAM, 0) or die; my $rin = ""; vec($rin, fileno($s1), 1) = 1;
my @k = (kid(0.1), kid(0.5, $s2)); $! = 0;
my $n = select(my $r = $rin, undef, undef, undef); waitpid($_, 0) for @k;
print "undef timeout: n=$n ready=", vec($r, fileno($s1), 1), "\n";
sysread($s1, my $b, 1);
@k = (kid(0.1)); $! = 0; $n = select($r = $rin, undef, undef, 0.6); my $e = $!{EINTR} ? 1 : 0; waitpid($_, 0) for @k;
print "timeout: n=$n eintr=$e\n";
@k = (kid(0.1)); $n = select(undef, undef, undef, 0.4); waitpid($_, 0) for @k;
print "undef sets: n=$n\n";
@k = (kid(0.1), kid(0.5, $s2)); my @ready = IO::Select->new($s1)->can_read(3); waitpid($_, 0) for @k;
print "can_read: ", scalar(@ready), "\n";
sysread($s1, $b, 1);
{ local $SIG{CHLD} = sub { print "chld handler\n" }; @k = (kid(0.1)); $! = 0;
  $n = select($r = $rin, undef, undef, 3); $e = $!{EINTR} ? 1 : 0; waitpid($_, 0) for @k;
  print "handler: n=$n eintr=$e\n"; }
syswrite $s2, "z"; sysread($s1, $b, 1); print "the pair still works: $b\n";
PERL

# 27-28: #6310 (s550a) -- $SIG{CHLD} = 'IGNORE' REAPS the program's fork
# children.  perl gets SIG_IGN from the kernel: an exited child is gone
# (`kill 0` answers 0) and a wait for one blocks until it exits, then answers
# -1 with $! = ECHILD (10) and $? = -1.  PCL keeps SBCL's SIGCHLD handler
# (run-program) and chains a reaper that asks only the children `fork' made,
# by pid.  Row 28: `local` restores the handler; IGNORE, then a handler, then
# DEFAULT (a zombie again); a child already a zombie when IGNORE is stored is
# still waited for with its status (Linux reaps no zombie at the store).
# system / qx keep their statuses (perl: -1) and stay listed (ns-sig).
# INVERSE: on 61cc4dae both rows fail (`kill0=1`, `wait=<pid>`).
same_as_perl('chld-ignore', <<'PERL', "\$SIG{CHLD} = 'IGNORE' reaps fork children; wait / waitpid answer -1 / ECHILD (#6310)");
$| = 1; $SIG{CHLD} = 'IGNORE';
sub nap { select(undef, undef, undef, $_[0]) }
my $pid = fork // die; exit 0 if !$pid;
nap(0.5); print "exited: kill0=", kill(0, $pid), "\n";
my $w = wait; print "wait=$w status=$? echild=", ($! == 10 ? 1 : 0), "\n";
$pid = fork // die; if (!$pid) { nap(0.5); exit 5 }
print "running: kill0=", kill(0, $pid), " poll=", waitpid($pid, 1), " status=$?\n";
$w = waitpid($pid, 0); print "waitpid=$w status=$? echild=", ($! == 10 ? 1 : 0), " after=", kill(0, $pid), "\n";
my @k = map { my $s = $_; my $p = fork // die; if (!$p) { nap(0.2 * $s); exit $s } $p } 1, 2;
$w = wait; print "two: wait=$w gone=", join(",", map { kill(0, $_) } @k), " again=", wait, "\n";
PERL

same_as_perl('chld-ignore-scope', <<'PERL', "local \$SIG{CHLD} = 'IGNORE' is restored; a handler and DEFAULT after IGNORE; a zombie from before IGNORE keeps its status (#6310)");
$| = 1; my $got = 0;
sub nap { select(undef, undef, undef, $_[0]) }
$SIG{CHLD} = sub { $got++ };
{ local $SIG{CHLD} = 'IGNORE'; my $pid = fork // die; exit 0 if !$pid;
  nap(0.5); print "in scope: kill0=", kill(0, $pid), " wait=", wait, "\n"; }
print "restored: ", ref($SIG{CHLD}), "\n";
my $pid = fork // die; exit 7 if !$pid;
my $w = waitpid($pid, 0); print "handler: ok=", ($w == $pid ? 1 : 0), " status=", $? >> 8, " ran=", ($got ? 1 : 0), "\n";
$SIG{CHLD} = 'DEFAULT'; $pid = fork // die; exit 0 if !$pid;
nap(0.5); print "default: kill0=", kill(0, $pid), " reaped=", (waitpid($pid, 0) == $pid ? 1 : 0), "\n";
$pid = fork // die; exit 2 if !$pid;
nap(0.5); $SIG{CHLD} = 'IGNORE';
print "zombie: kill0=", kill(0, $pid), " wait=", (wait == $pid ? "pid" : "other"), " status=$?\n";
PERL

# #7101 / #6995 (s553i): a deleted signal key LEAVES %SIG, and the next store
# makes its cell again.  INVERSE: on a73a4de95 `delete @SIG{...}` dropped the
# cell for good, so the handler stored next was not installed and the signal
# killed the program (nothing printed); `delete $SIG{X}` left the key.
same_as_perl('sig-delete-key', <<'PERL', 'delete $SIG{X} / delete @SIG{...}: the key goes, a later handler is installed (#7101 #6995)');
$| = 1; sub nap { select(undef, undef, undef, 0.2) }
delete @SIG{qw(USR1 HUP)}; $SIG{USR1} = sub { print "h1\n" }; kill USR1 => $$; nap();
print exists $SIG{HUP} ? 1 : 0, exists $SIG{USR1} ? 1 : 0, scalar(grep { /^(HUP|USR1)$/ } keys %SIG), "\n";
print ref(delete $SIG{USR1}), exists $SIG{USR1} ? 1 : 0, "\n";
$SIG{TERM} = 'IGNORE'; my %d = delete %SIG{TERM}; print $d{TERM}, exists $SIG{TERM} ? 1 : 0, "\n";
$SIG{TERM} = sub { print "t1\n" }; kill TERM => $$; nap();
sub arg { $_[0] = sub { print "arg\n" } } delete $SIG{TERM}; arg($SIG{TERM}); kill TERM => $$; nap();
$SIG{USR1} = 'IGNORE'; { delete local $SIG{USR1}; print exists $SIG{USR1} ? 1 : 0, "\n" } print $SIG{USR1}, "\n"; { my @o = delete local @SIG{qw(USR1)}; print "@o\n" } print ref \$SIG{USR1}, " $SIG{USR1}\n";
{ local $SIG{HUP} = sub { print "loc\n" }; kill HUP => $$; nap(); } print exists $SIG{HUP} ? 1 : 0, "\n";
PERL
