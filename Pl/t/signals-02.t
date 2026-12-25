#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# signals-02.t — WHEN a %SIG handler runs (#6903; docs/ir-spec.md §8, "Safe
# points and regions"): never inside a runtime operation, always before a
# waiting program is stuck.  perl is the oracle of every row: the same program
# is run both ways, stdout and wait status compared.  signals-01.t holds the
# dispositions; this file the delivery.
#
# Rows 1-9 fail on the base 3db75f939 (row 1 by luck of timing: about 19 runs in
# 20; row 9 for want of the two Socket constants, before it reaches a wait).
# Rows 10-18 passed there (a handler ran anywhere): they guard the closed set of
# safe points, whose missing member is a program that never sees its alarm.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $pl2cl   = "$RealBin/../../pl2cl";
my @sbcl_rt = PCLCore::sbcl_prefix("$RealBin/../../cl/pcl-runtime.lisp");
plan skip_all => "sbcl not found" if !`which sbcl 2>/dev/null`;
my $workdir = tempdir(CLEANUP => 1);

# ARGV's stdout and wait status, bounded: a program that never sees its signal
# must fail its row, not hang the file (row 7 on the base).  A healthy row ends
# within 20 s: it waits for its own one-second alarms.
sub run_one {
    my (@argv) = @_;
    pipe(my $r, my $w) or die;
    my $pid = fork // die;
    if (!$pid) {
        close $r;
        open STDOUT, '>&', $w or die; open STDERR, '>', "$workdir/err" or die;
        exec @argv; die "exec: $!";
    }
    close $w;
    my $out = '';
    my $ok = eval { local $SIG{ALRM} = sub { die "timeout\n" }; alarm 40; local $/; $out = <$r> // ''; alarm 0; 1 };
    alarm 0;
    if (!$ok) { kill 'KILL', $pid; $out .= "[no end after 40 s]\n" }
    waitpid $pid, 0;
    return "$out" . '[status ' . $? . ']';
}

sub same_as_perl {
    my ($tag, $desc, $body) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} "use strict; use warnings; \$| = 1;\n$body"; close $s;
    system("$pl2cl $src > $workdir/$tag.lisp 2>/dev/null") == 0 or die "transpile $tag";
    # both sides at once: the rows are mostly waiting for their own alarms
    open(my $p, "-|") // die or do { print run_one($^X, $src); close STDOUT; require POSIX; POSIX::_exit(0) };
    my $got = run_one("sbcl", @sbcl_rt, "--load", "$workdir/$tag.lisp");
    is($got, do { local $/; <$p> }, $desc);
}

# One long operation (a sort of 600,000 strings, about half a second in both)
# and a child that sends signals into the middle of it.
my $long = <<'PERL';
my $x = 1; my @big = map { $x = ($x * 1103515245 + 12345) % 2147483648; "k$x" } 1 .. 600000; my @o;
sub bg { my @s = @_; my $pp = $$; my $k = fork; if (!$k) { for (@s) { select undef, undef, undef, 0.03; kill $_ => $pp } kill KILL => $$ } $k }
PERL

same_as_perl('table', 'a handler that writes a hash never runs inside a hash operation (#6903)', <<'PERL');
my %h; my $hits = 0; $SIG{USR1} = sub { $hits++; $h{"s$hits.$_"} = 1 for 1 .. 50 };
my $pp = $$; my $kid = fork; if (!$kid) { while (1) { select undef, undef, undef, 0.002; exit 0 if getppid() != $pp; kill USR1 => $pp } }
my $bad = 0; for my $r (1 .. 300) { %h = (); for my $i (1 .. 20000) { $h{"m$i"} = $i } for my $i (1 .. 20000) { $bad++ if !defined $h{"m$i"} } }
kill TERM => $kid; waitpid $kid, 0; print "bad=$bad ", ($hits > 10 ? "ran" : "no"), "\n";
PERL

same_as_perl('nest', 'the same signal waits for its own handler, another one nests at the handler\'s safe points', <<'PERL');
my ($d, $n) = (0, 0);
$SIG{USR1} = sub { $d++; print "in USR1 depth=$d\n"; if ($d == 1 && !$n++) { kill USR1 => $$; my $q = 0; $q++ for 1 .. 1000; print "after self\n" } $d-- };
kill USR1 => $$; print "one\n";
$SIG{INT} = sub { print "INT in\n"; kill HUP => $$; my $q = 0; $q++ for 1 .. 1000; print "INT out\n" }; $SIG{HUP} = sub { print "HUP\n" };
kill INT => $$; print "two\n";
$SIG{USR1} = sub { print "USR1 in\n"; kill INT => $$; print "USR1 out\n" }; $SIG{INT} = sub { print "INT\n" };
kill USR1 => $$; print "three\n";
PERL

same_as_perl('order', 'signals that wait together run in signal-number order', $long . <<'PERL');
$SIG{$_} = sub { print "got $_[0]\n" } for qw(TERM USR1 INT); my $k = bg("TERM", "USR1", "INT"); @o = sort @big; print "end\n"; waitpid $k, 0;
PERL

same_as_perl('diefirst', 'a handler that dies leaves the others marked: they run when the next signal arrives', $long . <<'PERL');
$SIG{USR1} = sub { die "from USR1\n" }; $SIG{TERM} = sub { print "TERM ran\n" }; $SIG{HUP} = sub { print "HUP ran\n" };
my $k = bg("USR1", "TERM"); my $r = eval { @o = sort @big; my $z = 1; 1 }; print "r=", $r ? 1 : 0, " err=", $@ || "none\n";
my $q = 0; $q++ for 1 .. 100000; waitpid $k, 0; print "end\n"; kill HUP => $$; print "after HUP\n";
PERL

same_as_perl('errno', '$! and $@ are the program\'s after a handler that returns (#7350)', <<'PERL');
$SIG{USR1} = sub { open my $f, "<", "/nonexistent"; eval { die "x\n" } };
$! = 13; $@ = "keep"; kill USR1 => $$; print $! + 0, " $@\n";
$SIG{ALRM} = sub { $! = 2 }; $! = 13; alarm 1; my $x = 0; my $t = time; $x++ while time - $t < 2; print $! + 0, "\n";
PERL

# No time is measured here (the row failed when the set-up took longer than an
# alarm(1) before it): the alarm is set by the statement before the waiting call,
# and the child that would end the wait acts only 2 s AFTER the handler ran, so a
# call that is made again after the handler answers "connected", "n=1", "got", "locked".
# `accept late' is the other order: the handler has run before accept is entered.
same_as_perl('eintr', 'accept, recv, sysread, flock answer false with EINTR after a handler; one that ran before accept leaves it waiting (#7351)', <<'PERL');
use Socket; my ($h, $gr, $gw); $SIG{ALRM} = sub { $h++; syswrite $gw, "h" };
sub later { my ($c, $first) = @_; my $k = fork; if (!$k) { $first->() if $first; sysread $gr, my $b, 1; select undef, undef, undef, 2; $c->(); kill KILL => $$ } $k }
sub server { socket(my $s, AF_INET, SOCK_STREAM, 0) or die; bind($s, sockaddr_in(0, INADDR_LOOPBACK)) or die; listen($s, 5) or die;
  my $at = getsockname($s); ($s, later(sub { socket(my $c, AF_INET, SOCK_STREAM, 0); connect($c, $at) })) }
my %w = (
  accept => sub { my ($s, $k) = server(); alarm 1; my $r = accept(my $n, $s); return ($r ? "connected" : "false " . ($! + 0), $k) },
  'accept late' => sub { my ($s, $k) = server(); alarm 1; select undef, undef, undef, 0.1 while !$h; my $r = accept(my $n, $s); return ($r ? "connected" : "false " . ($! + 0), $k) },
  sysread => sub { pipe(my $r, my $w); my $k = later(sub { syswrite $w, "x" }); alarm 1; my $n = sysread $r, my $b, 1; return (defined $n ? "n=$n" : "undef " . ($! + 0), $k) },
  recv => sub { socketpair(my $p, my $q, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die; my $k = later(sub { syswrite $q, "x" }); alarm 1; my $n = recv $p, my $b, 1, 0; return (defined $n ? "got" : "undef " . ($! + 0), $k) },
  flock => sub { my $f = "$0.$$.lock"; open my $p, ">", $f; pipe(my $r, my $w); my $q;
    my $k = later(sub { }, sub { open $q, ">", $f; flock $q, 2; syswrite $w, "x" });
    sysread $r, my $b, 1; alarm 1; my $n = flock $p, 2; my $e = $! + 0; return ($n ? "locked" : "false $e", $k) },
);
for my $k (sort keys %w) { $h = 0; pipe($gr, $gw) or die; my ($r, $pid) = $w{$k}->(); print "$k h=$h $r\n"; kill KILL => $pid; waitpid $pid, 0; alarm 0 }
PERL

same_as_perl('diewrite', 'a handler\'s die leaves a blocked syswrite, print, send, pipe close (#7352)', <<'PERL');
use Socket; $SIG{PIPE} = 'IGNORE'; my $big = "x" x 300000;
my %w = (syswrite => sub { my ($r, $w) = @_; syswrite $w, $big for 1 .. 3 }, print => sub { my ($r, $w) = @_; print $w $big for 1 .. 3 },
  send => sub { socketpair(my $p, my $q, AF_UNIX, SOCK_STREAM, PF_UNSPEC); send $p, $big, 0 for 1 .. 20 },
  pclose => sub { open my $p, "-|", "sleep 3"; close $p });
for my $k (sort keys %w) { pipe(my $r, my $w); my $ok = eval { local $SIG{ALRM} = sub { die "timeout\n" }; alarm 1; $w{$k}->($r, $w); alarm 0; 1 };
  print "$k ok=", $ok ? 1 : 0, " err=", $@ || "none\n"; close $r; close $w }
PERL

same_as_perl('dieflush', 'a handler\'s die leaves a blocked flush: $| = 1, system, close (#7352)', <<'PERL');
$SIG{PIPE} = 'IGNORE'; my $big = "x" x 5000;
sub timed { my ($c) = @_; my $r = eval { local $SIG{ALRM} = sub { die "timeout\n" }; alarm 1; $c->(); alarm 0; 1 }; return $r ? "ended" : "left by $@" }
my %w = (autoflush => sub { my $o = select $_[0]; my $r = eval { $| = 1; 1 }; my $e = $@; select $o; die $e if !$r }, system => sub { system "true" }, close => sub { close $_[0] });
for my $k (sort keys %w) { my $f = "$0.$$.$k"; system("mkfifo", $f) and die; open my $r, "+<", $f or die; open my $w, ">", $f or die; timed(sub { syswrite $w, "x" x 65536 for 1 .. 40 }); print $w $big;
  my $t = time; my $e = timed(sub { $w{$k}->($w) }); chomp $e; print "$k $e", (time - $t > 4 ? " LATE" : ""), "\n"; close $r; close $w }
PERL

same_as_perl('timeo', 'a socket with a timeout keeps it; the other descriptors are still left with EINTR', <<'PERL');
use Socket; my $h = 0; $SIG{ALRM} = sub { $h++ };
socketpair(my $p, my $q, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die; setsockopt($p, SOL_SOCKET, SO_RCVTIMEO, pack("l!l!", 1, 0)) or die "opt $!";
my $n = sysread $p, my $b, 1; print defined $n ? "n=$n" : "undef " . ($!{EAGAIN} ? "EAGAIN" : $! + 0), " h=$h\n";
pipe(my $r, my $w); my $k = fork; if (!$k) { select undef, undef, undef, 4; syswrite $w, "x"; kill KILL => $$ }
alarm 1; $n = sysread $r, $b, 1; print defined $n ? "n=$n" : "undef " . ($!{EINTR} ? "EINTR" : $! + 0), " h=$h\n"; kill KILL => $k; waitpid $k, 0;
PERL

same_as_perl('before-store', 'a signal that came before a %SIG store or the end of `local\' runs the handler it found', $long . <<'PERL');
my $k = bg("USR1"); $SIG{USR1} = sub { print "outer\n" }; { local $SIG{USR1} = sub { print "inner\n" }; @o = sort @big; } waitpid $k, 0;
$SIG{HUP} = sub { print "handler\n" }; $k = bg("HUP"); @o = sort @big; $SIG{HUP} = "IGNORE"; print "end\n"; waitpid $k, 0;
PERL

same_as_perl('fork', 'a signal that waits at a fork is handled once, by the parent', $long . <<'PERL');
my $n = $$; $SIG{USR1} = sub { print $$ == $n ? "parent handler\n" : "CHILD HANDLER\n" };
my $k = bg("USR1"); @o = sort @big; my $c = fork; if (!$c) { exit 0 } waitpid $c, 0; print "end\n"; waitpid $k, 0;
PERL

my $timeout = 'sub t { my ($n, $c) = @_; my $t = time; my $r = eval { local $SIG{ALRM} = sub { die "timeout\n" }; alarm 1; $c->(); alarm 0; 1 }; '
            . 'print "$n: ", $r ? "ended" : "left by $@"; print "$n LATE\n" if time - $t > 5 } ' . "\n";

same_as_perl('loops', 'safe points: every loop form, redo and goto', $timeout . <<'PERL');
my ($i, $e) = (0, 0);
t(while => sub { while (!$e) { $i++ } }); t(until => sub { until ($e) { $i++ } }); t(cfor => sub { for ($i = 0; $i >= 0; $i++) { } });
t(foreach => sub { for my $x (1 .. 4e9) { } }); t(modifier => sub { $i++ while !$e }); t(dowhile => sub { do { $i++ } while !$e });
t(block => sub { { $i++; redo if !$e } }); t(redo => sub { for my $x (1) { $i++; redo if !$e } });
t(label => sub { OUT: for my $x (1) { for my $y (1) { $i++; redo OUT if !$e } } }); t(goto => sub { AGAIN: $i++; goto AGAIN if !$e; });
PERL

same_as_perl('calls', 'safe points: recursion without a loop (named, anonymous, method)', $timeout . <<'PERL');
sub fib { my $n = shift; $n < 2 ? $n : fib($n - 1) + fib($n - 2) } my $f; $f = sub { my $n = shift; $n < 2 ? $n : $f->($n - 1) + $f->($n - 2) };
sub O::m { my ($s, $n) = @_; $n < 2 ? $n : $s->m($n - 1) + $s->m($n - 2) }
t(named => sub { fib(60) }); t(anon => sub { $f->(60) }); t(method => sub { my $o = bless {}, 'O'; $o->m(60) });
PERL

same_as_perl('blocks', 'safe points: map, grep, sort, first, s///e', $timeout . <<'PERL');
use List::Util qw(first); my @l = (1 .. 300000); my $s = "ab" x 200000;
sub again { my $c = shift; sub { while (1) { $c->() } } }
t(map => again(sub { my @x = map { my $q = $_; $q * 2 } @l })); t(grep => again(sub { my $n = grep { $_ % 7 == 3 } @l }));
t(sort => again(sub { my @x = sort { ($a * 7919) % 100003 <=> ($b * 7919) % 100003 } @l })); t(first => again(sub { my $x = first { $_ > 9e6 } @l }));
t(subst => again(sub { my $c = $s; $c =~ s/(a)/uc $1/ge }));
PERL

same_as_perl('regex', 'a regex that runs away is left by alarm + die', $timeout . <<'PERL');
t(match => sub { my $s = "a" x 45; my $m = $s =~ /^(a|aa)+\1[bc]/ });
PERL

same_as_perl('waits', 'every wait is left at once by a handler\'s die', $timeout . <<'PERL');
sub w { my ($n, $c) = @_; my $k = fork; if (!$k) { select undef, undef, undef, 4; kill KILL => $$ } t($n, sub { $c->($k) }); kill KILL => $k; waitpid $k, 0 }
pipe(my $r, my $w); my $b;
w(readline => sub { my $l = <$r> }); w(read => sub { read $r, $b, 5 }); w(sysread => sub { sysread $r, $b, 5 }); w(getc => sub { getc $r }); w(eof => sub { eof $r });
w(waitpid => sub { waitpid $_[0], 0 }); w(wait => sub { wait }); w(select => sub { select undef, undef, undef, 4 }); w(sleep => sub { sleep 4 });
t(system => sub { system "sleep 4" }); t(qx => sub { my $o = `sleep 4` });
t(fifo => sub { my $f = "$0.$$.fifo"; system("mkfifo", $f) and die "mkfifo\n"; open my $h, "<", $f });
PERL

same_as_perl('restart', 'waitpid and readline go on after a handler that returns; sleep and select end', <<'PERL');
my $h = 0; $SIG{ALRM} = sub { $h++ }; my $k = fork; if (!$k) { select undef, undef, undef, 2; exit 5 }
alarm 1; my $r = waitpid $k, 0; print "h=$h ", ($r == $k ? "reaped" : "r=$r"), " st=$?\n";
pipe(my $rr, my $ww); $k = fork; if (!$k) { select undef, undef, undef, 2; syswrite $ww, "hello\n"; exit 0 }
alarm 1; my $l = <$rr>; print "h=$h l=$l"; waitpid $k, 0;
my $t = time; alarm 1; sleep 5; print "sleep ", (time - $t < 4 ? "early" : "full"), " h=$h\n";
alarm 1; my $n = select undef, undef, undef, 5; print "select $n ", $! + 0, " h=$h\n";
PERL

same_as_perl('eval-end', 'a signal that waits at the end of an eval is caught by that eval', $long . <<'PERL');
$SIG{USR1} = sub { die "late\n" }; my $k = bg("USR1"); my $r = eval { @o = sort @big; 1 }; print "r=", $r ? 1 : 0, " err=", $@ || "none\n"; waitpid $k, 0;
PERL

# #7901 (s555b): an unknown signal NAME dies and sends nothing (it was
# SIGTERM), and so does a target that is no number (it was 0 = the caller's own
# process group: asked here with signal 0 only).  Every real signal of this row
# goes to a child it forked, in a process group of its own.
same_as_perl('kill-names', 'kill: the signal is perl\'s name or number, a bad one or a bad target dies; - = the group; kill @list (#7901 #5812)', <<'PERL');
sub child { my $p = fork; if (!$p) { setpgrp 0, 0; sleep 20; require POSIX; POSIX::_exit(0) } setpgrp $p, $p; $p }
for my $sig ('NOSIG', '-NOSIG', 'term', 'SIG', "TERM\n", '', '-', 'SIGZERO', '-TERM', '-SIGKILL', "-9", -15, "15") {
  my $p = child(); my $r = eval { kill $sig, $p }; (my $e = $@) =~ s/ at .*//s;
  kill 9, $p if !$r || $sig =~ /^(?:SIGZERO|-?)$/; waitpid $p, 0; my $st = $? & 127; (my $n = $sig) =~ s/\n/N/;
  print "$n: ", $e || "[$r]", " ", $st, "\n";
}
for my $t (undef, "abc", "", [1]) { my $r = eval { kill 0, $t }; print defined $r ? "[$r]" : $@ =~ s/ at .*//sr, "\n" }
my @l = ('TERM', child(), child()); print kill(@l), "\n"; for my $p (@l[1, 2]) { waitpid $p, 0; print $? & 127, "\n" }
my @e; print kill(@e), kill('TERM'), "\n"; print eval { kill 'NOSIG'; 1 } ? "lives" : "dies", "\n";
PERL

done_testing();
