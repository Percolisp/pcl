#!/bin/bash
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# probe.sh CMD [ARG...]   (s513, after the 00:21 OOM: a probe's runaway memory kills ONLY the probe)
# Runs CMD in its own systemd scope capped at 2 GB RAM / 256 MB swap, with a 120 s wall-clock limit.
# A probe that recurses without bound under real perl (perl has NO recursion limit) reached 7.9 GB in
# the terminal's scope and the kernel's OOM killer took the whole scope -- the reviewing session with it.
# EVERY direct `perl`, `./pcl`, `./runpcl`, `./pl2cl` run that is not a registered runner goes through this.
#
#   PROBE_TAIL=N probe.sh CMD [ARG...]    prints only the last N lines of each stream, when CMD has ended
#
# s557t (#8900): A PROBE NEVER HANGS ITS CALLER.  `probe.sh CMD | tail` used to wait for every process that had
# inherited the pipe: a grandchild that outlived CMD held it open for ever (an agent was silent for four hours).
# Now no process of the probe gets the caller's pipe: a RELAY (the perl below, outside the scope) gives them a pipe of
# its own and copies it to the caller's as it comes.  When CMD has ended the probe ends with CMD's status; if a survivor
# still holds the relay's pipe, a copy of the relay goes on reading it until the survivor closes it or 127 s after the
# start, when it stops the scope and closes the caller's pipe.  A relay and not a file: a file would show a caller nothing until the
# end, would not stop `probe.sh yes | head -1`, and would fill the disk.
# Where neither stream is a pipe (a file, a terminal, /dev/null) nothing can hang and the command is run as ever.
set -u
if [ $# -lt 1 ]; then echo "usage: [PROBE_TAIL=N] probe.sh CMD [ARG...]" >&2; exit 64; fi
tail="${PROBE_TAIL:-}"; unset PROBE_TAIL
case "$tail" in *[!0-9]*) echo "probe.sh: PROBE_TAIL is a number of lines, not '$tail'" >&2; exit 64;; esac
unit="probe-$$-$(date +%s%N)"
fence=(systemd-run --user --scope -q --unit="$unit" -p MemoryMax=2G -p MemorySwapMax=256M timeout -k 5 120)
piped() { [ -p "/dev/fd/$1" ] || [ -S "/dev/fd/$1" ]; }
if [ -z "$tail" ] && ! piped 1 && ! piped 2; then exec "${fence[@]}" "$@"; fi

# The caller's perl variables are CMD's, not the relay's: taken out here, put back before CMD starts.
perl=/usr/bin/perl; [ -x "$perl" ] || perl=perl
saved=(); drop=()
for v in PERL5OPT PERL5LIB PERL5DB PERL_UNICODE PERLIO PERL_BADLANG; do
  if [ -n "${!v+x}" ]; then saved+=("$v=${!v}"); drop+=(-u "$v"); fi
done
read -r -d '' relay <<'EOP'
use strict; use warnings; use POSIX (); use Config;
my ($unit, $tail, $nsaved) = splice @ARGV, 0, 3;
my %saved = map { split /=/, $_, 2 } splice @ARGV, 0, $nsaved;
my $start = time;
my $piped = sub { length $tail || -p $_[0] || -S _ };
my $same  = join(":", (stat STDOUT)[0, 1]) eq join(":", (stat STDERR)[0, 1]);
my @src;    # { in => our end, out => the callers stream, wr => the probes end, fds => [1, 2] }
push @src, { out => \*STDOUT, fds => $same ? [1, 2] : [1] } if $piped->(\*STDOUT);
push @src, { out => \*STDERR, fds => [2] }                 if !$same && $piped->(\*STDERR);
for my $s (@src) { pipe($s->{in}, $s->{wr}) or die "probe.sh: pipe: $!\n"; $s->{buf} = "" }
my $chld = $SIG{CHLD};
$SIG{CHLD} = "DEFAULT";
my $pid = fork // die "probe.sh: fork: $!\n";
if (!$pid) {
  $SIG{CHLD} = "IGNORE" if ($chld // "") eq "IGNORE";
  for my $s (@src) { POSIX::dup2(fileno $s->{wr}, $_) // POSIX::_exit(126) for @{ $s->{fds} } }
  delete @ENV{qw(PERL_BADLANG _)};
  $ENV{$_} = $saved{$_} for sort keys %saved;    # never %ENV = (...): that reorders it
  # a relay that is killed outright takes the probe with it
  { no warnings; exec "setpriv", "--pdeathsig", "TERM", @ARGV }
  POSIX::_exit(127);
}
$0 = "probe.sh relay";
setpgrp(0, 0);    # as timeout(1) does, which used to stand at this process id
close $_->{wr} for @src;
open STDIN, "<", "/dev/null";
$SIG{PIPE} = "IGNORE";
# passed on also where the caller ignores them: timeout(1) catches them all the same
for my $sig (qw(HUP INT QUIT TERM)) {
  $SIG{$sig} = sub { kill $sig, $pid if $pid };
}
sub put {    # false: the caller has closed its end
  my ($fh, $text) = @_;
  my $at = 0;
  while ($at < length $text) {
    my $n = syswrite $fh, $text, length($text) - $at, $at;
    if (defined $n) { $at += $n; next }
    next if $!{EINTR};
    return 0 if !$!{EAGAIN};
    my $w = ""; vec($w, fileno $fh, 1) = 1; select undef, $w, undef, 1;
  }
  return 1;
}
sub cut {    # the last TAIL lines
  my ($s) = @_;
  my $p = length $s->{buf};
  $p-- if $p && substr($s->{buf}, -1) eq "\n";
  for (1 .. $tail) { $p = $p > 0 ? rindex($s->{buf}, "\n", $p - 1) : -1; last if $p < 0 }
  $s->{buf} = $tail ? substr($s->{buf}, $p + 1) : "";
  substr($s->{buf}, 0, -16_000_000) = "" if length $s->{buf} > 16_000_000;
}
sub step {   # copy what is there, waiting at most T s; how many streams had something
  my ($t) = @_;
  my $r = "";
  vec($r, fileno $_->{in}, 1) = 1 for @src;
  my $n = select $r, undef, undef, $t;
  return 0 if $n <= 0;
  for my $s (grep { vec $r, fileno $_->{in}, 1 } @src) {
    my $got = sysread $s->{in}, my $buf, 65536;
    next if !defined $got && $!{EINTR};
    my $open = $got;
    if ($got && length $tail) { $s->{buf} .= $buf; cut($s) if length $s->{buf} > 4_000_000 }
    elsif ($got) { $open = put($s->{out}, $buf) }
    if (!$open) { close $s->{in}; $s->{done} = 1; if (!length $tail) { close $s->{out} } }
  }
  my @still = grep { !$_->{done} } @src;
  if (length $tail) { push @main::ended, grep { $_->{done} } @src }
  @src = @still;
  return $n;
}
our @ended;
sub leave {  # end as the command ended
  my ($st) = @_;
  if (length $tail) { for my $s (sort { fileno $a->{out} <=> fileno $b->{out} } @ended, @src) { cut($s); put($s->{out}, $s->{buf}) } }
  if (my $sig = $st & 127) {
    # no second core dump: prctl(PR_SET_DUMPABLE, 0), as timeout(1) does
    if ((POSIX::uname())[4] eq "x86_64") { my ($op, $v) = (4, 0); syscall 157, $op, $v, 0, 0, 0 }
    my $name = (split " ", $Config{sig_name})[$sig];
    $SIG{$name} = "DEFAULT" if $name !~ /^(?:KILL|STOP)\z/;
    kill $sig, $$;
    sleep 1;
    POSIX::_exit(128 + $sig);
  }
  POSIX::_exit($st >> 8);
}
my $status;
while (@src) {
  step(0.25);
  if (defined $status) {
    next if time - $start < 127;
    system "systemctl", "--user", "-q", "kill", "-s", "KILL", "$unit.scope";    # the limit: no survivor
    for (1 .. 20) { last if !@src || !step(0.1) }
    last;
  }
  next if waitpid($pid, POSIX::WNOHANG()) != $pid;
  $status = $?;
  $pid = 0;
  for (1 .. 20) { last if !@src || !step(0) }    # what the command wrote before it ended
  next if !@src || length $tail;
  my $rest = fork;
  leave($status) if !defined $rest || $rest;     # a survivor holds the pipe: the copy reads on
}
if (!defined $status) {
  1 while waitpid($pid, 0) != $pid && $!{EINTR};
  $status = $?;
}
leave($status);
EOP
exec env ${drop[@]+"${drop[@]}"} PERL_BADLANG=0 "$perl" -e "$relay" -- "$unit" "$tail" "${#saved[@]}" ${saved[@]+"${saved[@]}"} "${fence[@]}" "$@"
