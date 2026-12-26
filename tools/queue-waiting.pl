#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# queue-waiting.pl -- HOW LONG THE LEGS OF THE HEAVY QUEUE WAITED, how long they
# ran, and what the exclusive legs cost the others (#8454, batch s556t;
# docs/method-review-s556.md section 11).  Read only.
#
#   tools/queue-waiting.pl --queue FILE --logs DIR [--logs DIR ...]
#        [--from sNNN] [--to sNNN]    the sessions to print (default: all)
#        [--legs]                     one row per leg LABEL, not per batch
#        [--save-marks FILE]          keep the START / END lines found under --logs
#        [--marks FILE]               read those again instead of the logs
#
# WHICH SOURCE GIVES WHICH TIME (heavy.sh writes all of them):
#   ticket  the queue file: `LABEL KIND waiting since HH:MM:SS [(exclusive) ...]: CMD`.
#           It has no DATE: the day is counted from the falls of the clock and
#           corrected by the first START of that label (whose line has the date).
#   slot    the leg's own log: `=== heavy.sh LABEL KIND START slot N DATE TIME`.
#           For a `bench` leg it includes the wait for a quiet box (up to 5 minutes).
#   end     the leg's own log: `=== heavy.sh LABEL KIND END rc=N DATE TIME`.
# WHAT CANNOT BE RECOVERED: the queue file does not name the log, so a leg whose
# log is gone (or lies outside --logs), that was killed while it waited, or that
# gave up has a ticket and NO slot: it is counted as `no slot time` and is in no
# sum.  A leg killed while it ran has no end: `no end`, its running time is in no
# sum.  A log line and a ticket are joined by label and kind, a START to the
# LATEST free ticket before it: a killed waiter that was queued again keeps its
# lost wait out of the sum, so a waiting sum is a LOWER bound.
#
# A SESSION is a stretch of the queue file: it begins at the first ticket whose
# label carries a higher sNNN than every ticket before it.  A leg belongs to the
# session it was queued in, whatever its label says (s553q ran in s555).
use strict;
use warnings;
use File::Find;
no warnings 'File::Find';   # an unreadable directory of a probe holds no leg's log
use Getopt::Long;
use POSIX qw(mktime strftime);

my $DAY = 86400;
my $MAX_WAIT = 3 * 3600 + 900;   # heavy.sh gives up after three hours; + the bench's quiet wait

my (@logs, $queue, $from, $to, $legs, $save, $marks);
GetOptions('queue=s' => \$queue, 'logs=s' => \@logs, 'from=s' => \$from, 'to=s' => \$to,
           'legs' => \$legs, 'save-marks=s' => \$save, 'marks=s' => \$marks)
  or die "queue-waiting: bad option (read the head of the file)\n";
die "queue-waiting: --queue FILE and --logs DIR (or --marks FILE) are needed\n"
  if !defined $queue || !(@logs || defined $marks);

my @mark = defined $marks ? read_marks($marks) : find_marks(@logs);
write_marks($save, @mark) if defined $save;
my @run    = pair_ends(@mark);
my @ticket = read_queue($queue);
set_days(\@ticket, \@run);
my $orphans = join_slots(\@ticket, \@run);
set_sessions(@ticket);
@ticket = grep { in_range($_->{session}) } @ticket;
report(@ticket);
exit 0;

# ---- the sources --------------------------------------------------------

sub epoch {
  my ($date, $time) = @_;
  my ($y, $m, $d) = split /-/, $date;
  my ($H, $M, $S) = split /:/, $time;
  return mktime($S, $M, $H, $d, $m - 1, $y - 1900, 0, 0, -1);
}

# Every START / END line under the directories, each once (a log is often copied).
sub find_marks {
  my (@dirs) = @_;
  my %seen;
  my $want = sub {
    if (-d $_) {
      # a tree extraction or a cache inside a scratch directory holds no leg's log
      $File::Find::prune = 1 if -e "$_/pl2cl" || /^(?:\.git|core|modules|ext)\z/;
      return;
    }
    return if !/\.(?:log|out|txt)\z/ || !-f _ || -s _ > 200_000_000;
    open my $fh, '<:raw', $_ or return;
    while (my $l = <$fh>) {
      next if substr($l, 0, 13) ne '=== heavy.sh ';
      $seen{"$1\n"} = 1
        if $l =~ /^(=== heavy\.sh \S+ (?:leg|bench) (?:START slot \S+|END rc=\d+) \d{4}-\d\d-\d\d \d\d:\d\d:\d\d)/;
    }
    close $fh;
  };
  find({ wanted => $want, no_chdir => 0 }, $_) for grep { -d } @dirs;
  return map { parse_mark($_) } sort keys %seen;
}

sub parse_mark {
  my ($l) = @_;
  $l =~ /^=== heavy\.sh (\S+) (leg|bench) (START|END) (?:slot |rc=)(\S+) (\S+) (\S+)$/
    or die "queue-waiting: not a START / END line: $l";
  return { label => $1, kind => $2, what => $3, arg => $4, at => epoch($5, $6), line => $l };
}

sub read_marks {
  my ($file) = @_;
  open my $fh, '<:raw', $file or die "queue-waiting: $file: $!\n";
  return map { parse_mark($_) } <$fh>;
}

sub write_marks {
  my ($file, @m) = @_;
  open my $fh, '>:raw', $file or die "queue-waiting: $file: $!\n";
  print {$fh} $_->{line} for @m;
  close $fh or die "queue-waiting: $file: $!\n";
  return;
}

# START lines with their ENDs.  Two legs of one label at once: the first END goes
# to the latest START, which leaves the SUM of the running times right.
sub pair_ends {
  my (@m) = @_;
  my (@runs, %open);
  for my $m (sort { $a->{at} <=> $b->{at} || $b->{what} cmp $a->{what} } @m) {
    my $k = "$m->{label} $m->{kind}";
    if ($m->{what} eq 'START') {
      my $r = { label => $m->{label}, kind => $m->{kind}, start => $m->{at},
                excl => ($m->{arg} =~ /\+/ ? 1 : 0) };
      push @runs, $r;
      push @{ $open{$k} }, $r;
    } elsif (my $r = pop @{ $open{$k} || [] }) {
      $r->{end} = $m->{at};
    }
  }
  return @runs;
}

sub read_queue {
  my ($file) = @_;
  my @t;
  open my $fh, '<:raw', $file or die "queue-waiting: $file: $!\n";
  while (my $l = <$fh>) {
    next if $l !~ /^(\S+) (leg|bench) waiting since (\d\d):(\d\d):(\d\d)( \(exclusive\))?/;
    push @t, { label => $1, kind => $2, clock => $3 * 3600 + $4 * 60 + $5, excl => ($6 ? 1 : 0) };
  }
  close $fh;
  return @t;
}

# The day of every ticket.  The clock falls at midnight (a fall of under a minute
# is two writers in the wrong order).  A day the queue stood still for is found by the
# label's START lines: when none lies behind the ticket on the counted day but one does on a
# later day, the count moves there.
sub set_days {
  my ($t, $r) = @_;
  my %start;
  push @{ $start{"$_->{label} $_->{kind}"} }, $_->{start} for @$r;
  my $follows = sub {
    my ($x, $at) = @_;
    return grep { $_ >= $at - 1 && $_ <= $at + $MAX_WAIT } @{ $start{"$x->{label} $x->{kind}"} || [] };
  };
  my ($day, $last);
  for my $x (@$t) {
    if (!defined $day) {
      # tickets before the first one a log dates cannot be dated: they get no time
      my ($s) = sort { $a <=> $b } @{ $start{"$x->{label} $x->{kind}"} || [] };
      next if !defined $s;
      my $d = midnight($s);
      $d -= $DAY if $d + $x->{clock} > $s + 1;
      $day = $d;
    } else {
      $day = midnight($day + $DAY * 1.5) if $x->{clock} < $last - 60;
      if (!$follows->($x, $day + $x->{clock})) {
        my @later = grep { $_ > $day + $x->{clock} } @{ $start{"$x->{label} $x->{kind}"} || [] };
        for my $s (sort { $a <=> $b } @later) {
          my $d = midnight($s);
          $d = midnight($d - $DAY / 2) if $d + $x->{clock} > $s + 1;
          if ($s - $d - $x->{clock} <= $MAX_WAIT) { $day = $d; last }
        }
      }
    }
    $last = $x->{clock};
    $x->{at} = $day + $x->{clock};
  }
  return;
}

sub midnight { my @l = localtime $_[0]; return mktime(0, 0, 0, @l[3, 4, 5], 0, 0, -1) }

# Each START to the latest ticket of its label before it that has none yet.
sub join_slots {
  my ($t, $r) = @_;
  my %free;
  push @{ $free{"$_->{label} $_->{kind} $_->{excl}"} }, $_ for grep { defined $_->{at} } @$t;
  my $orphan = 0;
  for my $x (sort { $a->{start} <=> $b->{start} } @$r) {
    my $q = $free{"$x->{label} $x->{kind} $x->{excl}"} || [];
    my ($i) = grep { my $w = $x->{start} - $q->[$_]{at}; $w >= -1 && $w <= $MAX_WAIT } reverse 0 .. $#$q;
    if (!defined $i) { $orphan++; next }
    my $k = splice @$q, $i, 1;
    @$k{qw(start end)} = @$x{qw(start end)};
    $k->{start} = $k->{at} if $k->{start} < $k->{at};
  }
  return $orphan;
}

sub set_sessions {
  my (@t) = @_;
  my $top = 0;
  for my $x (@t) {
    $top = $1 if $x->{label} =~ /^s(\d{3})(?!\d)/ && $1 > $top;
    $x->{session} = $top;
  }
  return;
}

sub in_range {
  my ($s) = @_;
  my ($lo, $hi) = map { defined $_ && /(\d+)/ ? $1 : undef } $from, $to;
  return !(defined $lo && $s < $lo) && !(defined $hi && $s > $hi);
}

# ---- the sums -----------------------------------------------------------

sub overlap {
  my ($a0, $a1, $b0, $b1) = @_;
  my $lo = $a0 > $b0 ? $a0 : $b0;
  my $hi = $a1 < $b1 ? $a1 : $b1;
  return $hi > $lo ? $hi - $lo : 0;
}

# Stretches merged where they overlap: two exclusive legs in line are one closed door.
sub merged {
  my @out;
  for my $s (sort { $a->[0] <=> $b->[0] } @_) {
    if (@out && $s->[0] <= $out[-1][1]) { $out[-1][1] = $s->[1] if $s->[1] > $out[-1][1] }
    else { push @out, [@$s] }
  }
  return @out;
}

sub sum { my $n = 0; $n += $_ for @_; return $n }
sub inside { my ($x, $y, @s) = @_; return sum(map { overlap($x, $y, @$_) } @s) }

sub hm { my ($s) = @_; my $m = int($s / 60 + 0.5); return sprintf '%d:%02d', int($m / 60), $m % 60 }
sub mins { return sprintf '%.0f', $_[0] / 60 }
sub median { my @s = sort { $a <=> $b } @_; return @s ? $s[ int($#s / 2) ] : 0 }

sub report {
  my (@t) = @_;
  my @timed = grep { defined $_->{start} } @t;
  my @excl  = grep { $_->{excl} } @timed;
  my @wait  = merged(map { [ $_->{at}, $_->{start} ] } @excl);
  my @ran   = merged(map { [ $_->{start}, $_->{end} ] } grep { defined $_->{end} } @excl);
  my @both  = merged(@wait, @ran);
  my %by;
  push @{ $by{ $_->{session} } }, $_ for @t;
  my @sessions = sort { $a <=> $b } keys %by;

  print "TABLE 1: the sessions (h:mm)\n";
  print "| session | legs queued | no slot time | no end | bounded: legs, waited, median / longest min, ran | exclusive: legs, waited, ran |\n|---|---|---|---|---|---|\n";
  for my $s (@sessions, @sessions > 1 ? 'all' : ()) {
    my @l = $s eq 'all' ? @t : @{ $by{$s} };
    my @k = grep { defined $_->{start} } @l;
    my @b = grep { !$_->{excl} } @k;
    my @x = grep { $_->{excl} } @k;
    printf "| %s | %d | %d | %d | %d, %s, %s / %s, %s | %d, %s, %s |\n", $s eq 'all' ? $s : "s$s", scalar @l, @l - @k,
      scalar(grep { !defined $_->{end} } @k), scalar @b, hm(waited(@b)),
      mins(median(map { $_->{start} - $_->{at} } @b)), mins((sort { $b <=> $a } 0, map { $_->{start} - $_->{at} } @b)[0]),
      hm(running(@b)), scalar @x, hm(waited(@x)), hm(running(@x));
  }

  print "\nTABLE 2: where the bounded legs' waiting was spent (h:mm)\n";
  print "| session | waited | while an exclusive leg WAITED | while one RAN | neither: the slots were full | door shut by a waiter | door shut by a runner |\n|---|---|---|---|---|---|---|\n";
  for my $s (@sessions, @sessions > 1 ? 'all' : ()) {
    my @b = grep { !$_->{excl} && ($s eq 'all' || $_->{session} == $s) } @timed;
    my @x = grep { $s eq 'all' || $_->{session} == $s } @excl;
    my ($run, $any) = map { my $w = $_; sum(map { inside($_->{at}, $_->{start}, @$w) } @b) } \@ran, \@both;
    my $door_r = sum(map { $_->[1] - $_->[0] } merged(map { [ $_->{start}, $_->{end} ] } grep { defined $_->{end} } @x));
    my $door_b = sum(map { $_->[1] - $_->[0] } merged(map { ([ $_->{at}, $_->{start} ], defined $_->{end} ? [ $_->{start}, $_->{end} ] : ()) } @x));
    printf "| %s | %s | %s | %s | %s | %s | %s |\n", $s eq 'all' ? $s : "s$s", hm(waited(@b)), hm($any - $run), hm($run),
      hm(waited(@b) - $any), hm($door_b - $door_r), hm($door_r);
  }

  print "\nTABLE 3: the exclusive legs (minutes; `held` = the sum over the bounded legs that waited meanwhile)\n";
  print "| queued | leg | kind | waited | bounded legs behind it while it waited, held | ran | behind it while it ran, held |\n|---|---|---|---|---|---|---|\n";
  for my $x (grep { $_->{excl} } @t) {
    my $at = defined $x->{at} ? strftime('%m-%d %H:%M', localtime $x->{at}) : '?';
    if (!defined $x->{start}) {
      # withdrawn, killed, or its log is gone: the door was shut at most until the next bounded START
      my ($n) = defined $x->{at} ? sort { $a <=> $b } map { $_->{start} } grep { !$_->{excl} && $_->{start} > $x->{at} } @timed : ();
      printf "| %s | %s | %s | no slot time; the next bounded leg began %s min later | | | |\n", $at, $x->{label}, $x->{kind}, defined $n ? mins($n - $x->{at}) : '?';
      next;
    }
    my @w = behind($x->{at}, $x->{start}, @timed);
    my @r = defined $x->{end} ? behind($x->{start}, $x->{end}, @timed) : ();
    printf "| %s | %s | %s | %s | %d, %s | %s | %s |\n", $at, $x->{label}, $x->{kind}, mins($x->{start} - $x->{at}),
      scalar @w, mins(sum(@w)), defined $x->{end} ? (mins($x->{end} - $x->{start}), scalar(@r) . ', ' . mins(sum(@r))) : ('no end', '');
  }

  print "\nTABLE 4: per session and ", $legs ? 'leg label' : 'batch (the label up to its first dash)', " (h:mm), the longest waiting first\n";
  print "| session | label | legs | no slot time | waited | ran |\n|---|---|---|---|---|---|\n";
  for my $s (@sessions) {
    my %g;
    push @{ $g{ $legs ? $_->{label} : batch($_->{label}) } }, $_ for @{ $by{$s} };
    for my $n (sort { waited(@{ $g{$b} }) <=> waited(@{ $g{$a} }) || $a cmp $b } keys %g) {
      my @l = @{ $g{$n} };
      printf "| s%s | %s | %d | %d | %s | %s |\n", $s, $n, scalar @l, scalar(grep { !defined $_->{start} } @l), hm(waited(@l)), hm(running(@l));
    }
  }
  print "\nSTART lines without a ticket in the queue file: $orphans\n";
  return;
}

sub batch { my ($l) = @_; return $l =~ /^(s\d{3}[a-z]+\d*)/ ? $1 : $l =~ /^([a-z]+)/ ? $1 : $l }
sub waited { return sum(map { $_->{start} - $_->{at} } grep { defined $_->{start} } @_) }
sub running { return sum(map { $_->{end} - $_->{start} } grep { defined $_->{end} } @_) }
sub behind {
  my ($x, $y, @l) = @_;
  return grep { $_ > 0 } map { overlap($x, $y, $_->{at}, $_->{start}) } grep { !$_->{excl} } @l;
}
