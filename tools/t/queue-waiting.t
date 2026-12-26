#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# queue-waiting.t -- tools/queue-waiting.pl on a queue file and logs written here
# (#8454): the joins, the day that the queue file does not say, the sums.
use strict;
use warnings;
use Test::More tests => 9;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);

my $dir = tempdir(CLEANUP => 1);
mkdir "$dir/logs";
sub spew { my ($p, $t) = @_; open my $h, '>', $p or die "$p: $!"; print $h $t; close $h; return }

# Before midnight a bounded leg; an exclusive one waits 23:55 -> 00:05 and runs 10 minutes; a bounded leg
# behind it waits 23:58 -> 00:16 (7 minutes while it waits, 10 while it runs, 1 neither); a killed ticket.
spew("$dir/queue", join '', map { "$_\n" }
  's900a-gate leg waiting since 23:50:00: gate.sh',
  's900b-bench bench waiting since 23:55:00 (exclusive) [bounded legs running: 1]: bench.sh',
  's900a-sweep leg waiting since 23:58:00: sweep.sh',
  's901c-lost bench waiting since 00:30:00 (exclusive) [bounded legs running: 0]: x.sh',
  's901c-late leg waiting since 00:40:00: y.sh');
my $u = ' 00:00:00 up 1 day,  load average: 1.00';
sub mark { my ($l, $k, $w, $d) = @_; return "=== heavy.sh $l $k $w $d $u\n" }
spew("$dir/logs/a.log", mark('s900a-gate', 'leg', 'START slot 1', '2026-01-01 23:50:00') . "the leg's own text\n"
  . mark('s900a-gate', 'leg', 'END rc=0', '2026-01-02 00:04:00'));
spew("$dir/logs/copy.log", mark('s900a-gate', 'leg', 'START slot 1', '2026-01-01 23:50:00'));
spew("$dir/logs/b.log", mark('s900b-bench', 'bench', 'START slot 1+2+3', '2026-01-02 00:05:00')
  . mark('s900b-bench', 'bench', 'END rc=0', '2026-01-02 00:15:00'));
spew("$dir/logs/c.log", mark('s900a-sweep', 'leg', 'START slot 1', '2026-01-02 00:16:00'));
spew("$dir/logs/d.log", mark('s901c-late', 'leg', 'START slot 1', '2026-01-02 00:42:00')
  . mark('s901c-late', 'leg', 'END rc=0', '2026-01-02 00:44:00'));

my @tool = ($^X, "$RealBin/../queue-waiting.pl", '--queue', "$dir/queue");
my $out = run(@tool, '--logs', "$dir/logs", '--save-marks', "$dir/marks");
like($out, qr/^\| s900 \| 3 \| 0 \| 1 \| 2, 0:18, 0 \/ 18, 0:14 \| 1, 0:10, 0:10 \|$/m, 'a session: legs, no end, waited, ran (a copied log counts once)');
like($out, qr/^\| s901 \| 2 \| 1 \| 0 \| 1, 0:02,/m, 'a higher sNNN begins a session; a ticket without a START is counted, not summed');
like($out, qr/^\| s900 \| 0:18 \| 0:07 \| 0:10 \| 0:01 \| 0:10 \| 0:10 \|$/m, 'the waiting split: an exclusive leg waited, ran, neither');
like($out, qr/^\| 01-01 23:55 \| s900b-bench \| bench \| 10 \| 1, 7 \| 10 \| 1, 10 \|$/m, 'an exclusive leg, over midnight');
like($out, qr/^\| 01-02 00:30 \| s901c-lost \| bench \| no slot time; the next bounded leg began 12 min later/m, 'a withdrawn exclusive ticket');
like($out, qr/^\| s900 \| s900a \| 2 \| 0 \| 0:18 \| 0:14 \|$/m, 'a batch');
is(run(@tool, '--marks', "$dir/marks"), $out, 'the saved marks give the same report');
unlike(run(@tool, '--marks', "$dir/marks", '--from', 's901'), qr/s900/, '--from');
isnt(system("$^X $RealBin/../queue-waiting.pl > $dir/none 2>&1"), 0, 'no queue file: an error');

sub run { my (@c) = @_; open my $p, '-|', @c or die "$c[0]: $!"; local $/; my $t = <$p>; close $p; return $t }
