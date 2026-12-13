#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# logproc-feed.pl -- the feeder of logproc.pl (the soak corpus, task #2945):
# writes $SOAK_DIR/app.log, a deterministic web-server log (line I is a
# function of I alone), --rate lines a second; every --rotate lines it closes
# the file, renames it to app.log.<n> (n = 1, 2, ...) and starts a new one --
# and waits while more than three rotated files are still there (logproc.pl
# deletes each one it has finished), so a slow reader slows the writer and no
# line is lost.  Started by tools/soak.pl, always under real perl; it runs
# until it is killed.
use strict;
use warnings;
use Time::HiRes qw(time sleep);
use Getopt::Long;

my %o = (rate => 2000, rotate => 50000);
GetOptions(\%o, 'rate=i', 'rotate=i') or die "usage: logproc-feed.pl [--rate N] [--rotate N]\n";
my $dir = $ENV{SOAK_DIR} // die "logproc-feed: SOAK_DIR is not set\n";
chdir $dir or die "logproc-feed: $dir: $!\n";

my @sections = qw(news shop blog help about docs api media forum search login cart);
my @status   = (200, 200, 200, 200, 200, 301, 304, 404, 200, 500);
my @workers  = qw(web db cache queue);
my @errs     = ('timeout talking to db%d', 'connection reset by cache%d', 'queue full on shard%d');

sub line {
    my ($i) = @_;
    my $sec = int($i / 40) % 86400;
    my $ts  = sprintf '%02d:%02d:%02d', int($sec / 3600), int($sec / 60) % 60, $sec % 60;
    if ($i % 10 == 9) {
        my $err = sprintf $errs[$i % 3], ($i * 7) % 5;
        return sprintf "2026-12-13T%sZ ERROR [%s-%d] %s after %dms\n",
            $ts, $workers[($i * 3) % 4], ($i * 11) % 8, $err, 100 + ($i * 37) % 4900;
    }
    return sprintf qq{10.0.%d.%d - u%d [13/Dec/2026:%s +0000] "%s /p/%s/%d.html HTTP/1.1" %d %d req=%d t=%dms\n},
        $i % 251, ($i * 7) % 13, ($i * 31) % 997, $ts, ($i % 7 ? 'GET' : 'POST'),
        $sections[($i * 13) % 12], $i % 113, $status[($i * 17) % 10], ($i * 7919) % 50000,
        $i, ($i * 104729) % 2000;
}

my ($i, $seg) = (0, 0);
open my $out, '>>', 'app.log' or die "logproc-feed: app.log: $!\n";
my $t0 = time;
my $chunk = $o{rate} >= 20 ? int($o{rate} / 20) : 1;      # a write every 50 ms
while (1) {
    for (1 .. $chunk) {
        print $out line($i++);
        next if $i % $o{rotate};
        close $out or die "logproc-feed: close: $!\n";
        $seg++;
        rename 'app.log', "app.log.$seg" or die "logproc-feed: rename: $!\n";
        open $out, '>>', 'app.log' or die "logproc-feed: app.log: $!\n";
        while (1) {
            opendir my $dh, '.' or die "logproc-feed: $dir: $!\n";
            my $pending = grep { /^app\.log\.\d+$/ } readdir $dh;
            closedir $dh;
            last if $pending <= 3;
            sleep 0.05;
        }
    }
    $out->flush;
    my $ahead = $t0 + $i / $o{rate} - time;
    sleep $ahead if $ahead > 0;
}
