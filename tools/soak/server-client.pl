#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# server-client.pl -- the feeder of server.pl (the soak corpus, task #2945):
# waits for $SOAK_DIR/port, then sends request I (a function of I alone; every
# odd one is the USER route, with a user nobody was before) on a
# fresh connection, --rate requests a second: connect, one request line, read
# the one-line reply, close.  A failed request is retried with the same I
# after 0.1 s, so the server sees the same sequence whatever the timing.
# Started by tools/soak.pl, always under real perl; it runs until it is
# killed.  Counts go to its log every minute.
use strict;
use warnings;
use IO::Socket::INET;
use Time::HiRes qw(time sleep);
use Getopt::Long;

my %o = (rate => 100);
GetOptions(\%o, 'rate=i') or die "usage: server-client.pl [--rate N]\n";
my $dir = $ENV{SOAK_DIR} // die "server-client: SOAK_DIR is not set\n";
$| = 1;

my $port;
for (1 .. 12000) {                         # a first run compiles for a while: wait up to 20 minutes
    if (open my $fh, '<', "$dir/port") { $port = <$fh>; close $fh; last if defined $port && $port =~ /^\d+$/ }
    sleep 0.1;
}
chomp $port if defined $port;
die "server-client: no port file in $dir\n" if !$port;

my @paths  = qw(index search cart item user login logout feed);
my @agents = qw(curl wget lynx perl mojo);
my ($i, $fail, $t0, $mark) = (0, 0, time, time);
while (1) {
    my $req = sprintf "%s /%s/%d %s/%d\n", ($i % 9 ? 'GET' : 'POST'), $paths[($i * 5) % 8],
        ($i * 7919) % 100000, $agents[$i % 5], $i % 3 + 1;
    $req = sprintf "GET /u%d/%s?user=u%d&n=%d&flag&q=%s %s/%d\n", ($i % 7 ? $i : 0), $paths[$i % 8], $i,
        $i % 10, 'word+' x ($i % 5), $agents[$i % 5], $i % 3 + 1 if $i % 2;
    my $s = IO::Socket::INET->new(PeerAddr => '127.0.0.1', PeerPort => $port, Proto => 'tcp', Timeout => 5);
    my $reply;
    if ($s) {
        print $s $req;
        my $rin = '';
        vec($rin, fileno($s), 1) = 1;
        $reply = <$s> if select(my $rout = $rin, undef, undef, 5);
        close $s;
    }
    if (defined $reply && $reply =~ /^(?:200|400) /) { $i++ }
    else { $fail++; sleep 0.1 }
    if (time - $mark >= 60) { printf "client: t=%.0f sent=%d failed=%d\n", time - $t0, $i, $fail; $mark = time }
    my $ahead = $t0 + $i / $o{rate} - time;
    sleep $ahead if $ahead > 0;
}
