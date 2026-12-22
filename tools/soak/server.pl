#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# server.pl -- the soak corpus's server (task #2945, s551b; docs/soak-test.md):
# the server shape on loopback.  Accept a connection, read one request line,
# match it with a regex, update hashes keyed on the captures, write a
# `sprintf` reply -- and drop the connection: in the default mode `scope` the
# accepted socket is a lexical of the loop body that is NOT closed, so it is
# released when it leaves its block (perl closes it there); `--mode close`
# closes it explicitly first.  Descriptors are the point.  `--accept builtin`
# takes the connection with the builtin `accept(NEW, SERVER)` (perlipc's
# spelling) instead of the IO::Socket method `$srv->accept`.
#
# Every other request is the USER route (s553a, #6786 #6791), whose work leaves
# something behind on every request unless the runtime lets it go: a query
# string on a fresh lexical read by a `\G.../gc` lexer (pos() stays set), a
# pattern built from the request (a new one per user), and an `each` over a
# fresh hash left at its match.  Its tables do not grow with the users.
#
# Its world: $SOAK_DIR (tools/soak.pl makes it): the server binds 127.0.0.1 on
# a free port and writes the port number to $SOAK_DIR/port, where the feeder
# (server-client.pl, under real perl) reads it and sends requests at a steady
# rate.  It stops after --requests N requests, or at SIGTERM.  SIGHUP reports
# the table sizes.  Progress: `SOAK <requests>` on STDERR (see tools/soak.pl);
# the last line on STDOUT is `RESULT ...`, the same under perl and PCL for the
# same --requests.
#
# soak-feeder: server-client.pl
use strict;
use warnings;
use IO::Socket::INET;
use Getopt::Long;

my %opt = (requests => 0, mode => 'scope', accept => 'method');
GetOptions(\%opt, 'requests=i', 'mode=s', 'accept=s')
    or die "usage: server.pl [--requests N] [--mode scope|close] [--accept method|builtin]\n";
$opt{mode} =~ /^(?:scope|close)$/ or die "server: --mode is scope or close, not $opt{mode}\n";
$opt{accept} =~ /^(?:method|builtin)$/ or die "server: --accept is method or builtin, not $opt{accept}\n";
my $dir = $ENV{SOAK_DIR} // die "server: SOAK_DIR is not set\n";

my ($stop, $hup, $n) = (0, 0, 0);
$SIG{TERM} = sub { $stop = 1; print STDERR "SOAK-SIG TERM $n\n" };
$SIG{HUP}  = sub { $hup  = 1; print STDERR "SOAK-SIG HUP $n\n" };

my $srv = IO::Socket::INET->new(LocalAddr => '127.0.0.1', LocalPort => 0, Proto => 'tcp',
                                Listen => 64, ReuseAddr => 1)
    or die "server: cannot listen: $!\n";
open my $pf, '>', "$dir/port.tmp" or die "server: $dir/port.tmp: $!\n";
print $pf $srv->sockport, "\n";
close $pf;
rename "$dir/port.tmp", "$dir/port" or die "server: rename: $!\n";

# The fields of a query string: a tokenizer, as perlop's \G section writes it.
sub parse_query {
    my $q = shift;
    my %f;
    while (1) {
        if    ($q =~ /\G&+/gc)            { next }
        elsif ($q =~ /\G(\w+)=([^&]*)/gc) { $f{$1} = $2 }
        elsif ($q =~ /\G(\w+)/gc)         { $f{$1} = '' }
        else                              { last }
    }
    return \%f;
}

# The value of one header, looked for with an `each` that stops at it.
sub header {
    my ($hdr, $name) = @_;
    while (my ($k, $v) = each %$hdr) { return $v if lc $k eq $name }
    return undef;
}

my %users = (own => 0, other => 0, sum => 0, hosts => 0);
# One request of the user route: "GET /u17/cart?user=u17&n=3&flag agent/2".
sub user_request {
    my ($path, $query, $agent, $ver) = @_;
    my $f    = parse_query($query);
    my $user = $f->{user} // '';
    my $route = $path =~ m{^/\Q$user\E/} ? 'own' : 'other';
    $users{$route}++;
    $users{sum} += $f->{n} // 0;
    my %hdr = (Host => "h$ver", Agent => $agent, Accept => '*/*', Length => length $query);
    $users{hosts}++ if defined header(\%hdr, 'host');
    return sprintf "200 %s fields %d\n", $route, scalar(keys %$f);
}

my (%hits, %bytes, %agents, %methods);
my ($bad, $refused, $last) = (0, 0, time);
while (!$stop) {
    my $c;
    my $ok = $opt{accept} eq 'builtin' ? accept($c, $srv) : ($c = $srv->accept);
    if (!$ok) {
        next if $!{EINTR};                # a signal: the loop condition decides
        $refused++;
        print STDERR "server: accept failed: $!\n" if $refused <= 5;
        die "server: accept keeps failing: $!\n" if $refused >= 1000;
        select undef, undef, undef, 0.01;
        next;
    }
    my $req = <$c>;
    my $reply;
    if (defined $req && $req =~ m{^(GET|POST) /(\w+)/(\d+) (\w+)/(\d+)\r?\n\z}) {
        my ($method, $path, $size, $agent, $ver) = ($1, $2, $3, $4, $5);
        $methods{$method}++;
        $hits{$path}++;
        $bytes{$path} += $size;
        $agents{"$agent/$ver"}++;
        $reply = sprintf "200 %s hit %d bytes %d\n", $path, $hits{$path}, $bytes{$path};
    }
    elsif (defined $req && $req =~ m{^(GET|POST) (/\w+/\w+)\?(\S*) (\w+)/(\d+)\r?\n\z}) {
        my ($method, $path, $query, $agent, $ver) = ($1, $2, $3, $4, $5);
        $methods{$method}++;
        $reply = user_request($path, $query, $agent, $ver);
    }
    else {
        $bad++;
        $reply = "400 bad request\n";
    }
    print $c $reply;
    close $c if $opt{mode} eq 'close';
    $n++;
    if ($n == 1 || time != $last) { print STDERR "SOAK $n\n"; $last = time }
    last if $opt{requests} && $n >= $opt{requests};
    if ($hup) { $hup = 0; printf STDERR "SOAK-INFO hup: paths=%d agents=%d\n", scalar(keys %hits), scalar(keys %agents) }
}

close $srv;
print STDERR "SOAK $n\n";
unlink "$dir/port";
print STDERR "SOAK-INFO tables: paths=", scalar(keys %hits), " agents=", scalar(keys %agents),
    " refused=$refused\n";
printf "RESULT requests=%d bad=%d users=%s methods=%s hits=%s bytes=%s agents=%s\n", $n, $bad,
    join(',', map { "$_:$users{$_}" } sort keys %users),
    join(',', map { "$_:$methods{$_}" } sort keys %methods),
    join(',', map { "$_:$hits{$_}" } sort keys %hits),
    join(',', map { "$_:$bytes{$_}" } sort keys %bytes),
    join(',', map { "$_:$agents{$_}" } sort keys %agents);
