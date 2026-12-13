#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# logproc.pl -- the soak corpus's log processor (task #2945, s551b;
# docs/soak-test.md).  It follows a log file another process writes and
# rotates (tail -F): reads app.log line by line, matches each line against
# several regexes with captures, updates hashes of counters keyed on the
# captures, and every --report-every lines writes a report file (open, print,
# close, rename) and reopens its input at the position it had.  At a rotation
# it drains the old file, deletes it and opens the new one.  The key space is
# BOUNDED (the feeder repeats its users, sections and hosts), so its memory
# should be flat; --unbounded also keeps every line by its request id (a leak
# by design: the memory-pressure reading).
#
# Its world: $SOAK_DIR (tools/soak.pl makes it; the feeder writes app.log
# there).  It stops after --lines N lines, or at SIGTERM.  SIGHUP writes a
# report now and reopens the input.  Progress: `SOAK <lines>` on STDERR (see
# tools/soak.pl); the last line on STDOUT is `RESULT ...`, the same under perl
# and PCL for the same --lines.
#
# soak-feeder: logproc-feed.pl
use strict;
use warnings;
use Getopt::Long;

my %opt = (lines => 0, 'report-every' => 20000, unbounded => 0);
GetOptions(\%opt, 'lines=i', 'report-every=i', 'unbounded')
    or die "usage: logproc.pl [--lines N] [--report-every N] [--unbounded]\n";
my $dir = $ENV{SOAK_DIR} // die "logproc: SOAK_DIR is not set\n";
my $log = "$dir/app.log";

my ($stop, $hup, $n) = (0, 0, 0);
$SIG{TERM} = sub { $stop = 1; print STDERR "SOAK-SIG TERM $n\n" };
$SIG{HUP}  = sub { $hup  = 1; print STDERR "SOAK-SIG HUP $n\n" };

my (%status, %bytes, %hits, %slow, %by_hour, %methods, %hosts, %errors, %kinds, %seen);
my ($other, $reports, $rotations, $reopens) = (0, 0, 0, 0);

my ($in, $inode);
open_next();
my $partial = '';
my $last = time;

sub done { return $opt{lines} && $n >= $opt{lines} }

while (!$stop && !done()) {
    my $line = <$in>;
    if (!defined $line) {
        # EOF: the feeder is behind us, or it rotated the file away
        # (rotated = our file is now app.log.<rotations + 1>: the same inode)
        my @st = stat "$log." . ($rotations + 1);
        if (@st && $st[1] == $inode) {
            # rotated: the old file is complete -- drain it, delete it, open the next one
            while (!done() && defined(my $l = <$in>)) { process($partial . $l); $partial = '' }
            last if done();
            close $in;
            $rotations++;
            unlink "$log.$rotations" or die "logproc: unlink app.log.$rotations: $!\n";
            open_next();
        }
        else {
            select undef, undef, undef, 0.05;
            seek $in, 0, 1;           # clear the EOF (perlfaq5, "tail -f")
        }
        next;
    }
    if ($line !~ /\n\z/) { $partial .= $line; next }   # the writer is mid-line
    process($partial . $line);
    $partial = '';
    if ($hup) { $hup = 0; report() }
}

sub process {
    my ($l) = @_;
    $n++;
    if ($l =~ m{^(\d+)\.(\d+)\.(\d+)\.(\d+) - (\S+) \[(\d+)/(\w+)/(\d+):(\d\d):\d\d:\d\d [-+]\d{4}\] "(GET|POST) /p/(\w+)/(\d+)\.html HTTP/[\d.]+" (\d{3}) (\d+) req=(\d+) t=(\d+)ms$}) {
        my ($user, $hour, $method, $section, $code, $size, $req, $ms) = ($5, $9, $10, $11, $13, $14, $15, $16);
        $hosts{"$1.$2.$3"}++;
        $status{$code}++;
        $bytes{$section} += $size;
        $hits{$user}++;
        $by_hour{$hour}++;
        $methods{$method}++;
        $slow{$section}++ if $ms > 1500;
        $seen{$req} = $l if $opt{unbounded};    # every line kept: grows without bound
    }
    elsif ($l =~ /^\S+ ERROR \[(\w+)-(\d+)\] (.+?) after (\d+)ms$/) {
        my ($worker, $what) = ("$1-$2", $3);
        $errors{$worker}++;
        (my $kind = $what) =~ s/\d+/N/g;
        $kinds{$kind}++;
    }
    else { $other++ }
    report() if $n % $opt{'report-every'} == 0;
    if ($n == 1 || time != $last) { print STDERR "SOAK $n\n"; $last = time }
}

sub summary {
    my @top = (sort { $hits{$b} <=> $hits{$a} || $a cmp $b } keys %hits)[0 .. 2];
    return sprintf 'lines=%d status=%s top=%s sections=%s errors=%s kinds=%d hours=%d hosts=%d other=%d',
        $n, join(',', map { "$_:$status{$_}" } sort keys %status),
        join(',', map { "$_:$hits{$_}" } grep { defined } @top),
        join(',', map { "$_:$bytes{$_}" } sort keys %bytes),
        join(',', map { "$_:$errors{$_}" } sort keys %errors),
        scalar(keys %kinds), scalar(keys %by_hour), scalar(keys %hosts), $other;
}

sub report {
    $reports++;
    my $tmp = "$dir/report.txt.tmp";
    open my $out, '>', $tmp or die "logproc: $tmp: $!\n";
    printf $out "report %d after %d lines\n", $reports, $n;
    print $out "status $_ $status{$_}\n" for sort keys %status;
    printf $out "section %-8s %10d bytes %6d slow\n", $_, $bytes{$_}, $slow{$_} // 0 for sort keys %bytes;
    print $out "method $_ $methods{$_}\n" for sort keys %methods;
    print $out "hour $_ $by_hour{$_}\n" for sort keys %by_hour;
    print $out "error $_ $errors{$_}\n" for sort keys %errors;
    print $out "kind $_ $kinds{$_}\n" for sort keys %kinds;
    my @top = (sort { $hits{$b} <=> $hits{$a} || $a cmp $b } keys %hits)[0 .. 9];
    print $out "user $_ $hits{$_}\n" for grep { defined } @top;
    close $out or die "logproc: close $tmp: $!\n";
    rename $tmp, "$dir/report.txt" or die "logproc: rename: $!\n";
    reopen();
}

# Open the oldest unread file: app.log.<rotations + 1> when the feeder has
# rotated past us (a reader that starts late, or falls behind), else app.log.
# app.log is opened FIRST: a rotation between the two looks makes the older
# name appear, and then the older one is read.
sub open_next {
    for (1 .. 1200) {
        my $older = "$log." . ($rotations + 1);
        if (open $in, '<', $log) {
            if (-e $older) { close $in; open $in, '<', $older or die "logproc: $older: $!\n" }
            $inode = (stat $in)[1];
            return;
        }
        if (open $in, '<', $older) { $inode = (stat $in)[1]; return }
        select undef, undef, undef, 0.05;
    }
    die "logproc: no input file in $dir after 60 seconds\n";
}

# Reopen the input at the position it had.  The file may have been rotated
# away meanwhile: then it is app.log.<rotations + 1>.
sub reopen {
    my $pos = tell $in;
    close $in;
    for my $p ($log, "$dir/app.log." . ($rotations + 1)) {
        open $in, '<', $p or next;
        if ((stat $in)[1] == $inode) { seek $in, $pos, 0; $reopens++; return }
        close $in;
    }
    die "logproc: lost the input file (inode $inode) at line $n\n";
}

report();
print STDERR "SOAK $n\n";
print STDERR "SOAK-INFO keys: hits=", scalar(keys %hits), " hosts=", scalar(keys %hosts),
    " seen=", scalar(keys %seen), " reports=$reports rotations=$rotations reopens=$reopens\n";
print "RESULT ", summary(), "\n";
unlink "$dir/report.txt";
