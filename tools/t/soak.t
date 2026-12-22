#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/t/soak.t -- tools/soak.pl, the soak test's runner (task #2945, s551b;
# docs/soak-test.md): a short run of a trivial program under real perl and
# under PCL.  Each must write the TSV's header row and at least two soak
# rows, print ONE summary line whose fields parse, meet its deadline (SIGTERM
# reaches the program's handler: `end=deadline`), see the SIGHUP sent into
# the run, and the two sides must print the same RESULT line.  Plus the
# tool's own refusals (an early death is a RESULT, not a silent short run).
#
# Run directly (`prove tools/t/soak.t`), never in the Pl/t gate: about a
# minute, most of it the PCL leg's first run.  It skips where the tool cannot
# run: no /proc (macOS), no usable `systemd-run --user --scope` (the
# installer's container), and the PCL leg without sbcl.
use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);
use File::Temp qw(tempdir);

my $root = "$RealBin/../..";
my $soak = "$root/tools/soak.pl";

plan skip_all => 'no /proc here: tools/soak.pl samples /proc/PID (Linux only)' if !-d '/proc/self/fd';
plan skip_all => 'no usable `systemd-run --user --scope`: tools/soak.pl caps its child with it'
    if system('systemd-run --user --scope -q -p MemoryMax=64M true >/dev/null 2>&1') != 0;
my $have_sbcl = `which sbcl 2>/dev/null` =~ /\S/;

my $tmp = tempdir(CLEANUP => 1);
my $prog = "$tmp/tick.pl";
open my $fh, '>', $prog or die "$prog: $!";
print $fh <<'EOF';
use strict;
use warnings;
my ($stop, $n, %h) = (0, 0);
$SIG{TERM} = sub { $stop = 1; print STDERR "SOAK-SIG TERM $n\n" };
$SIG{HUP}  = sub { print STDERR "SOAK-SIG HUP $n\n" };
my $last = time;
while (!$stop) {
    $n++;
    $h{ $n % 50 } .= 'x';
    $h{ $n % 50 } = '' if length $h{ $n % 50 } > 40;
    select undef, undef, undef, 0.01;
    if ($n == 1 || time != $last) { print STDERR "SOAK $n\n"; $last = time }
    last if @ARGV && $n >= $ARGV[0];
}
print STDERR "SOAK-INFO keys=", scalar(keys %h), "\n";
print "RESULT keys=", scalar(keys %h), "\n";
EOF
close $fh;

my @COLS = qw(t_s phase rss_kb hwm_kb fds threads cpu_s iterations gc_count gc_trigger_kb);
my @KEYS = qw(minutes iterations rss_start rss_end rss_max rss_slope_kb_per_min fds_start fds_max
              fds_end exit side end warmup_s gc_pause_max_ms gc_pause_p99_ms hup_ms term_ms result);

# One run: returns (exit status, stdout, the parsed summary, the TSV rows).
sub run_soak {
    my ($tsv, @args) = @_;
    my $out = `"$^X" "$soak" "$prog" --out "$tsv" @args 2>&1`;
    my $rc = $? >> 8;
    my ($line) = $out =~ /^(SOAK: .*)$/m;
    my %s = defined $line ? map { /^([^=]+)=(.*)$/ ? ($1, $2) : () } split ' ', $line : ();
    my (@hdr, @rows);
    if (open my $t, '<', $tsv) {
        while (<$t>) {
            next if /^#/;
            chomp;
            if (!@hdr) { @hdr = split /\t/ } else { push @rows, [split /\t/] }
        }
    }
    return ($rc, $out, \%s, \@hdr, \@rows);
}

sub check_side {
    my ($side, $rc, $out, $s, $hdr, $rows) = @_;
    is($rc, 0, "$side: the run went as planned (exit 0)") or diag($out);
    is_deeply($hdr, \@COLS, "$side: the TSV header row names the ten columns");
    my @soak = grep { $_->[1] eq 's' } @$rows;
    cmp_ok(scalar(@soak), '>=', 2, "$side: at least two soak rows (" . scalar(@soak) . ')');
    ok(!(grep { @$_ != @COLS } @$rows), "$side: every row has ten fields");
    ok(!(grep { !exists $s->{$_} } @KEYS), "$side: the summary line has every field")
        or diag("missing: @{[ grep { !exists $s->{$_} } @KEYS ]}\n$out");
    is($s->{side}, $side, "$side: side=$side");
    is($s->{end}, 'deadline', "$side: the deadline was met (SIGTERM, the handler, a clean exit)");
    is($s->{exit}, '0', "$side: exit=0");
    like($s->{rss_start} // '', qr/^\d+$/, "$side: rss_start is a number of kB");
    like($s->{fds_max} // '', qr/^\d+$/, "$side: fds_max is a number");
    like($s->{hup_ms} // '', qr/^[\d.]+$/, "$side: the SIGHUP reached the handler (hup_ms=$s->{hup_ms})");
    like($s->{term_ms} // '', qr/^[\d.]+$/, "$side: the SIGTERM reached the handler (term_ms=$s->{term_ms})");
    cmp_ok($s->{iterations} // 0, '>', 1, "$side: the progress counter moved");
}

my @common = ('--minutes', '0.2', '--sample', '2', '--hup-at', '3');
my ($rc, $out, $s, $hdr, $rows) = run_soak("$tmp/perl.tsv", '--perl', @common);
check_side('perl', $rc, $out, $s, $hdr, $rows);
is($s->{gc}, '-', 'perl: no GC columns');
is($s->{gc_drops}, '-', 'perl: no GC floors');
is($s->{gc_pause_max_ms}, '-', 'perl: no GC pauses');
my $perl_result = $s->{result};
like($out, qr/^SOAK-RESULT: RESULT keys=50$/m, 'perl: the RESULT line is reported');

# The corpus's server with its feeder, a fixed count: both request shapes are
# served (every other request is the user route of #6786 / #6791: a /gc lexer, a
# pattern built from the request, an `each` left at its match) and the RESULT
# line is the same under perl and PCL.
sub run_server {
    my (@side) = @_;
    my $o = `"$^X" "$soak" "$root/tools/soak/server.pl" @side --minutes 3 --sample 2 --out "$tmp/server.tsv" --feed --rate=200 -- --requests 280 --mode close 2>&1`;
    my ($r) = $o =~ /^SOAK-RESULT: (RESULT .*)$/m;
    return ($r // "no RESULT line: $o");
}
my $perl_server = run_server('--perl');
like($perl_server, qr/^RESULT requests=280 bad=0 users=hosts:140,other:20,own:120,sum:700 methods=GET:\d+,POST:\d+ hits=/,
     'server.pl under perl: the plain and the user requests are both answered');
SKIP: {
    skip 'sbcl not found: the PCL server', 1 if !$have_sbcl;
    is(run_server(), $perl_server, 'server.pl under PCL: the same RESULT line');
}

SKIP: {
    skip 'sbcl not found: the PCL leg', 19 if !$have_sbcl;
    my ($rc2, $out2, $s2, $hdr2, $rows2) = run_soak("$tmp/pcl.tsv", @common);
    check_side('pcl', $rc2, $out2, $s2, $hdr2, $rows2);
    like($s2->{gc} // '', qr/^\d+$/, 'pcl: the GC log was read (gc is a count)');
    like($s2->{gc_drops} // '', qr/^\d+$/, 'pcl: the floors are computed (gc_drops is a count)');
    # PCL_GC_LOG (#6520): the child appends one row per collection to
    # OUT.gc.tsv -- a block headed by its pid, a summary line at exit (the
    # SIGTERM runs the exit hooks) -- and the summary's pause fields come
    # from it (`-` when the short soak itself holds no collection).
    my $gl = '';
    if (open my $g, '<', "$tmp/pcl.tsv.gc.tsv") { local $/; $gl = <$g>; close $g }
    ok($gl =~ /^# pcl-gc-log pid=\d+ start_epoch=[\d.]+ /m && $gl =~ /^t_s\tgcs\tpause_ms\tcpu_ms\tgen\tconsed_bytes\tdynamic_bytes$/m
       && $gl =~ /^# summary pid=\d+ .*\bpause_max_ms=[\d.]+ pause_p99_ms=[\d.]+ /m,
       'pcl: PCL_GC_LOG wrote its block, header row and exit summary') or diag($gl);
    like($s2->{gc_pause_max_ms} // '', qr/^(?:\d+\.\d{3}|-)$/, "pcl: gc_pause_max_ms is read from the GC log ($s2->{gc_pause_max_ms})");
    is($s2->{result}, $perl_result, 'pcl: the same RESULT line as perl');
    ok(-s "$tmp/pcl.tsv.stderr", 'pcl: the stderr log is kept');
}

# An early death is a RESULT with its time and message (end=early@..., exit 1).
{
    my $die = "$tmp/die.pl";
    open my $d, '>', $die or die;
    print $d qq{print STDERR "SOAK 1\\n"; select undef, undef, undef, 2.5; die "soak-test: gave up\\n";\n};
    close $d;
    my $o = `"$^X" "$soak" "$die" --perl --minutes 1 --sample 1 --out "$tmp/die.tsv" 2>&1`;
    is($? >> 8, 1, 'an early death: the tool exits 1');
    like($o, qr/^SOAK: die .*\bexit=255\b.*\bend=early\@\d+s\b/m, 'an early death: end=early@<s>, exit=255');
    like($o, qr/^SOAK-STDERR-TAIL: soak-test: gave up$/m, 'an early death: its last stderr line is reported');
}

# Usage: no program -> 2.
{
    my $o = `"$^X" "$soak" 2>&1`;
    is($? >> 8, 2, 'no program: usage, exit 2');
}

done_testing();
