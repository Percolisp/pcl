#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/scaling-probe.pl (task #6588, the scaling review s552): its axis table
# is whole (every axis named, grouped, sized), every generator writes a program
# perl runs and answers in one short line, and one small cell runs end to end
# -- the table line, table.tsv and raw.tsv -- so a fix batch's bar ("this
# cell's exponent, before and after") is a command that works.  Run directly:
#   prove tools/t/scaling-probe.t
# The cell runs with --fence none (no systemd scope; the ulimit and the
# timeout stay) at sizes of a few statements: seconds, not minutes.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);

my $tool = "$RealBin/../scaling-probe.pl";
ok(-x $tool, 'tools/scaling-probe.pl is executable');

# 1. the axis table
my @list = `$^X $tool --list`;
is($?, 0, '--list exits 0');
shift @list;    # the header
my %axis;
for (@list) {
    my ($name, $group, $base, $desc) = /^(\S+)\s+(\S+)\s+(\d+)\s+(.+)$/ or next;
    $axis{$name} = { group => $group, base => $base, desc => $desc };
}
cmp_ok(scalar(keys %axis), '>=', 60, 'at least 60 axes');
my %groups = map { $_->{group} => 1 } values %axis;
ok($groups{$_}, "group $_ present") for qw(source data retention);
ok($axis{$_}, "calibration axis $_ present") for qw(stmts-print stmts-our);
ok(!grep({ $_->{base} < 1 } values %axis), 'every axis has a base size');

# 2. every generator: a program perl runs, a short answer
my $dir = tempdir(CLEANUP => 1);
for my $name (sort keys %axis) {
    next if $name =~ /modules$/;    # needs its lib/ files: covered by the cell below
    my $prog = `$^X $tool --gen $name 4`;
    open my $h, '>', "$dir/$name.pl" or die "$dir/$name.pl: $!";
    print $h $prog;
    close $h;
    my $out = `cd "$dir" && $^X $name.pl 2>&1`;
    my $rc = $?;
    my @l = split /\n/, $out;
    ok($rc == 0 && @l >= 1 && (@l <= 4 || $name eq 'stmts-print'),
       "generator $name: perl runs it and answers shortly") or diag("rc=$rc out=$out");
}

# 3. one cell end to end (P and T), and the modules generator's files
my $out = tempdir(CLEANUP => 1);
my $res = `$^X $tool --axis stmts-assign,use-modules --phase P,T --sizes 3,6,12 --reps 1 --fence none --out "$out" 2>&1`;
is($?, 0, 'one cell runs end to end') or diag($res);
like($res, qr/^axis\s+phase\s+sizes/m, 'the table header');
for my $ph (qw(P T)) {
    like($res, qr/^stmts-assign\s+$ph\s+3\/6\/12\s+\S+\s+\S+\s+\S+\s+\S+/m, "stmts-assign $ph line");
    like($res, qr/^use-modules\s+$ph\s+3\/6\/12\s/m, "use-modules $ph line (its lib/ files written)");
}
unlike($res, qr/WRONG|PERL fails/, 'no wrong answer, no generator failure');
ok(-s "$out/table.tsv" && -s "$out/raw.tsv", 'table.tsv and raw.tsv written');
my @raw = do { open my $r, '<', "$out/raw.tsv" or die; <$r> };
cmp_ok(scalar(grep { /^stmts-assign\tT\t/ } @raw), '==', 3, 'raw.tsv: one T row per size');
ok(-s "$out/stmts-assign/12/prog.lisp", 'the emitted program is kept');

# 3b. the RUN phase (Part 3, s552s): a data cell and a retention cell beside
# perl -- the R / perl / R/pl rows, the live heap (Rlive, raw.tsv's last
# column), no wrong answer.  --sizes keeps the sizes fixed (no growth).
my $rout = tempdir(CLEANUP => 1);
my $rres = `$^X $tool --axis data-push-shift,retain-eval-same --phase R --sizes 1000,2000,4000 --reps 1 --fence none --out "$rout" 2>&1`;
is($?, 0, 'the R cells run end to end') or diag($rres);
for my $row ('data-push-shift\s+R', 'data-push-shift\s+perl', 'data-push-shift\s+R/pl',
             'retain-eval-same\s+R', 'retain-eval-same\s+Rlive') {
    like($rres, qr{^$row\s+1000/2000/4000\s}m, "R phase: a `$row` line");
}
unlike($rres, qr/WRONG|PERL fails/, 'R phase: no wrong answer, no generator failure');
my @rraw = do { open my $r, '<', "$rout/raw.tsv" or die; <$r> };
cmp_ok(scalar(grep { /^data-push-shift\tR\t\d+\t.*\t[0-9.]+$/ } @rraw), '==', 3,
       'raw.tsv: one R row per size, with its live heap');
# the discarded warm-up: at the first size only, unless the size brings its
# own modules (a lib/ beside the program), which are new at every size
ok(-e "$rout/data-push-shift/1000/Rwarm.out", 'R warm-up: the first size of a data axis');
ok(!-e "$rout/data-push-shift/2000/Rwarm.out", 'R warm-up: not at its later sizes');
my $mout = tempdir(CLEANUP => 1);
my $mres = `$^X $tool --axis use-modules --phase R --sizes 2,4 --reps 1 --fence none --out "$mout" 2>&1`;
is($?, 0, 'the module loader R cell runs end to end') or diag($mres);
ok(-e "$mout/use-modules/$_/Rwarm.out", "R warm-up: use-modules warms at size $_") for 2, 4;

# 4. the population mode (section 4 of the brief): the shipped lib/ set
my $pop = `$^X $tool --population lib --pop-tsv "$out/pop.tsv" 2>&1`;
is($?, 0, 'population mode runs over lib/') or diag($pop);
like($pop, qr/^## lib: \d+ files$/m, 'population: the set header');
for my $m (qw(block_stmts block_mys sub_stmts subs use_constants pdq_steps)) {
    like($pop, qr/^\Q$m\E\s+\d+\s+\d+\s+\d+\s+\S/m, "population: a $m row (median p95 max file)");
}
my @prow = do { open my $p, '<', "$out/pop.tsv" or die "pop.tsv: $!"; <$p> };
cmp_ok(scalar(@prow), '>', 10, 'population: one tsv row per file');

done_testing();
