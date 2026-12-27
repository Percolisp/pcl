#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# op-matrix.t -- the generated operator matrix (tools/closed-set/OpMatrix.pm,
# op-matrix.pl, op-alias.pl; batch s556m, task #8539): the lists, the cover,
# the standing sixteenth, the keys, the blessed whole table, and one operator
# run from end to end.  About three minutes on a busy
# box: the lists ask perl which contexts an operator takes (1,700 `perl -c`), and
# `leg' runs five small operators.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin;
use lib "$FindBin::Bin/../closed-set", "$FindBin::Bin/../lib";
use ClosedSet;
use OpMatrix;

my $root = ClosedSet::pcl_root();
my $tool = "$root/tools/closed-set/op-matrix.pl";
my $tmp  = tempdir(CLEANUP => 1);

# ── the lists: every VALUE operator of the plan's surface table, once ───────
my @ops = OpMatrix::ops();
my %op  = map { $_->{op} => $_ } @ops;
is(scalar(@ops), 238, '238 operators');
is(scalar(keys %op), scalar(@ops), '... each once');

# ── the cover ───────────────────────────────────────────────────────────────
my %one = map { $_ => OpMatrix::matrix_cells($_) } qw(length index substr bit_and);
is(scalar(@{ $one{length} }), scalar(OpMatrix::pool($op{length}, 0)) * 5, 'one operand: every value in every context');
{
  my %pair;
  $pair{ join '.', (split /\./, $_->{id})[1, 2] }++ for @{ $one{bit_and} };
  is(scalar(keys %pair), scalar(@{ $one{bit_and} }), 'two operands: no pair twice');
  is(scalar(keys %pair), OpMatrix::pool($op{bit_and}, 0) * OpMatrix::pool($op{bit_and}, 1), '... and every pair of values');
}
for my $name (qw(index substr)) {
  my @p    = map { [ map { $_->[0] } OpMatrix::pool($op{$name}, $_) ] } 0 .. $#{ $op{$name}{slots} };
  my @lack;
  for my $i (0 .. $#p) {
    for my $j ($i + 1 .. $#p) {
      my %have = map { join('.', (split /\./, $_->{id})[ $i + 1, $j + 1 ]) => 1 } @{ $one{$name} };
      push @lack, grep { !$have{$_} } map { my $v = $_; map { "$v.$_" } @{ $p[$j] } } @{ $p[$i] };
    }
  }
  is(scalar(@lack), 0, "$name: any two of its operands meet in every pair of values") or diag("@lack[0 .. 4]");
}

# ── the standing sixteenth ──────────────────────────────────────────────────
my $all = OpMatrix::matrix_cells();
my $st  = OpMatrix::standing_cells();
my %all = map { $_->{id} => 1 } @$all;
is(scalar(keys %all), scalar(@$all), 'no two cells of the whole table have one id');
is(scalar(grep { !$all{ $_->{id} } } @$st), 0, 'the standing cells are cells of the whole table');
{
  my %n;
  $n{ $_->{name} }++ for @$st;
  is(join(' ', grep { ($n{$_} // 0) < 3 } map { $_->{op} } @ops), '', '... at least three of every operator');
  cmp_ok(@$st / @$all, '<', 0.08, '... and about a sixteenth in all');
}

# ── the keys and the blessed table ──────────────────────────────────────────
my $keys  = "$root/tools/closed-set/op-matrix-keys.tsv";
my $rules = ClosedSet::read_causes($keys, qw(perl pcl err));
my (%described, @bad_row);
for my $l (split /\n/, ClosedSet::_slurp($keys)) {
  next if $l !~ /^# (ROW:\S+)\t/;
  push @bad_row, $1 if (() = split /\t/, $l, -1) != 6 || $described{$1};
  $described{$1} = 1;
}
is("@bad_row", '', 'a ROW: line has its six fields, and a slug is described once');
{
  my %used = map { $_->{key} => 1 } @$rules, map { @{ ClosedSet::read_causes($_) } } glob("$root/tools/closed-set/causes-op-*.tsv");
  is(join(' ', grep { !$used{$_} } sort keys %described), '', '... and is the key of some rule');
}
TODO: {
  local $TODO = ClosedSet::keys_are_strict($root) ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
  is(join("\n", ClosedSet::key_problems($rules, $root)), '', 'every key is live: an open task, an NS: id, a described ROW:');
}
my (%line, %cells, %total);
for my $l (split /\n/, ClosedSet::_slurp("$root/baselines/op-matrix.tsv")) {
  my @f = split /\t/, $l;
  if    ($f[0] eq 'OP' && $f[1] ne 'total') { $line{ $f[1] } = [ @f[2 .. 7] ] }
  elsif ($f[0] eq 'CELL') { $cells{ $f[1] }{$_}++ for split / /, $f[4] }
}
is(join(' ', sort keys %line), join(' ', sort keys %op), 'the baseline has one line for every operator');
is(join(' ', grep { $line{$_}[4] } sort keys %line), '', '... none with a cell that has no key');
is(join(' ', grep { my $x = $line{$_}; $x->[0] != $x->[1] + $x->[2] + $x->[3] + $x->[4] } sort keys %line), '', '... whose numbers add up');
is(join(' ', grep { my $x = $line{$_}; $x->[2] + $x->[3] != keys %{ $cells{$_} // {} } } sort keys %line), '', '... and whose differing cells are written out');
$total{ $_->{name} }++ for @$all;
is(join(' ', grep { $line{$_}[0] + $line{$_}[5] != $total{$_} } sort keys %line), '', '... and which counts the cells the lists generate today');
{
  my @gone = map { my $o = $_; grep { !$all{$_} } map { "$o.$_" } keys %{ $cells{$o} } } sort keys %cells;
  is(join(' ', @gone[0 .. ($#gone > 4 ? 4 : $#gone)]), '', '... cells that the lists still generate');
}

# ── one operator from end to end ────────────────────────────────────────────
my $out = `$^X $tool leg $tmp/state --ops ord --jobs 2 2>&1 </dev/null`;
like($out, qr/^ord: \d+ cells.*^ALL DONE$/ms, 'leg: one operator run') or diag($out);
$out = `$^X $tool leg $tmp/state --ops ord --jobs 2 2>&1 </dev/null`;
is($out, "ALL DONE\n", '... and not run again');
$out = `$^X $tool keys $tmp/state 2>&1 </dev/null`;
is($? >> 8, 0, 'keys: every differing cell has a key');
my ($got) = $out =~ /^ord\t([^\n]*)/m;
is(join("\t", (split /\t/, $got // '')[0 .. 5]), join("\t", @{ $line{ord} }), '... and the numbers are the baseline\'s');

# ── the transpile servers a leg keeps ───────────────────────────────────────
# One a worker, 50 MB each, and each lives as long as the process that asked for
# it: a leg that ran every group itself held 88 of them (2026-12-27).
{
  mkdir "$tmp/t";
  my $pid = fork() // die "fork: $!";
  if (!$pid) {
    $ENV{TMPDIR} = "$tmp/t";
    open STDIN, '<', '/dev/null'; open STDOUT, '>', "$tmp/groups.out"; open STDERR, '>&', \*STDOUT;
    exec $^X, $tool, 'leg', "$tmp/groups", '--ops', 'ceil,floor,srand,umask', '--group', 1, '--jobs', 2;
  }
  my ($peak, %seen) = (0);
  while (!waitpid($pid, 1)) {           # 1 = WNOHANG
    my %now = map { $_ => 1 } qx{ps -ww -eo args} =~ m{--xsock (\Q$tmp\E/t/\S+)}g;
    %seen = (%seen, %now);
    $peak = keys %now if keys %now > $peak;
    select undef, undef, undef, 0.2;
  }
  my $text = ClosedSet::_slurp("$tmp/groups.out");
  is(scalar(() = $text =~ /^\w+: \d+ cells/mg), 4, 'four groups of one operator') or diag($text);
  cmp_ok(scalar(keys %seen), '>=', 5, '... which started transpile servers');
  note "peak: $peak servers";
  cmp_ok($peak, '<=', 4, '... of which two groups\' at most (the last one ends within a second) are alive at a time');
}

done_testing();
