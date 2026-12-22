#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/task-triage.pl's exit-criterion-1 count reads a task by its CURRENT
# label, not by its history (task #5162): the subject, then the newest
# `LABEL:` line, and only a description with no LABEL line whole.  A fixture
# store of six open tasks + one closed one; run it directly:
#   prove tools/t/task-triage.t
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use JSON::PP;
use FindBin qw($RealBin);

my $tool  = "$RealBin/../task-triage.pl";
my $store = tempdir(CLEANUP => 1);
my %task = (
  1 => { subject => 'SILENT WRONG: in the subject', triage => 'in',
         description => "filed\n=== s543c (x) ===\nLABEL: loud (the subject was not updated)\n" },
  2 => { subject => 'LOUD: a drop now', triage => 'in',
         description => "FILED as a SILENT WRONG\n=== s543c (x) ===\nLABEL: silent (old)\n"
                      . "=== s543x (y) ===\nLABEL: loud -- the newest verdict\n" },
  3 => { subject => 'a gap', triage => 'in', frequency => 'rare', frequency_reason => 'an exotic spelling',
         description => "history: LOUD\n=== s543c (x) ===\nLABEL: silent (no subject label)\n" },
  4 => { subject => 'no verdict block', triage => 'in',
         description => "this is a SILENT WRONG, filed before the verdict pass\n" },
  5 => { subject => 'SILENT WRONG: but OUT', triage => 'out', description => "x\n" },
  6 => { subject => 'SILENT WRONG: closed', triage => 'in', status => 'completed', description => "x\n" },
  7 => { subject => 'LOUD: fixed down to a refusal', triage => 'in',
         description => "the SILENT WRONG it was\n=== s543c (x) ===\nLABEL: loud (subject now says so)\n" },
);
my $json = JSON::PP->new->utf8->canonical;
for my $n (sort keys %task) {
  my $t = { id => $n, status => 'pending', blockedBy => [], blocks => [], %{ $task{$n} } };
  open my $fh, '>:raw', "$store/$n.json" or die "$store/$n.json: $!";
  print $fh $json->encode($t);
  close $fh;
}

local $ENV{PCL_TASK_STORE} = $store;
my $out = `$^X '$tool' 2>&1`;
is($?, 0, 'the tool runs on the fixture store');
like($out, qr/^IN and marked silent wrong, ORDINARY code \(exit criterion 1\): 2$/m,
     'criterion 1 counts the subject (1) and an unlabelled description (4) -- not a loud task whose history says silent (2, 7), nor an OUT one, nor a closed one, nor a RARE one (3)');
like($out, qr/^IN and marked silent wrong, rare spelling \(known divergences, not counted\): 1$/m,
     'a silent wrong whose frequency field says rare (3) is listed beside the criterion, not counted by it');
is(join(' ', `$^X '$tool' --list in-silent-ordinary 2>&1` =~ /^#(\d+)\t/mg), '1 4',
   '--list in-silent-ordinary: a task with no frequency field counts as ordinary');
is(join(' ', `$^X '$tool' --list in-silent-rare 2>&1` =~ /^#(\d+)\t/mg), '3', '--list in-silent-rare');
my $in = `$^X '$tool' --list in-silent 2>&1`;
is(join(' ', $in =~ /^#(\d+)\t/mg), '1 3 4', '--list in-silent prints the counted ids');
my $all = `$^X '$tool' --list silent 2>&1`;
is(join(' ', $all =~ /^#(\d+)\t/mg), '1 3 4 5', '--list silent prints every open task marked silent, whatever its class');

# ── --mechanisms (s553m) ───────────────────────────────────────────────────
# Its own store: sessions 700 .. 704, so that "the last four" are 701 .. 704,
# and no id of the hand-kept lists (they hold real task numbers below 100000).
my $m = tempdir(CLEANUP => 1);
$ENV{PCL_TASK_STORE} = $m;
my $id = 100000;
sub put {
  my ($slug, $filed, %f) = @_;
  $id++;
  my $t = { id => "$id", status => 'pending', triage => 'in', subject => "task $id",
            description => "FILED $filed (a fixture).\nLABEL: " . (delete $f{label} // 'loud') . "\n",
            ($slug ? (mechanism => $slug, mechanism_reason => "why $id") : ()), %f };
  open my $fh, '>:raw', "$m/$id.json" or die "$m/$id.json: $!";
  print $fh $json->encode($t);
  close $fh;
  return $id;
}
my $silent = put('tie-dispatch', 's704a', label => 'silent');
put('tie-dispatch', 's700a');
put('tie-dispatch', 's703b', label => 'silent', frequency => 'rare');
put('tie-dispatch', 's703b', triage => 'out');
put('tie-dispatch', 's703b', status => 'completed', fixed_by => 's704c');
put('handle-layer', 's702a') for 1 .. 6;                                    # filed, no stock
put('place-lowering', 's690a') for 1 .. 30;                                 # stock, not filed
put('glob-stash-model', 's690a') for 1 .. 24;
put('glob-stash-model', 's702a', found_by => 's704c (its probes)') for 1 .. 6;    # s704c fixes: they count
put('glob-stash-model', 's690a', status => 'completed', fixed_by => 's704c') for 1 .. 2;
put('size-limits', 's690a') for 1 .. 30;
put('size-limits', 's690a', found_by => 's704z (a census)') for 1 .. 9;     # s704z fixed nothing: no ratio
put('tooling', 's704a', triage => 'tooling') for 1 .. 31;                   # not a mechanism: never a candidate
my $bare = put('', 's704a');
my $tab = `$^X '$tool' --mechanisms 2>&1`;
is($?, 0, '--mechanisms runs on the fixture store');
like($tab, qr{^tie-dispatch +4 +1 +1 +1 +1 +0 +0 +3 +1 +1 +0 / 1 +0 / 1$}m,
     '--mechanisms: open, split by label and class; filed in the last four sessions; closed; found / fixed');
is(join(' ', ($tab =~ /^([a-z-]+) +\d/mg)[0 .. 5]), 'tie-dispatch size-limits glob-stash-model place-lowering handle-layer tooling',
   'ranked by open silent-ordinary, then by open tasks, and what is not a mechanism after the table');
is(join('|', $tab =~ /^STRUCTURAL-CANDIDATE ([a-z-]+: .*)$/mg),
   'glob-stash-model: stock (30 open), ratio (6 found, 2 fixed), filed (6 filed)',
   'a candidate meets two conditions and names them; one alone (stock, filed), a census that fixed nothing and a class that is no mechanism do not flag');
like($tab, qr/^\(no mechanism\): 1 open tasks$/m, 'the open tasks without the field are counted');
is(`$^X '$tool' --list mechanism:tie-dispatch 2>&1` =~ /^#$silent\twhy $silent\t/m ? 1 : 0, 1, '--list mechanism:SLUG prints the reason');
is(join(' ', `$^X '$tool' --list mechanism:none 2>&1` =~ /^#(\d+)\t/mg), $bare, '--list mechanism:none');
like(`$^X '$tool' --list mechanism:tie-dispach 2>&1`, qr/'tie-dispach' is not a slug of docs\/task-mechanisms\.md/,
     'a slug that is not in the vocabulary dies by name');
put('tie-dispach', 's704a');
like(`$^X '$tool' --mechanisms 2>&1`, qr/^\(NOT A SLUG: tie-dispach\) +1 /m, 'a task whose slug is not in the vocabulary has its own line');

# The gate's check of new tasks (Pl/t/verdict-register-01.t runs it on the store).
{
  use lib "$RealBin/../lib";
  require PCLTriage;
  my $g = tempdir(CLEANUP => 1);
  my %new = (10 => { created => '2026-12-23' },                                  # filed before the rule
             11 => { created => '2026-12-24' },                                  # no field
             12 => { created => '2026-12-24', mechanism => 'tie-dispach' },      # not a slug
             13 => { created => '2027-01-02', mechanism => 'tie-dispatch' },
             14 => { created => '2027-01-02', mechanism => 'unclear' },
             15 => { created => '2027-01-02', status => 'completed' },
             16 => {}, 9000 => {});                                              # no day: the number decides
  for my $n (keys %new) {
    open my $fh, '>:raw', "$g/$n.json" or die "$g/$n.json: $!";
    print $fh $json->encode({ id => "$n", status => 'pending', %{ $new{$n} } });
    close $fh;
  }
  my @bad = PCLTriage::mechanism_problems($g, PCLTriage::mechanism_slugs("$RealBin/../.."));
  is(join(' ', map { /^task #(\d+)/ } @bad), '11 12 9000', 'a new open task without a mechanism, or with a slug that does not exist, is named');
}

# The default store is the LIVE one, not the copy of the tree the tool stands in.
{
  delete local $ENV{PCL_TASK_STORE};
  local $ENV{HOME} = tempdir(CLEANUP => 1);
  mkdir "$ENV{HOME}/$_" or die "$_: $!" for '.claude', '.claude/tasks';
  symlink $store, "$ENV{HOME}/.claude/tasks/pcl" or die "symlink: $!";
  like(`$^X '$tool' 2>&1`, qr/^TRIAGE: 6 open /m, 'without PCL_TASK_STORE the tool reads ~/.claude/tasks/pcl');
}
done_testing();
