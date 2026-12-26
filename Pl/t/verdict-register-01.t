#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# verdict-register-01.t -- THE CAUSE COLUMN'S KEYS ARE CHECKED (s531b; Fable
# rulings s531 #2 and #3; docs/failure-cause-classes.md "The grammar").
#
# Every blessed failing row carries a CAUSE whose leading marker has a KEY:
# a task (`#N`, `UNREDUCED #N`, `HARNESS #N`), a not-supported id (`NS:<id>`),
# a parking key (`PARKED:<id>`).  A key that points at a CLOSED task or at a
# section that no longer exists is a WRONG RECORD -- the 13 JSON-PP rows that
# cited #1575 for five weeks after it closed were found by a reader's memory.
# This row finds them the day the key goes stale.
#
# WHAT IS CHECKED -- the KEY only, never every `#NNNN` in the note (ruling 2:
# 432 board cells mention a closed task somewhere, mostly as history; 21 had a
# bad KEY):
#   * every cause parses into the grammar (PCLCauses::parse_cause, no legacy);
#   * every NS:/PARKED: id exists in docs/not-supported.md and is not RETIRED
#     (tools/ns-ids.pl --check is clean);
#   * every task key is a file in the TREE's task store
#     (dot-claude-in-home-dir/tasks/pcl) with an `id`, whose status is not
#     completed / done;
#   * an UNREDUCED key's task names the t-file (the dumping-ground guard);
#   * an `AFTER-ABORT <marker> <key>` cell (s550d, #6371: a row behind an
#     aborted top-level form that fails only because of it) has its INNER
#     key checked like any key, and its file has an `*ABORT*` row on the
#     board (a consequence of an abort the file does not have is a wrong record);
#   * (s553m) every OPEN task filed since the day PCLTriage names carries a
#     `mechanism`, a slug of docs/task-mechanisms.md.
#
# GATE for baselines/cpan-board14-fails.tsv and (s543o) the Rosetta cause table
# baselines/rosetta-causes.tsv (s544c: and the fresh sample's, pwc-causes.tsv)
# -- the same checks, plus the table's SHAPE (five fields, a verdict, a class
# of docs/rosetta-plan.md's eight, a name of the corpus's manifest), because
# the census agents edit it row by row and the runner trusts it.  GATE for the
# TASK KEYS alone of the companion's perl-suite-fails.tsv (s556u, #8503: 231 of
# its rows had come to rest on closed, missing or id-less tasks; all re-keyed);
# its grammar and NS: ids, and all of fail-baseline.tsv and row-shortfall.tsv,
# are a REPORT (counts via note(), never a failing row) until #1836's batch
# moves them (ruling 8); the closed keys left in those two are #8567's.
#
# CLOSE-WITH-ROWS (ruling 3) is what makes this safe: a task is closed only in
# a commit that also leaves or re-causes every row keyed on it.
#
# WHERE IT IS AUTHORITATIVE: the task checks read the TREE's store, which in
# a git WORKTREE (an agent's, a review's) is a checkout as old as its branch
# -- so there they are ADVISORY (reported as TODO rows); in a clone (CI, the
# merge) they are the gate.  PCL_VERDICT_STRICT=1 makes them the gate
# anywhere; PCL_TASK_STORE=DIR reads another store (the live one:
# ~/.claude/tasks/pcl).  The grammar and id checks need no store and are the
# gate everywhere.  No SBCL: pure perl, ~1 s.

use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);
use lib "$RealBin/../../tools/lib";
use File::Basename qw(basename);
use PCLCauses qw(parse_cause baseline_causes task_state);
use PCLNsIds qw(read_ids);
use PCLTriage qw(mechanism_slugs mechanism_problems);
use PCLRosetta qw(read_manifest @CLASSES corpus corpora);

my $root   = "$RealBin/../..";
my $store  = $ENV{PCL_TASK_STORE} // "$root/dot-claude-in-home-dir/tasks/pcl";
my $strict = $ENV{PCL_VERDICT_STRICT} || !-f "$root/.git";   # .git is a FILE in a worktree

# ── the keys' three sources ─────────────────────────────────────────────────
my $ns = read_ids("$root/docs/not-supported.md");
is_deeply($ns->{problems}, [], 'docs/not-supported.md: every ## / ### heading has a unique stable id (tools/ns-ids.pl --check)')
  or diag(join "\n", @{ $ns->{problems} });

my %decided;
if (open my $fh, '<:raw', "$root/docs/DECIDED.md") {
    while (<$fh>) { $decided{$1} = 1 if /^## (s\d+[a-z0-9]*)\b/ }
}

# Task status, normalised by PCLCauses::task_state (six spellings in the store).
my %task;
sub task_problem {
    my ($n) = @_;
    my ($state, $st, $text) = task_state($store, $n);
    $task{"text$n"} = $text;
    return "task #$n does not exist ($store/$n.json)"                   if $state eq 'missing';
    return "task #$n is unreadable"                                     if $state eq 'unreadable';
    return "task #$n has no id field"                                   if $state eq 'idless';
    return "task #$n is $st (closed): re-cause the row (CLOSE-WITH-ROWS)" if $state eq 'closed';
    return "task #$n has an unknown status '$st'"                       if $state eq 'unknown';
    return '';
}

sub id_problem {
    my ($id) = @_;
    my $s = $ns->{ids}{$id} or return "NS id $id does not exist in docs/not-supported.md";
    return "NS id $id is RETIRED" . (defined $s->{successor} ? " -> $s->{successor}" : '') if $s->{retired};
    return '';
}

# One row's problems, by kind: grammar / id / task / unreduced.
sub check_row {
    my ($cause, $tfile) = @_;
    my ($class, $key, $note, $legacy) = parse_cause($cause);
    my $short = substr($cause // '', 0, 90);
    return (grammar => "not in the grammar ($class, legacy spelling): $short") if $legacy;
    my %p;
    if ($class eq 'not-supported') { $p{id} = id_problem($key) }
    elsif ($class eq 'parked') {
        $p{id} = $key =~ /^ns-/ ? id_problem($key)
               : $decided{$key} ? '' : "PARKED key $key is not a DECIDED section label";
    }
    elsif ($class =~ /^(?:bug|unreduced|harness)$/) {
        $p{task} = task_problem($key);
        if ($class eq 'unreduced' && !$p{task} && defined $tfile) {
            my $b = basename($tfile);
            $p{unreduced} = "UNREDUCED #$key does not name $b in its task"
                unless index($task{"text$key"}, $b) >= 0;
        }
    }
    return map { $p{$_} ? ($_ => "$p{$_}: $short") : () } keys %p;
}

# ── run one population ──────────────────────────────────────────────────────
sub scan {
    my ($path, $format, $tcol) = @_;
    my $rows = baseline_causes($path, $format);
    return undef unless $rows;
    my (%prob, %keys);
    for my $r (@$rows) {
        my %p = check_row($r->{cause}, defined $tcol ? $r->{fields}[$tcol] : undef);
        for my $k (keys %p) {
            push @{ $prob{$k} }, "$r->{key}: $p{$k}";
            $keys{$k}{$1}++ if $p{$k} =~ /^(task #\d+|NS id \S+)/;
        }
    }
    return { rows => scalar(@$rows), prob => \%prob, keys => \%keys };
}

sub show { my ($list) = @_; my @l = @{ $list || [] }; return join("\n", @l[0 .. ($#l < 24 ? $#l : 24)]) . (@l > 25 ? "\n... and " . (@l - 25) . " more" : '') }

# ── GATE: the CPAN board ────────────────────────────────────────────────────
my $board = scan("$root/baselines/cpan-board14-fails.tsv", 'board', 1);
ok($board, 'the board baseline is readable') or BAIL_OUT('no board baseline');
note sprintf 'board: %d rows; the task checks are %s', $board->{rows},
             $strict ? 'AUTHORITATIVE' : 'ADVISORY (a git worktree: the tree\'s store is a stale checkout)';
is(scalar @{ $board->{prob}{grammar} || [] }, 0, 'board: every cause is in the grammar (a leading marker with its key)')
  or diag(show($board->{prob}{grammar}));
is(scalar @{ $board->{prob}{id} || [] }, 0, 'board: every NS: / PARKED: key is a live not-supported id (or a DECIDED label)')
  or diag(show($board->{prob}{id}));
TODO: {
    local $TODO = $strict ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
    is(scalar @{ $board->{prob}{task} || [] }, 0, 'board: every task key is an OPEN task in the store (CLOSE-WITH-ROWS)')
      or diag(show($board->{prob}{task}));
    is(scalar @{ $board->{prob}{unreduced} || [] }, 0, 'board: every UNREDUCED key\'s task names the t-file')
      or diag(show($board->{prob}{unreduced}));
}
# AFTER-ABORT (#6371): the consequence names its file's abort, so the file must
# HAVE an aborted form -- an `*ABORT*` row in the same baseline.
{
    my $rows = baseline_causes("$root/baselines/cpan-board14-fails.tsv", 'board') || [];
    my %aborted = map { ("$_->{fields}[0]\t$_->{fields}[1]" => 1) }
                  grep { ($_->{fields}[3] // '') eq '*ABORT*' } @$rows;
    my @orphan = map { "$_->{key}: " . substr($_->{cause} // '', 0, 90) }
                 grep { (parse_cause($_->{cause}))[4] && !$aborted{"$_->{fields}[0]\t$_->{fields}[1]"} } @$rows;
    is(scalar @orphan, 0, 'board: every AFTER-ABORT row is in a file that has an *ABORT* row (#6371)')
      or diag(show(\@orphan));
}

# ── GATE: the held-out corpora's cause tables (s543o; s544c) ────────────────
# The baselines of `tools/rosetta-corpus [--corpus NAME] run` -- the Rosetta
# corpus (docs/rosetta-plan.md sections 2-6) and, since s544c, the fresh
# sample `pwc` (section 7), since s545d `pwcin` (section 8), since s547a
# `cpanr` (section 9: its keys are cpanr/<Name>/t/<file>, one test file of a
# distribution) -- edited row by row by the census agents.  ONE
# code path, a file per corpus (PCLRosetta::corpora names them).  Their KEYS
# get the board's checks (check_row; the UNREDUCED check's "t-file" is the
# program's name, so an UNREDUCED key's task must name the program -- #2104
# lists Rosetta's seeded ones), and their SHAPE is checked here against the
# corpus's manifest.
for my $name (corpora()) {
    my $cd = corpus($name);
    my $table_file = "$root/$cd->{causes}";
    my $table = scan($table_file, 'rosetta', 0);
    ok($table, "the $name cause table is readable ($cd->{causes})") or BAIL_OUT("no $table_file");
    note sprintf '%s: %d rows', $name, $table->{rows};
    is(scalar @{ $table->{prob}{grammar} || [] }, 0, "$name: every cause is in the grammar (a leading marker with its key)")
      or diag(show($table->{prob}{grammar}));
    is(scalar @{ $table->{prob}{id} || [] }, 0, "$name: every NS: key is a live not-supported id")
      or diag(show($table->{prob}{id}));
    TODO: {
        local $TODO = $strict ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
        is(scalar @{ $table->{prob}{task} || [] }, 0, "$name: every task key is an OPEN task in the store (CLOSE-WITH-ROWS)")
          or diag(show($table->{prob}{task}));
        is(scalar @{ $table->{prob}{unreduced} || [] }, 0, "$name: every UNREDUCED key's task names the program")
          or diag(show($table->{prob}{unreduced}));
    }
    # A corpus not built yet (s544c: the fresh sample before its build) has no
    # manifest -- and then it cannot have a cause row either.
    if (!-e "$root/$cd->{manifest}") {
        is($table->{rows}, 0, "$name: no manifest yet ($cd->{manifest}: the corpus is not built), and no cause row");
        next;
    }
    my ($manifest, undef, $merr) = read_manifest("$root/$cd->{manifest}");
    ok($manifest, "the $name manifest is readable ($cd->{manifest})") or diag($merr);
    my %class = map { ($_ => 1) } @CLASSES;
    my @bad;
    for my $r (@{ baseline_causes($table_file, 'rosetta') || [] }) {
        my ($key, $verdict, $line, $class) = @{ $r->{fields} };
        my $nf = @{ $r->{fields} };
        push @bad, "$key: $nf fields, not 5 (area/name, verdict, first-diff-line, class, cause)" if $nf != 5;
        push @bad, "$key: verdict '" . ($verdict // '') . "' is not DIFF / RC / TIMEOUT" if ($verdict // '') !~ /^(?:DIFF|RC|TIMEOUT)$/;
        push @bad, "$key: first-diff-line '" . ($line // '') . "' is not a number or -" if ($line // '') !~ /^(?:[1-9]\d*|-)$/;
        push @bad, "$key: class '" . ($class // '') . "' is not one of @CLASSES" if !$class{ $class // '' };
        push @bad, "$key: not a program of $cd->{manifest}" if $manifest && !$manifest->{$key};
    }
    is(scalar @bad, 0, "$name: every row has five fields, a verdict, a line, a class of the eight and a name of the manifest")
      or diag(show(\@bad));
}

# ── GATE: a new task names its mechanism (s553m) ────────────────────────────
TODO: {
    local $TODO = $strict ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
    my @bad = mechanism_problems($store, mechanism_slugs($root));
    is(scalar @bad, 0, 'every new open task has a mechanism of docs/task-mechanisms.md') or diag(show(\@bad));
}

# ── GATE: the companion's TASK KEYS (s556u, #8503) ──────────────────────────
# perl's own t/: 10,000 rows, most of them in the older spelling, so the grammar
# stays a report below -- but a row may not rest on a task that is closed, has no
# file, or has no `id`: nobody is looking for its cause any more.
my $companion = scan("$root/baselines/perl-suite-fails.tsv", 'companion');
ok($companion, 'the companion baseline is readable') or BAIL_OUT('no companion baseline');
TODO: {
    local $TODO = $strict ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
    is(scalar @{ $companion->{prob}{task} || [] }, 0, 'companion: every task key is an OPEN task in the store (CLOSE-WITH-ROWS)')
      or diag(show($companion->{prob}{task}));
}

# ── REPORT: the three other baselines (ruling 8: they move with #1836) ──────
for my $p (['companion (perl-suite-fails.tsv)', 'perl-suite-fails.tsv', 'companion'],
           ['perl-tests sweep (fail-baseline.tsv)', 'fail-baseline.tsv', 'sweep'],
           ['shortfall (row-shortfall.tsv)', 'row-shortfall.tsv', 'shortfall']) {
    my ($label, $file, $fmt) = @$p;
    my $s = scan("$root/baselines/$file", $fmt);
    if (!$s) { note "REPORT $label: baseline absent"; next }
    my %n = map { ($_ => scalar @{ $s->{prob}{$_} || [] }) } qw(grammar id task unreduced);
    my $closed  = grep { /closed/ }         @{ $s->{prob}{task} || [] };
    my $missing = grep { /does not exist/ } @{ $s->{prob}{task} || [] };
    my $idless  = grep { /has no id field/ } @{ $s->{prob}{task} || [] };
    my %tk; for (@{ $s->{prob}{task} || [] }) { $tk{$1}++ if /: task #(\d+) is \S+ \(closed\)/ }
    note sprintf "REPORT %s: %d rows -- %d not in the grammar, %d bad NS/PARKED keys, %d keyed on a CLOSED task "
               . "(%d tasks), %d on a MISSING task, %d on an id-less task file, %d other task problems",
               $label, $s->{rows}, $n{grammar}, $n{id}, $closed, scalar(keys %tk), $missing, $idless,
               $n{task} - $closed - $missing - $idless;
    my @top = (sort { $tk{$b} <=> $tk{$a} || $a <=> $b } keys %tk)[0 .. 9];
    note '  closed keys: ' . join(', ', map { "#$_ $tk{$_}" } grep { defined } @top) if %tk;
}
pass('the REPORT populations are counted, never a failing row (ruling 2)');

done_testing();
