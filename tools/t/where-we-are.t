#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/where-we-are.pl (task #6880) on a tiny tree with no git history: the
# numbers it computes from the status paragraphs, the task store, the cause
# tables and the recorded files, each checked by hand here.  Run it directly:
#   prove tools/t/where-we-are.t
use strict;
use warnings;
use utf8;
use Test::More;
use File::Temp qw(tempdir);
use File::Path qw(make_path);
use File::Basename qw(dirname);
use JSON::PP;
use FindBin qw($RealBin);

my $tool = "$RealBin/../where-we-are.pl";
my $root = tempdir(CLEANUP => 1);
my $rec  = 'baselines/where-we-are-s553';

sub put {
  my ($path, $text) = @_;
  make_path(dirname("$root/$path"));
  open my $fh, '>:encoding(UTF-8)', "$root/$path" or die "$path: $!";
  print $fh $text;
  close $fh or die "$path: $!";
}
sub run { my ($args) = @_; my $out = `$^X '$tool' --root '$root' $args 2>&1`; utf8::decode($out); return $out }

# Three merges: HISTORY.md holds two (newest first), CLAUDE.md the current one.
put('docs/claude-md/HISTORY.md', <<'H');
## Test Status

- **s2, 2026-01-02: main = MAIN-READY-2 `bbb`.**  Gate **3 files / 1,020 rows `Result: PASS`**; full sweep **TOTAL passing 18,000**; **ROSETTA 60 of 100 (60 %)**; **CPAN-R 5 of 10 distributions (50 %; files 7 of 20)**; **1 live IN silent wrong of ORDINARY code (#1) + 4 of rare spellings**
- **s1, 2026-01-01: main = MAIN-READY-1 `aaa`.**  Gate **3 files / 1,000 rows `Result: PASS`**; full sweep **TOTAL passing 17,990**; **ROSETTA 50 of 102 (49 %)**
H
put('CLAUDE.md', <<'C');
## Test Status -- CURRENT NUMBERS

**s3, 2026-01-03: main = MAIN-READY-3 `ccc`.**  Gate
**4 files / 1,050 rows `Result: PASS`**; **ROSETTA 61 of 100 (61 %)**

## Key Files
C
my $series = run('series');
like($series, qr/^-1\t2026-01-01\t1000\t17990\t\t50\/102\t/m, 'series: a merge of HISTORY.md, numbers and denominators; an instrument it does not state is empty');
like($series, qr/^-2\t2026-01-02\t1020\t18000\t\t60\/100\t\t\t5\/10\t7\/20\t.*\t1\t4\trosetta 102 -> 100\tHISTORY\.md$/m, 'series: the row where the population changed says so; one silent wrong is read too');
like($series, qr/^-3\t2026-01-03\t1050\t\t\t61\/100\t.*\tCLAUDE\.md$/m, 'series: the current merge, its missing sweep left empty');
like(run('--md series'), qr/^\| merge \| date \| .*\n\|---\|---/m, '--md prints a Markdown table');

# The task store: 2 closed of 4; one filed in the ctime spelling, one with no date.
my $store = "$root/store";
my %task = (
  1 => { subject => 'SILENT WRONG: a', triage => 'in', status => 'pending',   created => '2026-01-05' },
  2 => { subject => 'SILENT WRONG: b', triage => 'in', status => 'completed', created => '2026-01-06', completed => '2026-01-13', frequency => 'rare' },
  3 => { subject => 'a "quoted" loud', triage => 'in', status => 'completed', created => 'Mon Jan  5 10:00:00 2026', completed => '2026-01-07', frequency => 'ordinary',
         description => "it says \"status\": \"pending\" in its text\n" },
  4 => { subject => 'no date',         status => 'pending' },
);
my $json = JSON::PP->new->utf8->canonical;
put("store/$_.json", $json->encode($task{$_})) for sort keys %task;
$ENV{PCL_TASK_STORE} = $store;
like(run('fields'), qr/4 files, 2 closed, 2 open; the open IN silent wrongs: 1 ordinary, 0 rare.*^frequency\t2\t2\t50\.0$/ms, 'fields: the counts, and how many files lack a field');
my $flow = run('bugflow');
like($flow, qr/^2026-W02\t2026-01-11\t3\t1\t0\.33\t3$/m, 'bugflow: the first week (three filed, the ctime date read; one closed; the undated one counts as open)');
like($flow, qr/^2026-W03\t2026-01-18\t0\t1\t\t2$/m, 'bugflow: the second week');
like($flow, qr/^2026-W03\t0\t0\t1\t0\t1\t0$/m, 'bugflow: the silent wrongs, ordinary and rare apart');

# Found per fixed: the frequency comes from the store.
put("$rec/found-fixed.tsv", "# header\n1\tfound\tb1\tscoping\n2\tfound\tb1\tscoping\n3\tfixed\tb1\ttooling\n4\tfixed\tb2\tscoping\n");
my $ratio = run('ratio');
like($ratio, qr/^all rows\t2\t2\t1\.00$/m, 'ratio: all rows');
like($ratio, qr/^without tooling\t1\t2\t2\.00$/m, 'ratio: tooling taken out of both sides');
like($ratio, qr/^frequency rare\t0\t1\t$/m, 'ratio: no quotient over zero fixed');

# Causes: three distributions fail; #7 holds two of them, one of which has a listed row as well.
put('baselines/cpanr-causes.tsv', join('', "# h\n", map { "cpanr/$_\n" }
  "A/t/1.t\tDIFF\t1\tLOUD\t#7 -- x", "A/t/2.t\tDIFF\t1\tLOUD\tNS:ns-xs -- y", "B/t/1.t\tDIFF\t1\tLOUD\t#7 -- x", "C/t/1.t\tDIFF\t1\tLOUD\tNS:ns-xs -- y"));
my $causes = run('causes');
like($causes, qr/^cpanr\tdistribution\t3\t2\t0\t100\.0/m, 'causes: distributions, keys, keys of one distribution');
like($causes, qr/^cpanr\t135\t\t3\t2\t1\t0\t99\.3$/m, 'causes: a distribution with a task key is ours, one with listed keys only is listed');

put("$rec/bench.tsv", "# h\nfast\t0.2\t0.2\t0.2\t0.1\t0.1\t0.9\nslow\t0.1\t0.1\t0.1\t0.7\t0.6\t0.8\n");
put("$rec/firstrun.tsv", "# h\nhello\t0.3\t0.1\t0.2\t50\t52\t51\n");
my $bench = run('bench');
like($bench, qr/^faster than perl \(< 1x\)\t1\t50\.0\tfast 0\.50$/m, 'bench: the median of the rounds, not the mean');
like($bench, qr/^beyond 5x\t1\t50\.0\tslow 7\.00$/m, 'bench: the last band');
like($bench, qr/^hello\t0\.2\t51$/m, 'bench: the first runs');

# The host's shape: a family's rule comes from the inventory's text; a name the emitted programs never use counts as a name only.
put('docs/ir-op-inventory.tsv', "# h\nname\tkind\tfamily\tlambda_list\tctx\np-a\tmacro\tone\t()\tany\np-b\tmacro\tone\t()\tUNCLASSIFIED\np-c\tmacro\ttwo\t()\tUNCLASSIFIED\np-d\tmacro\tthree\t()\tUNCLASSIFIED\n");
put('docs/ir-op-inventory.md', "## one (2)\n\nir-spec §10 row **one** — adds\n\n## two (1)\n\nir-spec §10 row **two** — each expands to exactly the form it replaced\n\n## three (1)\n\n*No ir-spec §10 row.*  things — ir-spec §6\n");
put("$rec/ir-emitted.tsv", "# h\nPOP\tx\t4\t0\t9\t5\t2\t1\t2\t1\nHEAD\tp-a\t6\t2\t0\t0\t0\t0\nHEAD\tp-c\t1\t1\t1\t1\t0\t0\nHEAD\tblock\t3\t1\t0\t0\t0\t0\n");
put("$rec/seam-census.md", "Totals: **100 expressions** through the one generator, **7 seam statements** (v1).\n\n| 5 | `Include:use` |\n| 2 | `Plain` |\n");
my $host = run('hostshape');
like($host, qr/^x\t4\t0\t9\t5\t2\t1\t2\t50\.0\t1\t25\.0$/m, 'hostshape: the text pieces of a population');
like($host, qr/^a meaning row in ir-spec 10\t2\t1\t6\t75\.0$/m, 'hostshape: names, names met, occurrences of a family with a meaning row');
like($host, qr/^an ir-spec 10 row that defines it by its Lisp expansion\t1\t1\t2\t25\.0$/m, 'hostshape: a row that defines by expansion is told apart');
like($host, qr/7 beside 100 expressions.*^Include:use\t5$/ms, 'hostshape: the seam census');

like(run('bounds'), qr/no recorded file .*bounds\.tsv/, 'a missing recorded file is an error, not an empty table');
like(run('nonsense'), qr/no table 'nonsense'/, 'an unknown table is named');
done_testing();
