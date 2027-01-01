#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# tools/review-calendar.pl on a FIXTURE repository (batch s553k): git init in
# a temp dir, a few commits, a fixture table.  Each computed trigger is read
# below, at and over its threshold; then --due, --check, grace, --done, an
# absent instrument, a broken row, and a tree without its history.
#   prove tools/t/review-calendar.t
use strict;
use warnings;
use Test::More;
use File::Basename qw(dirname);
use File::Path qw(make_path);
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use JSON::PP;

my $tool = "$RealBin/../review-calendar.pl";
my $tmp  = tempdir(CLEANUP => 1);
my $repo = "$tmp/a repo";
my $TSV  = 'baselines/review-calendar.tsv';

delete @ENV{qw(GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE)};
@ENV{qw(GIT_CONFIG_GLOBAL GIT_CONFIG_NOSYSTEM)} = ('/dev/null', 1);
@ENV{map { ("GIT_$_\_NAME", "GIT_$_\_EMAIL") } qw(AUTHOR COMMITTER)} = ('fixture', 'fixture@example.invalid') x 2;
$ENV{PCL_ROOT}       = $repo;
$ENV{PCL_TASK_STORE} = "$repo/dot-claude-in-home-dir/tasks/pcl";

sub put {
  my ($path, $text) = @_;
  make_path(dirname("$repo/$path"));
  open my $fh, '>:raw', "$repo/$path" or die "$path: $!";
  print $fh $text;
  close $fh;
}
sub get { my ($path) = @_; open my $fh, '<:raw', "$repo/$path" or die "$path: $!"; local $/; return <$fh> }
sub git { my $out = qx{git -C "$repo" @_ 2>&1}; die "git @_: $out" if $?; chomp $out; return $out }
sub commit { my ($subject) = @_; git('add -A'); git(qq{commit -q --allow-empty -m "$subject"}); return git('rev-parse --short=8 HEAD') }
# (exit status, output) of the tool
sub tool { my $out = qx{$^X "$tool" @_ 2>&1}; return ($? >> 8, $out) }
sub row {
  my ($slug, $trigger, $threshold, $last, %o) = @_;
  return join("\t", $slug, "what $slug", $o{kind} // 'instrument', $trigger, $threshold, $last, $o{grace} // '-', $o{where} // 'docs/a.md') . "\n";
}
sub table { put($TSV, join '', "# a head comment\n", @_) }
# the line the table prints for a slug
sub line_of { my ($out, $slug) = @_; return ($out =~ /^(\S+ +\Q$slug\E .*)$/m)[0] // '(no line)' }

# ── the fixture: three merges, sessions up to s12 written s112 ──────────────
make_path($repo);
git('init -q -b main');
put('cl/pcl-runtime.lisp', "x\n");
put('docs/a.md', "a\n");
put('docs/DECIDED.md', "## s109 (x)\n## s1202 (a batch named after a task)\n");
put('docs/session-log.md', "# log\n\n## Session s110b (agent)\n\n## Session 90 (old spelling)\n");
put('Pl/One.pm', "1\n" x 10);
put('Pl/Two.pm', "1\n" x 10);
my $c1 = commit('s109a merged = MAIN-READY-41');
put('Pl/One.pm', "1\n" x 10 . "2\n" x 6);
put('Pl/Two.pm', "1\n" x 5);
my $c2 = commit('a fix');
my $c3 = commit('s110: MAIN-READY-42 records');
my $c4 = commit('MAIN-READY-43: the history row of a run on MAIN-READY-42');

# ── the current session ─────────────────────────────────────────────────────
table(row('s', 'sessions', 4, 's109'));
my ($rc, $out) = tool();
is($rc, 0, 'the table prints') or diag($out);
like($out, qr/^REVIEW-CALENDAR: 0 due, 0 soon of 1 -- session s110, MAIN-READY-43$/m,
     'the current session is the highest heading of the two files (three digits: s1202 is a batch); the merge is the highest number');
put('briefs-and-rules-for-claude-subagents/s112/PAUSE-s112.md', "notes\n");
put('briefs-and-rules-for-claude-subagents/s113/s113a-prompt.md', "a brief written ahead\n");
($rc, $out) = tool();
like($out, qr/session s112,/, 'a session counts from its running notes, not from a brief written ahead');

# ── sessions, merges, lines: below, soon, at, over ──────────────────────────
table(row('s-ok', 'sessions', 5, 's110'), row('s-soon', 'sessions', 4, 's109'), row('s-due', 'sessions', 2, 's110'), row('s-over', 'sessions', 1, 's109'),
      row('m-ok', 'merges', 3, "s109 $c1"), row('m-due', 'merges', 2, "s109 $c1"), row('m-one', 'merges', 1, "s110 $c3"), row('m-zero', 'merges', 1, "s112 $c4"),
      row('l-ok', 'lines Pl/*.pm', 20, "s109 $c1"), row('l-due', 'lines Pl/*.pm', 11, "s109 $c1"), row('l-over', 'lines Pl/One.pm', 3, "s109 $c1"),
      row('l-excl', 'lines Pl/*.pm :(exclude)Pl/One.pm', 5, "s109 $c1"));
($rc, $out) = tool();
like(line_of($out, 's-ok'),   qr/^ok .* 2 of 5 sessions; last s110; docs\/a\.md$/, 'sessions: below');
like(line_of($out, 's-soon'), qr/^SOON .* 3 of 4 sessions/, 'sessions: at 75 %');
like(line_of($out, 's-due'),  qr/^DUE .* 2 of 2 sessions/,  'sessions: at the threshold');
like(line_of($out, 's-over'), qr/^DUE .* 3 of 1 sessions/,  'sessions: over');
like(line_of($out, 'm-ok'),   qr/^ok .* 2 of 3 merges/,     'merges: below (the numbers, not the commits)');
like(line_of($out, 'm-due'),  qr/^DUE .* 2 of 2 merges/,    'merges: at');
like(line_of($out, 'm-one'),  qr/^DUE .* 1 of 1 merges/,    'merges: one since');
like(line_of($out, 'm-zero'), qr/^ok .* 0 of 1 merges/,     'merges: none since HEAD');
like(line_of($out, 'l-ok'),   qr/^ok .* 11 of 20 lines/,    'lines: added + removed, below');
like(line_of($out, 'l-due'),  qr/^DUE .* 11 of 11 lines/,   'lines: at');
like(line_of($out, 'l-over'), qr/^DUE .* 6 of 3 lines/,     'lines: over, one path');
like(line_of($out, 'l-excl'), qr/^DUE .* 5 of 5 lines/,     'lines: an excluded path');
like($out, qr/^REVIEW-CALENDAR: 7 due, 1 soon of 12 /m, 'the steering line counts them');
like($out, qr/\ADUE +s-over .*\nDUE +l-over .*\n/, 'DUE first, the most overdue first');
is((tool('--due'))[1], join('', map { "$_\n" } qw(s-over l-over s-due m-due m-one l-due l-excl)), '--due prints the DUE slugs only');

# ── --check: twice the threshold; grace ─────────────────────────────────────
($rc, $out) = tool('--check');
is($rc, 1, '--check fails on a row at twice its threshold');
is(join(' ', $out =~ /^OVERDUE (\S+):/mg), 's-over l-over', '... and names those rows only (a DUE row does not fail it)');
table(row('s', 'sessions', 1, 's109', grace => 's112 decided later'), row('t', 'sessions', 2, 's109'));
($rc, $out) = tool('--check');
is($rc, 0, '--check: a grace holds up to and including its session') or diag($out);
like($out, qr/^GRACE s: 3 of 1 sessions -- s112 decided later$/m, '... and is printed');
like(line_of((tool())[1], 's'), qr/^DUE .*\[grace s112 decided later\]$/, 'a graced row is DUE in the table all the same');
table(row('s', 'sessions', 1, 's109', grace => 's111 decided later'));
is((tool('--check'))[0], 1, '--check: a grace of an earlier session has ended');

# ── history ─────────────────────────────────────────────────────────────────
put('baselines/x-history.tsv', "# head\nD1\t$c1\tg\nD2\t$c3\tg\n");
put('baselines/y-history.tsv', "D1\tdeadbeef\tg\n");
commit('a run recorded in a worktree the rebase left behind');
commit('MAIN-READY-44');
table(row('h-at', 'history baselines/x-history.tsv', 2, '-'), row('h-under', 'history baselines/x-history.tsv', 3, '-'), row('h-over', 'history baselines/x-history.tsv', 1, '-'),
      row('h-lost', 'history baselines/y-history.tsv', 1, '-'), row('h-none', 'history baselines/z-history.tsv', 1, '-'));
($rc, $out) = tool();
like(line_of($out, 'h-at'),    qr/^DUE .* 2 of 2 merges; last run $c3;/, 'history: the newest row, at');
like(line_of($out, 'h-under'), qr/^ok .* 2 of 3 merges/,  'history: below');
like(line_of($out, 'h-over'),  qr/^DUE .* 2 of 1 merges/, 'history: over');
like(line_of($out, 'h-lost'),  qr/^DUE .* 1 of 1 merges; last run deadbeef;/, 'history: a sha that is gone is dated by the commit that recorded the row');
like(line_of($out, 'h-none'),  qr/^n\/a .* instrument not present/, 'history: no such table yet');
is(join(' ', (tool('--check'))[1] =~ /^OVERDUE (\S+):/mg), 'h-over', 'history: --check');

# the merge gate (#9060): the run is on the batch's code tip, which knows the
# merge before; the commit that records the row is the one that names the merge
my $tip = commit('s112x: the code of a batch');
put('baselines/gate-history.tsv', "D1\t$c1\tg\nD3\t$tip\tg\n");
commit('MAIN-READY-45: the Rosetta history row');
# a sample measured on 44 and recorded when main is at 46
put('baselines/stale-history.tsv', "D4\t$tip\tg\n");
commit('MAIN-READY-46: a sample of the round, its history row');
table(row('h-gate', 'history baselines/gate-history.tsv', 1, '-'), row('h-stale', 'history baselines/stale-history.tsv', 9, '-'));
($rc, $out) = tool();
like(line_of($out, 'h-gate'),  qr/^DUE .* 1 of 1 merges; last run $tip;/, 'history: the merge gate\'s row is of the merge its commit names (45), one merge ago');
like(line_of($out, 'h-stale'), qr/^ok .* 2 of 9 merges; last run $tip;/,  'history: a run on an older merge recorded later stays as old as its sha');
git('checkout -q --detach HEAD~1');
like(line_of((tool())[1], 'h-gate'), qr/^ok .* 0 of 1 merges; last run $tip;/, 'history: right after the merge the gate\'s row is not due');
git('checkout -q -f main');

# ONE gate for several merges (#9182): main stood at 46, the numbers 47 .. 49
# were never on it alone, and the gate's two rows are recorded by commits named
# 50, whichever of the two comes first
$tip = commit('s112y: the code of the last of four batches');
put('baselines/four-history.tsv', "D5\t$tip\tg\n");
commit('MAIN-READY-50: the Rosetta history row');
put('baselines/four-b-history.tsv', "D5\t$tip\tg\n");
my $c50 = commit('MAIN-READY-50: the everyday history row');
# the same numbers, but one of them was on main before the row was recorded
put('baselines/late-history.tsv', "D6\t$c50\tg\n");
commit('s112 merged = MAIN-READY-51');
commit('MAIN-READY-53: a row that was run on 50');
git('checkout -q --detach HEAD~2');
table(row('h-four', 'history baselines/four-history.tsv', 1, '-'), row('h-four-b', 'history baselines/four-b-history.tsv', 1, '-'));
($rc, $out) = tool();
like(line_of($out, 'h-four'),   qr/^ok .* 0 of 1 merges; last run $tip;/, 'history: one gate for four merges, its row is of the last of them');
like(line_of($out, 'h-four-b'), qr/^ok .* 0 of 1 merges; last run $tip;/, 'history: ... and so is the second row of that gate, run on the same tip');
git('checkout -q -f main');
put('baselines/late-history.tsv', "D7\t$c50\tg\n");
commit('MAIN-READY-53: the row again');
table(row('h-late', 'history baselines/late-history.tsv', 9, '-'));
like(line_of((tool())[1], 'h-late'), qr/^ok .* 3 of 9 merges; last run $c50;/, 'history: a number between them was on main: the run stays as old as its sha');

# ── cluster, an absent instrument, event, never dated ───────────────────────
my @c = (row('c', 'cluster', 1, '-'), row('w', 'sessions', 1, 's109', where => 'docs/a.md; ?tools/not-built-yet --quick'),
         row('e', 'event before a tag', '-', '-'), row('u', 'sessions', 1, 'unknown'));
table(@c);
($rc, $out) = tool();
is($rc, 0, 'an absent instrument never dies');
like(line_of($out, 'c'), qr/^n\/a .* instrument not present/, 'cluster: tools/task-triage.pl is absent');
like(line_of($out, 'w'), qr/^n\/a .* instrument not present \(tools\/not-built-yet\)/, 'a `?path` that is not there yet');
like(line_of($out, 'u'), qr/^n\/a .* never dated/, 'an unknown `last` is said, not guessed');
like($out, qr/^REVIEW-CALENDAR: 0 due, 0 soon of 3 .*\n\nNOT COMPUTED.*\n  before a tag: what e -- docs\/a\.md$/m, 'an event is a reminder under the table and not in the count');
is((tool('--check'))[0], 0, '... and none of them fails --check');
put('tools/task-triage.pl', "print qq{TRIAGE\\n};\n");
like(line_of((tool())[1], 'c'), qr/^n\/a .* instrument not present/, 'cluster: the tool without its --mechanisms option');
put('tools/task-triage.pl', <<'STUB');
die "stub: @ARGV\n" if "@ARGV" ne '--mechanisms';
print "STRUCTURAL-CANDIDATE: at least 2 of -- stock\nSTRUCTURAL-CANDIDATE places: stock (31 open)\nSTRUCTURAL-CANDIDATE first-run: ratio\n";
STUB
my $json = JSON::PP->new->utf8->canonical;
my $task = sub { my ($id, %f) = @_; put("dot-claude-in-home-dir/tasks/pcl/$id.json", $json->encode({ id => $id, status => 'pending', @{[%f]} })) };
$task->(1, mechanism => 'design', subject => 'the places mechanism, one design', description => '');
$task->(2, mechanism => 'design', subject => 'first-run-from-text', description => 'not the slug itself');
$task->(3, mechanism => 'design', subject => 'first-run', description => '', status => 'completed');
$task->(4, mechanism => 'first-run', subject => 'first-run', description => '');
like(line_of((tool())[1], 'c'), qr/^DUE .* 1 of 1 flagged clusters without a design task: first-run;/,
     'cluster: a flagged slug that no OPEN design task names');
is((tool('--check'))[0], 0, '--check does not run the cluster instrument');
$task->(5, mechanism => 'design', subject => 'a design', description => "for first-run.\n");
like(line_of((tool())[1], 'c'), qr/^ok .* 0 of 1 flagged clusters without a design task \(2 flagged, each has one\)/, 'cluster: every one in hand');
put('tools/task-triage.pl', "# --mechanisms\ndie qq{no\\n};\n");
like(line_of((tool())[1], 'c'), qr/^BROKEN .* --mechanisms failed/, 'cluster: a failing instrument is not a quiet zero');

# ── broken rows ─────────────────────────────────────────────────────────────
for my $b ([ 'a `where` file that does not exist', row('b', 'sessions', 1, 's112', where => 'docs/gone.md'), qr/docs\/gone\.md/ ],
           [ 'a commit that is not in this history', row('b', 'merges', 1, 's112 deadbeef'), qr/not in this history/ ],
           [ 'a commit missing where the trigger needs it', row('b', 'merges', 1, 's112'), qr/names no commit/ ],
           [ 'an unknown trigger', row('b', 'days', 1, 's112'), qr/trigger 'days'/ ],
           [ 'a path that matches nothing', row('b', 'lines Pl/Gone.pm', 1, "s112 $c1"), qr/no file matches Pl\/Gone\.pm/ ],
           [ 'a threshold of nothing', row('b', 'sessions', 0, 's112'), qr/threshold '0'/ ],
           [ 'an unknown kind', row('b', 'sessions', 1, 's112', kind => 'x'), qr/kind 'x'/ ]) {
  my ($what, $line, $re) = @$b;
  table($line);
  ($rc, $out) = tool('--check');
  ok($rc == 1 && $out =~ /^BROKEN b: .*$re/m, "--check fails on $what") or diag($out);
}
put($TSV, "x\ty\n");
isnt((tool())[0], 0, 'a line with the wrong number of columns is refused');

# ── --done ──────────────────────────────────────────────────────────────────
my @before = (row('one', 'sessions', 1, 's109', grace => 's120 why'), row('two', 'merges', 1, "s109 $c1"), row('hist', 'history baselines/x-history.tsv', 1, '-'));
table(@before);
($rc, $out) = tool("--done one --session s112 --commit $c3");
is($rc, 0, '--done') or diag($out);
is(get($TSV), join('', "# a head comment\n", row('one', 'sessions', 1, "s112 $c3"), @before[1, 2]),
   '--done rewrites that row\'s `last`, ends its grace and touches nothing else');
is((tool('--done two --session s112'))[0], 0, '--done without --commit');
like(get($TSV), qr/^two\t.*\ts112 @{[ git('rev-parse --short=8 HEAD') ]}\t/m, '... records HEAD');
my $was = get($TSV);
git('checkout -q --orphan side');
my $side = commit('another history');
git('checkout -q -f main');
put($TSV, $was);
for my $r ([ 'an unknown slug', '--done nope --session s112', qr/no row 'nope' \(the slugs: one two hist\)/ ],
           [ 'a commit that is not an ancestor of HEAD', "--done one --session s112 --commit $side", qr/not an ancestor of HEAD/ ],
           [ 'a commit that is none', '--done one --session s112 --commit feedface', qr/not a commit/ ],
           [ 'a session later than the current one', '--done one --session s999', qr/later than the current session/ ],
           [ 'no session', '--done one', qr/needs --session/ ],
           [ 'a row dated by its history file', '--done hist --session s112', qr/dated by its trigger/ ]) {
  my ($what, $args, $re) = @$r;
  ($rc, $out) = tool($args);
  ok($rc != 0 && $out =~ $re, "--done refuses $what") or diag($out);
}
is(get($TSV), $was, '... and a refusal writes nothing');

# ── no history: said, never guessed, never the checkout around it ───────────
{
  my $inner = "$repo/scratch/extracted";
  make_path($inner);
  system("cp -r '$repo/cl' '$repo/docs' '$repo/baselines' '$repo/briefs-and-rules-for-claude-subagents' '$inner'") == 0 or die 'cp';
  local $ENV{PCL_ROOT} = $inner;
  ($rc, $out) = tool('--check');
  is($rc, 0, 'an extraction inside a checkout: --check passes');
  is(join(' ', $out =~ /^NOT MEASURED (\S+): no git history here/mg), 'two hist', '... and names the rows it could not measure');
}
done_testing();
