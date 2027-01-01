#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# review-calendar.pl -- WHICH STANDING REVIEW OR MEASUREMENT IS DUE, computed
# from the repository (batch s553k; docs/review-calendar.md, and
# docs/method-review-s553.md sections 4 and 9: the duties that end in no merge
# were remembered by hand, and slipped).
#
#   tools/review-calendar.pl            the table, DUE first, then one line
#                                       REVIEW-CALENDAR: N due, M soon of K
#                                       and the reminders no tool can compute
#   tools/review-calendar.pl --due      the DUE slugs only, one per line
#   tools/review-calendar.pl --check    exit 1 when a row is at TWICE its
#                                       threshold or more, or is broken (the
#                                       guard Pl/t/review-calendar-01.t)
#   tools/review-calendar.pl --done SLUG --session sNNN [--commit SHA]
#                                       a review has landed: rewrite the row's
#                                       `last` (SHA = the commit it MEASURED,
#                                       default HEAD) and end its grace
#
# The rows are baselines/review-calendar.tsv; its head comment explains the
# columns and the triggers.  A trigger reads the repository, NEVER THE CLOCK:
# a gate that fails because a day passed is wrong, one that fails because
# three sessions were logged or 24,000 lines changed is right.
#
# THE CURRENT SESSION is the highest sNNN among the `## Session sNNN` headings
# of docs/session-log.md, the `## sNNN` headings of docs/DECIDED.md and the
# running notes briefs-and-rules-for-claude-subagents/sNNN/PAUSE-sNNN.md (the
# notes are a session's first file, its headings come with its first merge).
# Three digits in a heading: `s1202` and its like are batches named after a task.
#
# A MERGE is a MAIN-READY number: the highest N any commit subject reachable
# from a commit names.  A merge without a number (tools, docs) is not counted.
#
# Without the history (an extraction, a shallow clone) a row that needs it is
# n/a and the tool says so; it never guesses.

use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin/lib";
use Cwd ();
use File::Glob qw(bsd_glob);
use PCLPaths;
use PCLTriage ();

my $root  = PCLPaths::root($FindBin::Bin);
my $TABLE = "$root/baselines/review-calendar.tsv";
my @COLS  = qw(slug what kind trigger threshold last grace where);
my %KIND  = map { $_ => 1 } qw(review instrument duty);
my $NOTES = 'briefs-and-rules-for-claude-subagents';
# What a path in a `where` cell starts with.
my $TOPS  = qr{(?:\.github|Pl|baselines|briefs-and-rules-for-claude-subagents|cl|docs|dot-claude-in-home-dir|lib|tools|vendor)/};

my ($mode, %opt) = ('table');
while (@ARGV) {
    my $a = shift @ARGV;
    if ($a eq '--due' || $a eq '--check') { $mode = substr $a, 2 }
    elsif ($a =~ /^--(done|session|commit)\z/) {
        my $o = $1;
        $opt{$o} = shift @ARGV;
        usage("--$o takes a value") if !defined $opt{$o};
        $mode = 'done' if $o eq 'done';
    }
    else { usage("unknown argument '$a'") }
}
usage('--session and --commit go with --done') if $mode ne 'done' && (defined $opt{session} || defined $opt{commit});

sub usage {
    die "review-calendar.pl: $_[0]\n"
      . "usage: tools/review-calendar.pl [--due | --check | --done SLUG --session sNNN [--commit SHA]]\n";
}

# ── git, always this tree's ─────────────────────────────────────────────────
# GIT_DIR of a calling hook would answer for another tree.
delete @ENV{qw(GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE)};

# (exit status, output); never through a shell.
sub git {
    my (@cmd) = @_;
    my $pid = open my $fh, '-|';
    die "review-calendar.pl: fork: $!\n" if !defined $pid;
    if (!$pid) {
        open STDERR, '>', '/dev/null';
        exec 'git', '-C', $root, @cmd or exit 127;
    }
    my $out = do { local $/; <$fh> } // '';
    close $fh;
    return ($?, $out);
}

# Why the history cannot be read, or ''.
my $no_history = do {
    my ($rc, $top) = git('rev-parse', '--show-toplevel');
    chomp $top;
    my ($rc2, $shallow) = git('rev-parse', '--is-shallow-repository');
    # an extraction INSIDE a checkout answers with the checkout around it
      $rc || (Cwd::abs_path($top) // '') ne (Cwd::abs_path($root) // '') ? 'no git history here'
    : $shallow =~ /true/                                                 ? 'a shallow clone'
    :                                                                      '';
};

# The history of HEAD in ONE read (a second per ten rows otherwise): per
# commit the highest MAIN-READY number its subject or an ancestor's names.
my (%merge_at, %by_prefix);
sub load_history {
    return if %merge_at;
    my ($rc, $out) = git('log', '--topo-order', '--reverse', '--format=%H %P%x09%s', 'HEAD');
    die "review-calendar.pl: git log failed\n" if $rc;
    for (split /\n/, $out) {
        my ($ids, $subject) = split /\t/, $_, 2;
        my ($id, @parent) = split ' ', $ids;
        my ($max) = sort { $b <=> $a } 0, (map { $merge_at{$_} // 0 } @parent), ($subject // '') =~ /MAIN-READY-(\d+)/g;
        $merge_at{$id} = $max;
        push @{ $by_prefix{ substr $id, 0, 7 } }, $id;
        $merge_at{HEAD} = $max;    # --reverse: HEAD comes last
    }
}

# The full id of an ancestor of HEAD, or undef.
sub ancestor {
    my ($sha) = @_;
    load_history();
    my @hit = grep { index($_, $sha) == 0 } @{ $by_prefix{ substr $sha, 0, 7 } || [] };
    return @hit == 1 ? $hit[0] : undef;
}

sub merge_number { my ($id) = @_; load_history(); return $merge_at{$id} }

# ── the current session ─────────────────────────────────────────────────────
my $session_now;
sub current_session {
    if (!defined $session_now) {
        my @n = map { m{/s(\d+)/PAUSE-s\1\.md\z} ? $1 : () } bsd_glob "$root/$NOTES/s*/PAUSE-s*.md";
        for ([ 'docs/session-log.md', qr/^## Session s?(\d{3})(?!\d)/ ], [ 'docs/DECIDED.md', qr/^## s(\d{3})(?!\d)/ ]) {
            my ($file, $re) = @$_;
            open my $fh, '<:raw', "$root/$file" or next;
            while (<$fh>) { push @n, $1 if /$re/ }
            close $fh;
        }
        ($session_now) = sort { $b <=> $a } @n;
        die "review-calendar.pl: no session heading in docs/session-log.md or docs/DECIDED.md\n" if !defined $session_now;
    }
    return $session_now;
}

# ── the table ───────────────────────────────────────────────────────────────
sub read_table {
    open my $fh, '<:raw', $TABLE or die "review-calendar.pl: $TABLE: $!\n";
    my @lines = <$fh>;
    close $fh;
    my (@rows, %seen);
    for my $i (0 .. $#lines) {
        next if $lines[$i] =~ /^#/ || $lines[$i] !~ /\S/;
        (my $l = $lines[$i]) =~ s/\r?\n\z//;
        my @f = split /\t/, $l, -1;
        die sprintf("review-calendar.pl: %s line %d: %d columns, %d expected (%s)\n",
                    $TABLE, $i + 1, scalar @f, scalar @COLS, join ' ', @COLS) if @f != @COLS;
        my %r = (line => $i);
        @r{@COLS} = @f;
        die "review-calendar.pl: the slug '$r{slug}' is in the table twice\n" if $seen{ $r{slug} }++;
        push @rows, \%r;
    }
    return (\@lines, \@rows);
}

# A broken row is a row nobody can trust: said on the row, and --check fails.
sub broken { my ($why) = @_; return (status => 'BROKEN', text => $why) }
sub na     { my ($why) = @_; return (status => 'n/a',    text => $why) }
sub commas { my ($n) = @_; 1 while $n =~ s/^(\d+)(\d{3})/$1,$2/; return $n }

sub measured {
    my ($r, $have, $unit, $note) = @_;
    my $ratio = $have / $r->{threshold};
    return (status => $ratio >= 1 ? 'DUE' : $ratio >= 0.75 ? 'SOON' : 'ok', ratio => $ratio,
            text => commas($have) . ' of ' . commas($r->{threshold}) . " $unit" . ($note // ''));
}

# The paths a `where` cell names: [ path, expected-only? ].  `?path` is a file
# another batch builds: its row is n/a until the file is there.
sub where_paths {
    my ($where) = @_;
    return map { m{^(\?)?($TOPS\S+?)[.,;:)]*\z} ? [ $2, $1 ] : () } split /[\s`(]+/, $where;
}

# The commit of a row's `last`, or the reason it has none that can be used.
sub last_commit {
    my ($r) = @_;
    my $sha = $r->{last} =~ /^s\d+ ([0-9a-f]{7,40})\z/ ? $1 : undef;
    return (undef, "`last` ($r->{last}) names no commit and the trigger needs one") if !defined $sha;
    return (undef, "the commit of `last`, $sha, is not in this history")            if !defined ancestor($sha);
    return (ancestor($sha));
}

sub measure {
    my ($r, $check) = @_;
    return broken("kind '$r->{kind}' (legal: review, instrument, duty)") if !$KIND{ $r->{kind} };
    return broken("grace '$r->{grace}' (legal: - or sNNN REASON)") if $r->{grace} !~ /^(?:-|s\d+ \S.*)\z/;
    for my $p (where_paths($r->{where})) {
        next if -e "$root/$p->[0]";
        return na("instrument not present ($p->[0])") if $p->[1];
        return broken("`where` names a file that does not exist: $p->[0]");
    }
    my ($t, @arg) = split ' ', $r->{trigger};
    $t //= '';
    return (status => 'event', text => join ' ', @arg) if $t eq 'event';
    return broken("the threshold '$r->{threshold}' is not a positive number") if $r->{threshold} !~ /^[1-9]\d*\z/;
    return measure_history($r, @arg)        if $t eq 'history';
    return $check ? na('not read by --check') : measure_cluster($r) if $t eq 'cluster';
    return broken("trigger '$t' (legal: sessions, merges, lines, history, cluster, event)") if $t !~ /^(?:sessions|merges|lines)\z/;

    return na('never dated: `last` is unknown') if $r->{last} eq 'unknown';
    return broken("`last` is '$r->{last}' (legal: sNNN [SHA], unknown)") if $r->{last} !~ /^s(\d+)(?: [0-9a-f]{7,40})?\z/;
    return measured($r, current_session() - $1, 'sessions') if $t eq 'sessions';

    return na($no_history) if $no_history;
    my ($sha, $why) = last_commit($r);
    return broken($why) if !defined $sha;
    return measured($r, merge_number('HEAD') - merge_number($sha), 'merges') if $t eq 'merges';

    return broken('trigger lines names no path') if !@arg;
    for my $p (@arg) {
        # a path that matches nothing any more (a rename) would count 0 for ever
        (my $bare = $p) =~ s/^:\(exclude\)//;
        my @there = grep { -e } bsd_glob "$root/$bare";
        return broken("trigger lines: no file matches $bare") if !@there;
    }
    my ($rc, $stat) = git('diff', '--shortstat', $sha, 'HEAD', '--', @arg);
    return broken("git diff $sha HEAD failed") if $rc;
    my $n = 0;
    $n += $1 while $stat =~ /(\d+) (?:insertion|deletion)/g;
    return measured($r, $n, 'lines');
}

# The newest row of a history table: DATE <TAB> SHA <TAB> ...  A row recorded
# in a batch's worktree names a sha the rebase left behind: then the commit
# that brought the row in stands for it.  The merge gate measures a batch's code
# tip, whose history knows the merge BEFORE, and records the row in the commit
# `MAIN-READY-N: ...` (#9060): that N is the run's, but only when no commit
# between the two names a number in between -- one gate may carry several merges
# at once (#9182), while a run on an older merge recorded later stays as old as
# its sha.
sub measure_history {
    my ($r, @arg) = @_;
    return broken('trigger history takes one file') if @arg != 1;
    my $file = $arg[0];
    return na("instrument not present ($file)") if !-e "$root/$file";
    open my $fh, '<:raw', "$root/$file" or return broken("$file: $!");
    my $newest;
    while (<$fh>) { $newest = $_ if /\S/ && !/^#/ }
    close $fh;
    return na("no run recorded in $file") if !defined $newest;
    my ($date, $sha) = split /\t/, $newest;
    return broken("the newest row of $file names no sha") if !defined $sha || $sha !~ /^[0-9a-f]{7,40}\z/;
    return na($no_history) if $no_history;
    my $at = ancestor($sha);
    my (undef, $in) = git('log', '--reverse', '--format=%H%x09%s', "-S$date\t$sha", '--', $file);
    my ($by, $subject) = $in =~ /^(\w+)\t(.*)/;
    my $run = merge_number($at // $by // 'HEAD');    # HEAD: a row not committed yet
    if (defined $at && ($subject // '') =~ /^MAIN-READY-(\d+):/ && $1 > $run) {
        my $n = $1;
        my (undef, $between) = git('log', '--format=%s', "$at..$by^");
        $run = $n if !grep { $_ > $run && $_ < $n } $between =~ /MAIN-READY-(\d+)/g;
    }
    return (measured($r, merge_number('HEAD') - $run, 'merges'), last => "run $sha");
}

# tools/task-triage.pl --mechanisms prints `STRUCTURAL-CANDIDATE SLUG: WHY` per
# flagged cluster (batch s553m); one that an open `design` task names is in hand.
sub measure_cluster {
    my ($r) = @_;
    my $tool = "$root/tools/task-triage.pl";
    my $src  = '';
    if (open my $fh, '<:raw', $tool) { local $/; $src = <$fh> }
    return na('instrument not present (tools/task-triage.pl --mechanisms)') if $src !~ /--mechanisms/;
    my $pid = open my $fh, '-|', $^X, $tool, '--mechanisms' or return broken("$tool: $!");
    my @out = <$fh>;
    close $fh;
    return broken("tools/task-triage.pl --mechanisms failed (status $?)") if $?;
    my @flagged = map { /^STRUCTURAL-CANDIDATE\s+([a-z0-9][a-z0-9-]*)\s*:/ ? $1 : () } @out;
    my %design = map { $_ => 1 } @flagged ? designed(@flagged) : ();
    my @open = grep { !$design{$_} } @flagged;
    return measured($r, scalar @open, 'flagged clusters without a design task',
                    @open ? ': ' . join(' ', @open) : @flagged ? ' (' . @flagged . ' flagged, each has one)' : '');
}

# Which of these slugs an OPEN task of mechanism `design` names.
sub designed {
    my (@slug) = @_;
    require JSON::PP;
    my $store = PCLTriage->can('default_store') ? PCLTriage::default_store($root)
              : $ENV{PCL_TASK_STORE} // "$root/dot-claude-in-home-dir/tasks/pcl";
    my %hit;
    for my $f (bsd_glob("$store/*.json")) {
        open my $fh, '<:raw', $f or next;
        my $raw = do { local $/; <$fh> };
        close $fh;
        next if $raw !~ /"mechanism"\s*:\s*"design"/;    # decoding all 2,600 takes 13 s
        my $t = eval { JSON::PP->new->utf8->decode($raw) } or next;
        next if ($t->{mechanism} // '') ne 'design' || ($t->{status} // '') =~ /^(?:completed|done)\z/;
        my $text = join ' ', $t->{subject} // '', $t->{description} // '';
        for my $s (@slug) { $hit{$s} = 1 if $text =~ /(?<![\w-])\Q$s\E(?![\w-])/ }
    }
    return keys %hit;
}

sub graced { my ($r) = @_; return $r->{grace} =~ /^s(\d+)/ && $1 >= current_session() }

# ── --done ──────────────────────────────────────────────────────────────────
if ($mode eq 'done') {
    my ($lines, $rows) = read_table();
    my ($r) = grep { $_->{slug} eq $opt{done} } @$rows;
    die "review-calendar.pl: no row '$opt{done}' (the slugs: " . join(' ', map { $_->{slug} } @$rows) . ")\n" if !$r;
    die "review-calendar.pl: $r->{slug} is dated by its trigger ($r->{trigger}), not by --done\n"
        if $r->{trigger} =~ /^(?:history|event)\b/;
    usage('--done needs --session sNNN') if !defined $opt{session} || $opt{session} !~ /^s(\d+)\z/;
    die "review-calendar.pl: $opt{session} is later than the current session, s" . current_session() . "\n"
        if $1 > current_session();
    die "review-calendar.pl: a commit cannot be checked: $no_history\n" if $no_history;
    my $c = $opt{commit} // 'HEAD';
    my ($rc, $sha) = git('rev-parse', '--verify', '--short=8', '--end-of-options', "$c^{commit}");
    die "review-calendar.pl: '$c' is not a commit of this repository\n" if $rc;
    $sha = (grep { /^[0-9a-f]+$/ } split /\n/, $sha)[0];
    die "review-calendar.pl: $c is not an ancestor of HEAD\n" if !defined ancestor($sha);

    my $was = $r->{last};
    @$r{qw(last grace)} = ("$opt{session} $sha", '-');
    $lines->[ $r->{line} ] = join("\t", @$r{@COLS}) . "\n";
    open my $fh, '>:raw', "$TABLE.new" or die "review-calendar.pl: $TABLE.new: $!\n";
    print $fh @$lines;
    close $fh or die "review-calendar.pl: $TABLE.new: $!\n";
    rename "$TABLE.new", $TABLE or die "review-calendar.pl: $TABLE: $!\n";
    print "$r->{slug}: last $was -> $r->{last}\n";
    exit 0;
}

# ── the readings ────────────────────────────────────────────────────────────
my (undef, $rows) = read_table();
for my $r (@$rows) { my %m = measure($r, $mode eq 'check'); @$r{ keys %m } = values %m }

if ($mode eq 'check') {
    my $bad = 0;
    for my $r (@$rows) {
        if ($r->{status} eq 'BROKEN') { $bad++; print "BROKEN $r->{slug}: $r->{text}\n" }
        elsif (($r->{ratio} // 0) >= 2) {
            my $g = graced($r);
            $bad++ if !$g;
            print $g ? "GRACE $r->{slug}: $r->{text} -- $r->{grace}\n" : "OVERDUE $r->{slug}: $r->{text}, last $r->{last}\n";
        }
        elsif ($no_history && $r->{text} eq $no_history) { print "NOT MEASURED $r->{slug}: $no_history\n" }
    }
    printf "REVIEW-CALENDAR check: %d of %d rows broken or twice overdue (session s%d)\n", $bad, scalar @$rows, current_session();
    exit($bad ? 1 : 0);
}

my %RANK = (BROKEN => 0, DUE => 1, SOON => 2, ok => 3, 'n/a' => 4);
my @table = sort { $RANK{ $a->{status} } <=> $RANK{ $b->{status} } || ($b->{ratio} // 0) <=> ($a->{ratio} // 0) || $a->{line} <=> $b->{line} }
            grep { $_->{status} ne 'event' } @$rows;
if ($mode eq 'due') { print map { "$_->{slug}\n" } grep { $_->{status} eq 'DUE' } @table; exit 0 }

my ($w) = sort { $b <=> $a } map { length $_->{slug} } @table;
for my $r (@table) {
    printf "%-6s %-*s  %s; last %s; %s%s\n", $r->{status}, $w // 0, $r->{slug}, $r->{text}, $r->{last}, $r->{where},
        graced($r) ? "  [grace $r->{grace}]" : '';
}
my %n;
$n{ $_->{status} }++ for @table;
printf "REVIEW-CALENDAR: %d due, %d soon of %d%s -- session s%d%s\n", $n{DUE} // 0, $n{SOON} // 0, scalar @table,
    ($n{BROKEN} ? ", $n{BROKEN} BROKEN" : ''), current_session(), $no_history ? " ($no_history)" : ', MAIN-READY-' . merge_number('HEAD');
my @event = grep { $_->{status} eq 'event' } @$rows;
print "\nNOT COMPUTED -- do it when it happens:\n" if @event;
printf "  %s: %s -- %s\n", $_->{text}, $_->{what}, $_->{where} for @event;
exit 0;
