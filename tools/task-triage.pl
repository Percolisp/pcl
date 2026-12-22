#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# task-triage.pl -- count the open tasks by their TRIAGE class against
# docs/supported-subset.md (section 7), and print the number exit criterion 1
# asks for: open tasks that are IN the subset and marked silent wrong.
#
#   tools/task-triage.pl                  the counts
#   tools/task-triage.pl --list CLASS     the tasks of one class
#                                         (in | out | tooling | decision | untriaged | in-silent
#                                          | in-silent-ordinary | in-silent-rare
#                                          | silent: every open task marked silent wrong
#                                          | mechanism:SLUG | mechanism:none)
#   tools/task-triage.pl --mechanisms     the open tasks by MECHANISM, the piece of
#                                         PCL that produced the bug: the closed list
#                                         of docs/task-mechanisms.md
#
# A task file carries two fields, written by the reviewing session:
#   "triage"         in | out | tooling | decision
#   "triage_reason"  one line
#
#   in        a bug or gap a program inside the subset can meet (silent wrongs,
#             dropped statements, loud failures, tidy errors, exit status)
#   out       outside the subset or outside the claim: section 4 of the subset
#             file, docs/not-supported.md, speed, message text, warnings, XS,
#             parked work, the board's widening
#   tooling   the project's own machinery: runners, baselines, harness,
#             instruments, structure work no program observes
#   decision  the USER's to rule before it can be IN or OUT
#
# A silent wrong also carries its FREQUENCY (the USER, s543, 2026-11-24;
# docs/supported-subset.md sections 5 and 7), written by whoever files it and
# reviewed by the reviewing session:
#   "frequency"         ordinary | rare
#   "frequency_reason"  one line: the evidence
#   ordinary  a working program meets it without its author doing anything
#             unusual: the shape occurs in a program or module we hold (the
#             board, the everyday corpus, the Rosetta corpus, lib/), or it is
#             an idiom perl's own documentation teaches
#   rare      an unusual spelling, an exotic variable, an experimental
#             feature, a shape known only from a probe or from perl's own
#             tests, or a case where perl itself dies or warns
# A task with NO frequency field counts as ORDINARY: the criterion's number
# can never fall by omission.  Rare silent wrongs stay filed and listed (the
# known divergences: --list in-silent-rare); exit criterion 1 counts the
# ordinary ones.
#
# "Marked silent wrong" is read from the task's TEXT, so a silent wrong whose
# task does not say so is not counted: the label is part of filing one.  The
# text is read by its CURRENT label, not by its history (task #5162): the
# SUBJECT first; then the NEWEST `LABEL:` line of the description -- each
# dated verdict block carries one since s543c (`LABEL: silent ...`, `LABEL:
# loud ...`, `LABEL: ... OUT ...`) -- and only a description with no LABEL
# line is searched whole for SILENT WRONG, as before.  So a task whose history
# says SILENT WRONG above a newer LOUD verdict is not counted.  An open task with no triage field
# is UNTRIAGED and is listed, never guessed.
#
# --mechanisms (task field "mechanism", one slug of docs/task-mechanisms.md; a
# batch writes it when it files a task).  Per slug: the open tasks, split
# silent-ordinary / silent-rare / loud (the other IN tasks) / other (not IN);
# the tasks FILED in each of the last four sessions; the closed ones that carry
# the field; FOUND / FIXED by fix batches, all of them and the last four
# sessions alone.  Ranked by open silent-ordinary, then by open tasks.
#
# FOUND PER FIXED reads the fields first: "fixed_by" names the batch that fixed
# the task, "found_by" the batch that found it.  Only FIX BATCHES count, as in
# task #5740: a finder is one when some task was fixed by it (a census or a
# review of scaling finds without fixing and would only measure its own size).
# Tasks older than the fields are read from the two hand-kept lists
# baselines/where-we-are-s553/found-fixed*.tsv.
#
# STRUCTURAL-CANDIDATE: two of the three conditions below hold, and each flag
# prints which.  One alone flags too much (nine clusters have the stock): see
# %LIMIT.
#
# The store is the LIVE one, ~/.claude/tasks/pcl, also in a git worktree, whose
# own copy is as old as its branch; PCL_TASK_STORE overrides it (the fixture
# tests set it).  A machine without the live store (CI) reads the tree's copy.

use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin/lib";
use PCLPaths;
use PCLTriage qw(silent_marked default_store task_session mechanism_slugs batch_names);
use JSON::PP;

my $root  = PCLPaths::root($FindBin::Bin);
my $store = default_store($root);

# The conditions of STRUCTURAL-CANDIDATE, set by s553m on the data of s553:
#   stock  at least this many open tasks
#   ratio  more found than fixed by the fix batches of the last four sessions,
#          over at least `few` tasks (three found and one fixed is not a ratio)
#   filed  at least this many tasks filed in the last four sessions
my %LIMIT = (stock => 30, few => 8, filed => 6, conditions => 2);

my %CLASS = map { $_ => 1 } qw(in out tooling decision);

my ($list, $mechanisms);
my $vocab = mechanism_slugs($root);
while (@ARGV) {
    my $a = shift @ARGV;
    if ($a eq '--list') {
        $list = shift @ARGV;
        die "task-triage.pl: --list takes in | out | tooling | decision | untriaged | in-silent | in-silent-ordinary | in-silent-rare | silent | mechanism:SLUG | mechanism:none\n"
            if !defined $list || !($CLASS{$list} || $list =~ /^mechanism:/ || $list =~ /^(?:untriaged|in-silent|in-silent-ordinary|in-silent-rare|silent)\z/);
        die "task-triage.pl: '$1' is not a slug of docs/task-mechanisms.md\n"
            if $list =~ /^mechanism:(.*)\z/s && $1 ne 'none' && !$vocab->{$1};
    }
    elsif ($a eq '--mechanisms') { $mechanisms = 1 }
    else {
        die "task-triage.pl: unknown argument '$a'\n";
    }
}

opendir my $dh, $store or die "task-triage.pl: cannot read $store: $!\n";
my @files = sort { $a <=> $b } map { /^(\d+)\.json$/ ? $1 : () } readdir $dh;
closedir $dh;

my (%count, %rows, @bad, %mech, %task);
for my $n (@files) {
    my $file = "$store/$n.json";
    open my $fh, '<:raw', $file or die "task-triage.pl: $file: $!\n";
    my $raw = do { local $/; <$fh> };
    close $fh;
    my $t = eval { JSON::PP->new->utf8->decode($raw) };
    if (!$t) { push @bad, $n; next }
    my $closed = ($t->{status} // '') =~ /^(?:completed|done)$/;
    my $mech = $t->{mechanism} // 'none';
    $task{$n} = { mech => $mech, session => task_session($t), map { ($_ => $t->{$_}) } qw(found_by fixed_by) };
    $mech{$mech}{$closed ? 'closed' : 'open'}++;
    next if $closed;

    my $subject = $t->{subject} // $t->{title} // '';
    $subject =~ s/\s+/ /g;
    my $class = $t->{triage};
    if (defined $class && !$CLASS{$class}) {
        die "task-triage.pl: task $n has triage '$class' (legal: in, out, tooling, decision)\n";
    }
    $class //= 'untriaged';
    my $silent = silent_marked($subject, $t->{description} // '');

    $count{open}++;
    $count{$class}++;
    my $row = [ $n, $subject, $t->{triage_reason} // '' ];
    push @{ $rows{$class} }, $row;
    push @{ $rows{silent} }, $row if $silent;
    push @{ $rows{"mechanism:$mech"} }, [ $n, $subject, $t->{mechanism_reason} // '' ];
    $mech{$mech}{ $class ne 'in' ? 'other' : !$silent ? 'loud' : ($t->{frequency} // 'ordinary') eq 'rare' ? 'rare' : 'ordinary' }++;
    if ($class eq 'in' && $silent) {
        $count{'in-silent'}++;
        push @{ $rows{'in-silent'} }, $row;
        my $freq = $t->{frequency} // 'ordinary';
        die "task-triage.pl: task $n has frequency '$freq' (legal: ordinary, rare)\n"
            if $freq !~ /^(?:ordinary|rare)\z/;
        $count{"in-silent-$freq"}++;
        push @{ $rows{"in-silent-$freq"} },
            [ $n, $subject, $t->{frequency_reason} // '(no frequency field: counted as ordinary)' ];
    }
}

binmode STDOUT, ':encoding(UTF-8)';
if (defined $list) {
    for my $r (@{ $rows{$list} || [] }) {
        printf "#%s\t%s\t%s\n", $r->[0], $r->[2], substr($r->[1], 0, 140);
    }
    exit 0;
}

if ($mechanisms) {
    print_mechanisms();
    print "unreadable task files: @bad\n" if @bad;
    exit 0;
}

printf "TRIAGE: %d open -- in %d, out %d, tooling %d, decision %d, untriaged %d\n",
    map { $count{$_} // 0 } qw(open in out tooling decision untriaged);
printf "IN and marked silent wrong, ORDINARY code (exit criterion 1): %d\n", $count{'in-silent-ordinary'} // 0;
printf "IN and marked silent wrong, rare spelling (known divergences, not counted): %d\n", $count{'in-silent-rare'} // 0;
print "unreadable task files: @bad\n" if @bad;

# ── --mechanisms ─────────────────────────────────────────────────────────

# { id => { found => session, fixed => session } } over the fix batches.
sub found_fixed {
    my %ff;
    my %fixer;
    for my $file (glob "$root/baselines/where-we-are-s553/found-fixed*.tsv") {
        open my $fh, '<', $file or die "task-triage.pl: $file: $!\n";
        while (<$fh>) {
            next if /^#/ || !/\S/;
            chomp;
            my ($id, $role, $batch) = split /\t/;
            die "task-triage.pl: $file line $.: role '$role' (legal: found, fixed)\n" if $role !~ /^(?:found|fixed)\z/;
            # `review` and `round` have no session of their own: the task's.
            $ff{$id}{$role} = $batch =~ /^s(\d+)/ ? $1 : $task{$id} ? $task{$id}{session} : 0;
        }
        close $fh;
    }
    for my $id (keys %task) {
        for my $b (batch_names($task{$id}{fixed_by})) {
            $fixer{$b} = 1;
            ($ff{$id}{fixed}) = $b =~ /^s(\d+)/;
        }
    }
    for my $id (keys %task) {
        for my $b (batch_names($task{$id}{found_by})) {
            ($ff{$id}{found}) = $b =~ /^s(\d+)/ if $fixer{$b};
        }
    }
    return \%ff;
}

sub print_mechanisms {
    my ($now) = sort { $b <=> $a } map { $_->{session} } values %task;
    $now ||= 0;
    my @last = grep { $_ > 0 } $now - 3 .. $now;
    for my $t (values %task) {
        $mech{ $t->{mech} }{"s$t->{session}"}++;
        $mech{ $t->{mech} }{filed}++ if $now && $t->{session} >= $now - 3;
    }
    my $ff = found_fixed();
    for my $id (keys %$ff) {
        next if !$task{$id};
        for my $role (keys %{ $ff->{$id} }) {
            $mech{ $task{$id}{mech} }{$role}++;
            $mech{ $task{$id}{mech} }{"late $role"}++ if $now && $ff->{$id}{$role} >= $now - 3;
        }
    }
    my $z = sub { my ($s, $k) = @_; return $mech{$s}{$k} // 0 };
    my $rank = sub { sort { $z->($b, 'ordinary') <=> $z->($a, 'ordinary') || $z->($b, 'open') <=> $z->($a, 'open') || $a cmp $b } @_ };
    my @cols = (qw(open ordinary rare loud other), (map { "s$_" } @last), 'closed');
    my $fmt = '%-26s' . ('%9s' x 5) . ('%6s' x @last) . '%8s%14s%14s' . "\n";
    my $line = sub {
        my ($name, $s) = @_;
        printf $fmt, $name, (map { $z->($s, $_) } @cols),
            $z->($s, 'found') . ' / ' . $z->($s, 'fixed'), $z->($s, 'late found') . ' / ' . $z->($s, 'late fixed');
    };
    my $head = sub { printf $fmt, $_[0], 'open', 'sil-ord', 'sil-rare', 'loud', 'other', (map { "s$_" } @last), 'closed', 'found/fixed', 'last four' };
    my @bugs = $rank->(grep { $vocab->{$_} && $vocab->{$_} eq 'mechanism' } keys %mech);
    $head->('MECHANISM');
    $line->($_, $_) for @bugs;
    print "\n";
    $head->('NOT A MECHANISM');
    $line->($_, $_) for $rank->(grep { $vocab->{$_} && $vocab->{$_} eq 'class' } keys %mech);
    $line->('(no mechanism)', 'none');
    for my $s (sort grep { $_ ne 'none' && !$vocab->{$_} } keys %mech) {
        $line->("(NOT A SLUG: $s)", $s);
    }

    print "\nSTRUCTURAL-CANDIDATE: at least $LIMIT{conditions} of -- stock: $LIMIT{stock} open tasks; ratio: more found than fixed in the last four sessions, over $LIMIT{few} tasks or more; filed: $LIMIT{filed} filed in the last four sessions\n";
    my $flagged = 0;
    for my $s (@bugs) {
        my ($fo, $fi) = ($z->($s, 'late found'), $z->($s, 'late fixed'));
        my @why;
        push @why, 'stock (' . $z->($s, 'open') . ' open)' if $z->($s, 'open') >= $LIMIT{stock};
        push @why, "ratio ($fo found, $fi fixed)" if $fo + $fi >= $LIMIT{few} && $fo > $fi;
        push @why, 'filed (' . $z->($s, 'filed') . ' filed)' if $z->($s, 'filed') >= $LIMIT{filed};
        next if @why < $LIMIT{conditions};
        $flagged++;
        printf "STRUCTURAL-CANDIDATE %s: %s\n", $s, join(', ', @why);
    }
    print "STRUCTURAL-CANDIDATE: none\n" if !$flagged;
    printf "(no mechanism): %d open tasks\n", $z->('none', 'open');
    return;
}
