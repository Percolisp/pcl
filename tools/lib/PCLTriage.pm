# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package PCLTriage;

# PCLTriage -- the ONE reading of a task's "marked silent wrong" label, shared
# by tools/task-triage.pl (exit criterion 1's count, whose header states the
# rule) and tools/where-we-are.pl (the same count over time); and what else is
# read from the task store in more than one place: where the store is, the
# session a task was filed in, the legal values of its `mechanism` field
# (docs/task-mechanisms.md; Pl/t/verdict-register-01.t checks new tasks).

use strict;
use warnings;
use Exporter 'import';
use JSON::PP;
our @EXPORT_OK = qw(silent_marked default_store task_session mechanism_slugs mechanism_problems batch_names);

# Is the task marked silent wrong by its CURRENT label: the subject first, then
# the newest `LABEL:` line, and only a description with no LABEL line whole.
sub silent_marked {
    my ($subject, $desc) = @_;
    return 1 if $subject =~ /silent[- ]wrong/i;
    my @labels = $desc =~ /^LABEL:[ \t]*(.*)$/mg;
    return $labels[-1] =~ /^silent\b/i ? 1 : 0 if @labels;
    return $desc =~ /SILENT[- ]WRONG/ ? 1 : 0;
}

# The LIVE store, wherever the caller's checkout is: the copy inside a git
# worktree is as old as its branch.  Without one (CI) the tree's copy.
sub default_store {
    my ($root) = @_;
    return $ENV{PCL_TASK_STORE} if defined $ENV{PCL_TASK_STORE};
    my $live = ($ENV{HOME} // '') . '/.claude/tasks/pcl';
    return -d $live ? $live : "$root/dot-claude-in-home-dir/tasks/pcl";
}

# The batch names in a `found_by` / `fixed_by` field: "s553m (a probe)" -> s553m.
# A bare session ("s553 review") names no batch.
sub batch_names {
    my ($text) = @_;
    return ($text // '') =~ /\b(s\d{3}[a-z]{1,2})\b/g;
}

# The number of the session a task was filed in, 0 when its text does not say:
# the first line that says FILED / FOUND / MEASURED sNNN, then `found_by`, then
# the first session the description names.
sub task_session {
    my ($t) = @_;
    my $d = $t->{description} // '';
    return $1 if $d =~ /\b(?:FILED|FOUND|MEASURED|WRITTEN)\b[^\n]{0,60}?\bs(\d{3})[a-z]*\b/i;
    return $1 if ($t->{found_by} // '') =~ /\bs(\d{3})[a-z]*\b/;
    return $1 if $d =~ /\bs(\d{3})[a-z]*\b/;
    return 0;
}

# { slug => 'mechanism' | 'class' } from docs/task-mechanisms.md: a mechanism is
# a `### `slug`` heading, a class that is not a bug a `- **`slug`**:` line.
sub mechanism_slugs {
    my ($root) = @_;
    my $doc = "$root/docs/task-mechanisms.md";
    open my $fh, '<', $doc or die "$doc: $!\n";
    my %s;
    while (<$fh>) {
        $s{$1} = 'mechanism' if /^### `([a-z0-9-]+)`\s*$/;
        $s{$1} = 'class'     if /^- \*\*`([a-z0-9-]+)`\*\*:/;
    }
    close $fh;
    die "$doc: no slugs found\n" if !%s;
    return \%s;
}

# From this day a task is filed WITH its mechanism (s553m classified the store
# up to it).  A task without a `created` day is new when its number is.
our ($MECHANISM_DAY, $MECHANISM_ID) = ('2026-12-24', 7090);

# The open tasks filed since then whose `mechanism` is absent or not a slug.
sub mechanism_problems {
    my ($store, $vocab) = @_;
    opendir my $dh, $store or die "$store: $!\n";
    my @ids = sort { $a <=> $b } map { /^(\d+)\.json$/ ? $1 : () } readdir $dh;
    closedir $dh;
    my @bad;
    for my $n (@ids) {
        open my $fh, '<:raw', "$store/$n.json" or next;
        my $raw = do { local $/; <$fh> };
        close $fh;
        my $t = eval { JSON::PP->new->utf8->decode($raw) } or next;   # unreadable: task-triage.pl names it
        next if ($t->{status} // '') =~ /^(?:completed|done)$/;
        my $new = $t->{created} ? $t->{created} ge $MECHANISM_DAY : $n >= $MECHANISM_ID;
        next if !$new;
        my $slug = $t->{mechanism} // '';
        push @bad, "task #$n has no mechanism (a slug of docs/task-mechanisms.md)" if $slug eq '';
        push @bad, "task #$n: mechanism '$slug' is not a slug of docs/task-mechanisms.md" if $slug ne '' && !$vocab->{$slug};
    }
    return @bad;
}

1;
