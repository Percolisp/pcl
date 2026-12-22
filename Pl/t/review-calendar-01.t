#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# review-calendar-01.t -- NO STANDING REVIEW IS TWICE OVERDUE (batch s553k;
# docs/review-calendar.md).  The project's reviews and measurements that end
# in no merge were remembered by hand and slipped; baselines/review-calendar.tsv
# gives each a trigger the repository can answer (sessions, merges, lines
# changed; never the clock), and this file fails when one reaches TWICE its
# threshold.
#
# When it fails: run `tools/review-calendar.pl`, do the review, then
# `tools/review-calendar.pl --done SLUG --session sNNN --commit SHA`.  A
# threshold is never raised to make it pass; a `grace` with its reason is the
# reviewing session's to give.
#
# WHERE IT IS AUTHORITATIVE: as Pl/t/verdict-register-01.t -- on main and in
# CI; in a git WORKTREE an overdue row is ADVISORY (a TODO row), because an
# agent cannot take the round.  A BROKEN row (a `where` file that is gone, a
# commit that is not in the history) fails everywhere: whoever moved the file
# mends the row.  PCL_VERDICT_STRICT=1 makes both strict anywhere.
# No SBCL; the cluster instrument (13 s) is not run.

use strict;
use warnings;
use Test::More;
use FindBin qw($RealBin);

my $root   = "$RealBin/../..";
my $strict = $ENV{PCL_VERDICT_STRICT} || !-f "$root/.git";   # .git is a FILE in a worktree

delete local $ENV{PCL_ROOT};
my $out = qx{$^X "$root/tools/review-calendar.pl" --check 2>&1};
my $rc  = $? >> 8;

my ($broken, $rows) = $out =~ /^REVIEW-CALENDAR check: (\d+) of (\d+) rows/m;
ok(defined $rows, 'tools/review-calendar.pl --check reads the table') or diag($out);
cmp_ok($rows // 0, '>=', 30, 'the table still holds the inventory (' . ($rows // 0) . ' rows)');

my @broken  = $out =~ /^(BROKEN .*)$/mg;
my @overdue = $out =~ /^(OVERDUE .*)$/mg;
note($_) for $out =~ /^((?:GRACE|NOT MEASURED) .*)$/mg;
is(scalar @broken, 0, 'every row can be read: its files exist, its commit is in the history') or diag(join "\n", @broken);
TODO: {
    local $TODO = $strict ? undef : 'advisory in a git worktree: the review is the reviewing session\'s to take';
    is(scalar @overdue, 0, 'no standing review or measurement is at twice its threshold') or diag(join "\n", @overdue);
}
is($rc, @broken || @overdue ? 1 : 0, 'the exit status says the same');
done_testing();
