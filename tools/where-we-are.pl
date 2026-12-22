#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# where-we-are.pl -- the evidence tables of docs/where-we-are-*.md (task #6880):
# where the project stands on its own measurements.  It prints numbers, never a
# verdict, and it RUNS nothing of PCL (but for scan-ir): a number that needs a run is read from a
# recorded file (baselines/, or baselines/where-we-are-s553/, whose header lines
# say when, on what tree and by which rule each row was made).
#
#   tools/where-we-are.pl TABLE [--md] [--spark]
#
#   series     one row per merge: every instrument's number and denominator
#   slopes     the gain of each instrument over the last 5 / 10 / 20 merges
#   kinds      the sample histories: first run, last run, when it last moved
#   fields     which fields the task files carry, and how many lack each
#   bugflow    tasks filed / closed / open per week; the IN silent wrongs
#   ratio      found per fixed over the fix batches since task #5740's count
#   causes     the cause tables: concentration, singles, what stays failing
#   uncover    cause keys that left and appeared, per edit of a cause table
#   chain      the Mojolicious chain, layer by layer
#   ceiling    XS in the CPAN walks; units failing only for listed reasons;
#              the text shapes of the not-supported entries
#   bench      the recorded bench, by band; first and warm runs
#   bounds     the known speed / memory bounds and their levers
#   classes    speed by class of program
#   layers     tasks closed since --since DATE by the layer their commits touched
#   sizes      lines per file of Pl/ and cl/
#   jshost     what a JavaScript host gives and lacks, as the plan document says
#   hostshape  how much Lisp the IR carries
#
#   scan-ns    (not a table) re-takes baselines/.../ns-scan.tsv: ONE pass over
#              the CPAN-D sample with its closures and the PWC-A sample
#   scan-ir    (not a table) re-takes baselines/.../ir-emitted.tsv: `pl2cl
#              --emit-sexp` over perl-tests, everyday and the PWC-A sample
#              (about 700 transpiles, half an hour in one process)
#
# TSV by default (a `# title` line, a column line, rows); --md prints Markdown,
# --spark adds one sparkline per series column.  Reads the repo, its git history
# when there is one, and the task store (PCL_TASK_STORE, default
# ~/.claude/tasks/pcl).  --root DIR reads another tree (the test's fixture).

use strict;
use warnings;
use utf8;
use FindBin;
use lib "$FindBin::Bin/lib";
use PCLPaths;
use PCLCauses qw(parse_cause);
use PCLNsIds;
use PCLTriage qw(silent_marked);
use Time::Local qw(timegm);
use POSIX qw(strftime);

binmode STDOUT, ':encoding(UTF-8)';

my ($cmd, $md, $spark, $root, $since) = (undef, 0, 0, undef, '2026-09-22');
while (@ARGV) {
    my $a = shift @ARGV;
    if    ($a eq '--md')    { $md    = 1 }
    elsif ($a eq '--spark') { $spark = 1 }
    elsif ($a eq '--root')  { $root  = shift @ARGV // die "where-we-are.pl: --root takes a directory\n" }
    elsif ($a eq '--since') { $since = shift @ARGV // die "where-we-are.pl: --since takes a date\n" }
    elsif ($a !~ /^-/ && !defined $cmd) { $cmd = $a }
    else  { die "where-we-are.pl: unknown argument '$a'\n" }
}
$root //= PCLPaths::root($FindBin::Bin);
my $REC   = "$root/baselines/where-we-are-s553";
my $store = $ENV{PCL_TASK_STORE} // "$ENV{HOME}/.claude/tasks/pcl";
my $STORE_IN_GIT = 'dot-claude-in-home-dir/tasks/pcl';

my %TABLE = (
    series => \&t_series, slopes => \&t_slopes, kinds => \&t_kinds, fields => \&t_fields,
    bugflow => \&t_bugflow, ratio => \&t_ratio, causes => \&t_causes, uncover => \&t_uncover,
    chain => \&t_chain, ceiling => \&t_ceiling, bench => \&t_bench, bounds => \&t_bounds,
    classes => \&t_classes, layers => \&t_layers, sizes => \&t_sizes, jshost => \&t_jshost,
    hostshape => \&t_hostshape,
);
die "where-we-are.pl: which table?  One of: ", join(' ', sort keys %TABLE), "\n" if !defined $cmd;

# ── output ───────────────────────────────────────────────────────────────
# A table is { title, cols => [...], rows => [[...], ...] }.
sub emit {
    my ($t) = @_;
    my @rows = map { [ map { defined $_ ? $_ : '' } @$_ ] } @{ $t->{rows} };
    if ($md) {
        print "**$t->{title}**\n\n";
        my $line = sub { print '| ', join(' | ', map { (my $c = $_) =~ s/\|/\\|/g; $c } @_), " |\n" };
        $line->(@{ $t->{cols} });
        print '|', join('|', map { '---' } @{ $t->{cols} }), "|\n";
        $line->(@$_) for @rows;
        print "\n";
    }
    else {
        print "# $t->{title}\n", join("\t", @{ $t->{cols} }), "\n";
        print join("\t", @$_), "\n" for @rows;
    }
    print_sparks($t, \@rows) if $spark;
}

sub print_sparks {
    my ($t, $rows) = @_;
    my @bar = map { chr(0x2581 + $_) } 0 .. 7;
    for my $c (1 .. $#{ $t->{cols} }) {
        my @v = map { my ($n) = $_->[$c] =~ /^([\d,]+(?:\.\d+)?)/; $n //= ''; $n =~ tr/,//d; $n } @$rows;
        my @have = sort { $a <=> $b } grep { length } @v;
        next if @have < 3 || $have[0] == $have[-1];
        my $s = join '', map { length $_ ? $bar[ int(7 * ($_ - $have[0]) / ($have[-1] - $have[0]) + 0.5) ] : ' ' } @v;
        print $md ? "`$s` $t->{cols}[$c]: $have[0] .. $have[-1]\n\n" : "# spark $t->{cols}[$c]\t$s\t$have[0]..$have[-1]\n";
    }
}

# ── reading ──────────────────────────────────────────────────────────────
sub slurp { my ($f) = @_; open my $h, '<:encoding(UTF-8)', $f or return undef; local $/; return scalar <$h> }

# The rows of a recorded TSV; a missing file is an error, never an empty table.
sub rec {
    my ($name) = @_;
    my $text = slurp("$REC/$name") // die "where-we-are.pl: no recorded file $REC/$name\n";
    return map { [ split /\t/, $_, -1 ] } grep { length && !/^#/ } split /\n/, $text;
}

my $HAS_GIT;
sub git {
    $HAS_GIT //= -e "$root/.git" ? 1 : 0;
    return () if !$HAS_GIT;
    open my $p, '-|', 'git', '-C', $root, @_ or die "where-we-are.pl: git: $!\n";
    my @l = <$p>;
    close $p or die "where-we-are.pl: git $_[0] failed\n";
    chomp @l;
    return @l;
}

# Many objects in one process: object name -> bytes.
sub git_objects {
    my (@names) = @_;
    return {} if !@names || !-e "$root/.git";
    require File::Temp;
    my $in = File::Temp->new;
    print $in "$_\n" for @names;
    close $in;
    my %o;
    open my $p, '-|', "git -C '$root' cat-file --batch < '$in'" or die "where-we-are.pl: git cat-file: $!\n";
    binmode $p;
    for my $n (@names) {
        my $head = <$p> // die "where-we-are.pl: git cat-file ended early\n";
        next if $head =~ / missing$/;
        my ($size) = $head =~ /(\d+)$/;
        read($p, my $body, $size) == $size or die "where-we-are.pl: short read of $n\n";
        <$p>;
        $o{$n} = $body;
    }
    close $p;
    return \%o;
}

sub commify { my $n = reverse shift; $n =~ s/(\d{3})(?=\d)/$1,/g; return scalar reverse $n }
sub pct     { my ($a, $b) = @_; return $b ? sprintf('%.1f', 100 * $a / $b) : '' }
sub median  { my @s = sort { $a <=> $b } @_; return @s % 2 ? $s[ $#s / 2 ] : ($s[ @s / 2 - 1 ] + $s[ @s / 2 ]) / 2 }
sub epoch   { my ($d) = @_; my ($y, $m, $dd) = split /-/, $d; return timegm(0, 0, 12, $dd, $m - 1, $y) }
sub week_of { return strftime('%G-W%V', gmtime epoch($_[0])) }

# ── the series: one row per merge ────────────────────────────────────────
my @INSTR = qw(gate_rows sweep everyday rosetta pwc_a pwc_in cpan_r cpan_r_files cpan_d cpan_d_files
               board_pass board_on companion_ok silent_ord silent_rare);

# The instruments of ONE status paragraph; what it does not say is absent.
sub read_status {
    my ($t) = @_;
    my %r;
    my $num = sub { my ($k, $v) = @_; $v =~ tr/,//d; $r{$k} = $v };
    $num->('gate_rows', $1) if $t =~ m{\*\*\s*\d+ (?:files )?/ ([\d,]+)(?: rows)?} || $t =~ m{([\d,]+) rows};
    $num->('sweep', $1) if $t =~ /sweep.{0,90}?TOTAL passing[ *]*([\d,]{5,})/i;
    for (['everyday', 'EVERYDAY'], ['rosetta', 'ROSETTA'], ['pwc_a', 'PWC-A'], ['pwc_in', 'PWC-IN'],
         ['cpan_r', 'CPAN-R'], ['cpan_d', 'CPAN-D']) {
        my ($k, $name) = @$_;
        $r{$k} = "$1/$2" if $t =~ /\b$name:? \**(\d+) of (\d+)/;
        $r{"${k}_files"} = "$1/$2" if $t =~ /\b$name:? \**\d+ of \d+ distributions[^)]*?files (\d+) of (\d+)/;
    }
    if ($t =~ m{(\d+) PASS / (\d+) PARTIAL / (\d+) FAIL / (\d+) SKIP of (\d+)}
        || $t =~ m{board[^.]*?\b(\d+) ?/ ?(\d+) ?/ ?(\d+)(?: ?/ ?(\d+))? of (\d+)}i) {
        $r{board_pass} = "$1/$5";
        $r{board_on} = "-$1" if $t =~ /CPAN board \([^)]*?on (?:MAIN-READY)?-(\d+)/;
    }
    $r{companion_ok} = "$1/$2" if $t =~ m{(\d+) OK / \d+ XDIFF / \d+ DIFF of (\d+)};
    ($r{silent_ord}, $r{silent_rare}) = ($1, $2)
        if $t =~ /(\d+) live IN silent wrongs? of ORDINARY code.*?\+ (\d+) (?:more )?of rare/;
    return \%r;
}

my $SERIES;
sub series {
    return $SERIES if $SERIES;
    my (%row, @order);
    my $take = sub {
        my ($para, $date, $src) = @_;
        $para =~ s/\s+/ /g;
        $para = $1 if $para =~ /(CURRENT NUMBERS \(.*)/;    # the s503 .. s541 shape: its newest block
        my $n = merge_label($para) // return;
        my ($d) = $para =~ /(20\d\d-\d\d-\d\d)/;
        my $r = read_status($para);
        return if !defined $r->{gate_rows};
        push @order, $n if !$row{$n};
        # A later reading of the same merge replaces an earlier one, value by value.
        $row{$n}{$_} = $r->{$_} for keys %$r;
        $row{$n}{date} = $date // $d // $row{$n}{date};
        $row{$n}{source} = $src;
    };
    # 1. HISTORY.md part 1, one paragraph per merge, newest first.
    my $h = slurp("$root/docs/claude-md/HISTORY.md") // '';
    $take->($_, undef, 'HISTORY.md') for reverse grep { /main = / } split /^- (?=\*\*s\d)/m, $h;
    # 2. The versions CLAUDE.md itself had, for the merges HISTORY.md joins or lacks.
    my @v = reverse git('log', '--format=%H %ad', '--date=short', '--', 'CLAUDE.md');
    my $o = git_objects(map { (split)[0] . ':CLAUDE.md' } @v);
    my %have = %row;
    for (@v) {
        my ($sha, $date) = split;
        my $para = status_paragraph($o->{"$sha:CLAUDE.md"} // next) // next;
        (my $one = $para) =~ s/\s+/ /g;
        $one = $1 if $one =~ /(CURRENT NUMBERS \(.*)/;
        my $n = merge_label($one) // next;
        if ($have{$n}) { $row{$n}{date} = $date if !$row{$n}{dated}++; next }
        my $first = $row{$n} ? $row{$n}{date} : undef;
        $take->($para, $first // $date, 'git: CLAUDE.md');
    }
    # 3. The current paragraph.
    my $now = status_paragraph(slurp("$root/CLAUDE.md") // '');
    $take->($now, undef, 'CLAUDE.md') if defined $now;
    my %seen;
    my @o = ((grep { /^s/ && !$seen{$_}++ } @order), (sort { $a <=> $b } grep { !/^s/ && !$seen{$_}++ } @order));
    my %at = map { $o[$_] => $_ } 0 .. $#o;
    @o = sort { $row{$a}{date} cmp $row{$b}{date} or $at{$a} <=> $at{$b} } @o;
    $SERIES = [ map { { %{ $row{$_} }, n => /^s/ ? $_ : "-$_" } } @o ];
    return $SERIES;
}
# The merge a paragraph speaks of: the N of MAIN-READY-N, or before that naming
# the batch it says was merged last, or its session.
sub merge_label {
    my $head = substr($_[0], 0, 260);
    return $1 if $head =~ /main (?:`\w+ ?` )?= \**MAIN-READY-(\d+)/;
    return $1 if $head =~ /main `\w+ ?` = (s\d+\w*) merged/;
    return $1 if $head =~ /CURRENT NUMBERS \((s\d+)\b/;
    return undef;
}
sub status_paragraph { my ($p) = $_[0] =~ /^## Test Status(.*?)(?=^## |\z)/ms; return $p }

sub t_series {
    my (@rows, %prev, %board);
    for my $r (@{ series() }) {
        my @mark;
        for my $k (@INSTR) {
            my ($den) = ($r->{$k} // '') =~ m{/(\d+)$} or next;
            push @mark, "$k $prev{$k} -> $den" if defined $prev{$k} && $prev{$k} != $den;
            $prev{$k} = $den;
        }
        push @rows, [ $r->{n}, $r->{date}, @$r{@INSTR}, join('; ', @mark), $r->{source} ];
    }
    return { title => 'One row per merge (MAIN-READY-N): number/denominator as the status paragraph of that merge states it; empty = not stated; board and companion are measured per ROUND and carried between rounds (board_on = the merge it was measured on)',
             cols => [ 'merge', 'date', @INSTR, 'population changed', 'source' ], rows => \@rows };
}

# An instrument's value as a comparable number: a percentage when it has a denominator.
sub value_of {
    my ($r, $k) = @_;
    my $v = $r->{$k} // return undef;
    return $v =~ m{^(\d+)/(\d+)$} ? 100 * $1 / $2 : $v;
}

sub t_slopes {
    my @s = @{ series() };
    my @rows;
    for my $k (grep { $_ ne 'board_on' } @INSTR) {
        my @v = grep { defined $_->[1] } map { [ $_->{n}, value_of($_, $k), $_->{$k} ] } @s;
        next if @v < 2;
        my @cell;
        for my $w (5, 10, 20) {
            if (@v <= $w) { push @cell, '', ''; next }
            push @cell, sprintf('%+.2f', $v[-1][1] - $v[ -1 - $w ][1]);
            push @cell, @v > 2 * $w ? sprintf('%+.2f', $v[ -1 - $w ][1] - $v[ -1 - 2 * $w ][1]) : '';
        }
        my $flat = 0;
        $flat++ while $flat < $#v && $v[ -2 - $flat ][1] == $v[-1][1];
        my $word = '';
        if ($cell[2] ne '' && $cell[3] ne '') {
            $word = $cell[2] == 0 && $cell[3] == 0 ? 'zero in both' : abs $cell[2] < abs $cell[3] ? 'smaller' : abs $cell[2] > abs $cell[3] ? 'larger' : 'equal';
        }
        push @rows, [ $k, ($v[0][2] =~ m{/} ? '% points' : 'count'), "$v[0][2] ($v[0][0])", "$v[-1][2] ($v[-1][0])", @cell, $word, $flat ];
    }
    return { title => 'Gain per instrument over the last 5 / 10 / 20 merges that state it, beside the window of the same length before; "last 10 vs the 10 before" compares the two sizes',
             cols => [ 'instrument', 'unit', 'first', 'last', 'last 5', '5 before', 'last 10', '10 before', 'last 20', '20 before', 'last 10 vs the 10 before', 'merges since it moved' ], rows => \@rows };
}

sub t_kinds {
    my @rows;
    for my $k (qw(everyday rosetta pwc pwcin cpanr cpand)) {
        my $t = slurp("$root/baselines/$k-history.tsv") // next;
        my @r = map { [ split /\t/ ] } grep { length && !/^#/ && !/^date\t/ } split /\n/, $t;
        next if !@r;
        my @d = map { my @x = @$_; [ $x[0], $x[3], $x[4] ] } @r;
        my ($moved, $steps) = ($d[0][0], 0);
        for my $i (1 .. $#d) { next if $d[$i][1] == $d[ $i - 1 ][1]; $moved = $d[$i][0]; $steps++ }
        my %den = map { $_->[2] => 1 } @d;
        push @rows, [ $k, scalar(@d), "$d[0][1]/$d[0][2] ($d[0][0])", pct(@{ $d[0] }[1, 2]), "$d[-1][1]/$d[-1][2] ($d[-1][0])", pct(@{ $d[-1] }[1, 2]),
                      $steps, $moved, join(', ', sort { $a <=> $b } keys %den) ];
    }
    return { title => 'The samples by kind, from baselines/*-history.tsv (recorded runs)',
             cols => [ 'sample', 'recorded runs', 'first', '%', 'last', '%', 'times it moved', 'last moved', 'denominators' ], rows => \@rows };
}

# ── the task store ───────────────────────────────────────────────────────
# A top-level string field of a task file, read by pattern (2,600 files; a JSON
# parse in core perl takes most of a minute).
sub field {
    my ($raw, $name) = @_;
    my ($v) = $raw =~ /(?<!\\)"$name"\s*:\s*(?:"((?:[^"\\]|\\.)*)"|[\d.]+)/s;
    return undef if !defined $v;
    $v =~ s/\\n/\n/g;
    $v =~ s/\\(["\\\/])/$1/g;
    return $v;
}
sub is_closed { return ($_[0] // '') =~ /^(?:completed|done)$/ ? 1 : 0 }

# A task's date field: ISO, or the ctime spelling some batches wrote.
my %MON = do { my $i = 1; map { $_ => $i++ } qw(Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec) };
sub day_of {
    my ($s) = @_;
    return undef if !defined $s;
    return $1 if $s =~ /^(\d{4}-\d\d-\d\d)/;
    return sprintf('%s-%02d-%02d', $3, $MON{$1}, $2) if $s =~ /^\w{3} (\w{3}) +(\d+) [\d:]+ (\d{4})/ && $MON{$1};
    return undef;
}

my $TASKS;
sub tasks {
    return $TASKS if $TASKS;
    my (%t, %ver);
    my $date;
    # Every version the store has had in git, oldest first.
    for (git('log', '--reverse', '--raw', '--no-abbrev', '--no-renames', '--date=short', '--format=C %ad', '--', $STORE_IN_GIT)) {
        if (/^C (\S+)/) { $date = $1; next }
        push @{ $ver{$2} }, [ $date, $1 ] if /^:\d+ \d+ \w+ (\w+) [AM]\t.*?(\d+)\.json$/;
    }
    my $o = git_objects(map { $_->[1] } map { @$_ } values %ver);
    my @dates = sort map { $_->[0][0] } values %ver;
    my $first_day = $dates[0];
    opendir my $dh, $store or die "where-we-are.pl: cannot read $store: $!\n";
    my %live = map { /^(\d+)\.json$/ ? ($1 => 1) : () } readdir $dh;
    closedir $dh;
    for my $n (sort { $a <=> $b } keys %{ { %ver, %live } }) {
        my @v = map { [ $_->[0], $o->{ $_->[1] } ] } @{ $ver{$n} // [] };
        my $raw = @v ? $v[-1][1] : do { local $/; open my $h, '<:raw', "$store/$n.json" or next; <$h> };
        my %r = (id => $n, map { $_ => field($raw, $_) } qw(status triage frequency found_by subject description created completed closed));
        ($r{born}, $r{born_how}) = (day_of($r{created}), 'field') if defined day_of($r{created});
        ($r{born}, $r{born_how}) = ($v[0][0], 'git') if !$r{born} && @v && $v[0][0] gt $first_day;
        $r{is_closed} = is_closed($r{status});
        if ($r{is_closed}) {
            my $i = $#v;
            $i-- while $i > 0 && is_closed(field($v[ $i - 1 ][1], 'status'));
            if (@v && $v[$i][0] gt $first_day) { ($r{shut}, $r{shut_how}) = ($v[$i][0], 'git') }
            elsif (my $d = day_of($r{completed}) // day_of($r{closed})) { ($r{shut}, $r{shut_how}) = ($d, 'field') }
        }
        $r{silent} = silent_marked($r{subject} // '', $r{description} // '');
        $t{$n} = \%r;
    }
    $TASKS = { t => \%t, first_day => $first_day };
    return $TASKS;
}

sub t_fields {
    my @t = values %{ tasks()->{t} };
    my @rows = map { my $f = $_; my $have = grep { defined $_->{$f} } @t; [ $f, $have, @t - $have, pct(@t - $have, scalar @t) ] }
               qw(created triage frequency found_by completed closed);
    push @rows, [ 'a filing date (field, or the first git commit)', (grep { $_->{born} } @t) + 0, (grep { !$_->{born} } @t) + 0, pct((grep { !$_->{born} } @t) + 0, scalar @t) ];
    my @c = grep { $_->{is_closed} } @t;
    push @rows, [ 'a closing date, of the ' . @c . ' closed', (grep { $_->{shut} } @c) + 0, (grep { !$_->{shut} } @c) + 0, pct((grep { !$_->{shut} } @c) + 0, scalar @c) ];
    my $sil = sub { my $f = shift; return scalar grep { !$_->{is_closed} && $_->{silent} && ($_->{triage} // '') eq 'in' && ($_->{frequency} // 'ordinary') =~ $f } @t };
    return { title => 'The task store: ' . @t . ' files, ' . @c . ' closed, ' . (@t - @c) . ' open; the open IN silent wrongs: ' . $sil->(qr/^ordinary/) . ' ordinary, ' . $sil->(qr/^rare/) . ' rare',
             cols => [ 'field', 'files that have it', 'files that lack it', '% lacking' ], rows => \@rows };
}

sub t_bugflow {
    my $T = tasks();
    my @t = values %{ $T->{t} };
    my $first = $T->{first_day};
    my (%f, %c, %w);
    for (@t) { $f{ week_of($_->{born}) }++ if $_->{born}; $c{ week_of($_->{shut}) }++ if $_->{shut} }
    my ($end) = reverse sort map { ($_->{born} // (), $_->{shut} // ()) } @t;
    my ($start) = sort map { $_->{born} // () } @t;
    return { title => 'no dated task', cols => ['week'], rows => [] } if !defined $start;
    my (@rows, @sil);
    my $open_at = sub {
        my ($day, @of) = @_;
        return scalar grep { (!$_->{born} || $_->{born} le $day) && !($_->{is_closed} && (!$_->{shut} || $_->{shut} le $day)) } @of;
    };
    my @s   = grep { $_->{silent} && ($_->{triage} // '') eq 'in' } @t;
    my @ord = grep { ($_->{frequency} // 'ordinary') ne 'rare' } @s;
    my @rare = grep { ($_->{frequency} // '') eq 'rare' } @s;
    for (my $e = epoch($start) ; week_of(strftime('%F', gmtime $e)) le week_of($end) ; $e += 7 * 86400) {
        my $wk = week_of(strftime('%F', gmtime $e));
        my $dow = strftime('%u', gmtime $e);
        my $last = strftime('%F', gmtime($e + (7 - $dow) * 86400));
        my $exact = !defined $first || $last ge $first;
        my ($nf, $nc) = ($f{$wk} // 0, $c{$wk} // 0);
        push @rows, [ $wk, $last, $nf, $exact ? $nc : '', $exact && $nf ? sprintf('%.2f', $nc / $nf) : '', $exact ? $open_at->($last, @t) : '' ];
        next if !$exact;
        my $in = sub { my ($k, @of) = @_; return scalar grep { $_->{$k} && week_of($_->{$k}) eq $wk } @of };
        push @sil, [ $wk, $in->('born', @ord), $in->('shut', @ord), $open_at->($last, @ord), $in->('born', @rare), $in->('shut', @rare), $open_at->($last, @rare) ];
    }
    return ({ title => 'Tasks filed and closed per week (ISO weeks, the last one partial); closings and the open count are exact from ' . ($first // 'the first dated task') . ', when the store entered git, and empty before',
              cols => [ 'week', 'ends', 'filed', 'closed', 'closed per filed', 'open at the end' ], rows => \@rows },
            { title => 'The IN silent wrongs per week, by the label, triage and frequency each task carries TODAY (no frequency counts as ordinary)',
              cols => [ 'week', 'ordinary filed', 'ordinary closed', 'ordinary open', 'rare filed', 'rare closed', 'rare open' ], rows => \@sil });
}

# ── found per fixed ──────────────────────────────────────────────────────
sub t_ratio {
    my $t = tasks()->{t};
    my (%b, %m, %tot, @order);
    for (rec('found-fixed.tsv')) {
        my ($id, $role, $batch, $mech) = @$_;
        my $f = $t->{$id} && defined $t->{$id}{frequency} ? $t->{$id}{frequency} =~ /^(\w+)/ ? $1 : 'none' : 'none';
        push @order, $batch if !$b{$batch};
        $b{$batch}{$role}++; $m{$mech}{$role}++; $m{$mech}{"$role $f"}++;
        $tot{$role}++; $tot{"$role $f"}++;
        $tot{"$role by batches"}++ if $batch !~ /^(?:review|round)$/;
    }
    my $n = sub { return $_[0] // 0 };
    my $q = sub { my ($a, $b) = @_; return $b ? sprintf('%.2f', $a / $b) : '' };
    my $tool = $m{tooling} // {};
    my @sum = ([ 'all rows', $n->($tot{fixed}), $n->($tot{found}), $q->($n->($tot{found}), $tot{fixed}) ],
               [ 'without tooling', $n->($tot{fixed}) - $n->($tool->{fixed}), $n->($tot{found}) - $n->($tool->{found}),
                 $q->($n->($tot{found}) - $n->($tool->{found}), $n->($tot{fixed}) - $n->($tool->{fixed})) ],
               [ "found by the batches themselves (no review probe, no round)", $n->($tot{fixed}), $n->($tot{"found by batches"}), $q->($n->($tot{"found by batches"}), $tot{fixed}) ],
               map { [ "frequency $_", $n->($tot{"fixed $_"}), $n->($tot{"found $_"}), $q->($n->($tot{"found $_"}), $tot{"fixed $_"}) ] } qw(ordinary rare none));
    push @sum, [ '#5740 step 1, the 17 batches s543g .. s543aa', 109, 87, '0.80' ], [ '#5740: ordinary', 49, 10, '0.20' ], [ '#5740: rare', 22, 54, '2.45' ];
    my @c = qw(fixed found);
    return ({ title => 'Found per fixed over the fix batches s543ab .. s552f (found-fixed.tsv), with #5740 step 1 quoted from the task', cols => [ 'rows', 'fixed', 'found', 'found per fixed' ], rows => \@sum },
            { title => 'By mechanism, most found first', cols => [ 'mechanism', 'fixed', 'found', 'found ordinary', 'found rare', 'share of found, cumulative %' ],
              rows => do { my $cum = 0; [ map { $cum += $n->($m{$_}{found}); [ $_, $n->($m{$_}{fixed}), $n->($m{$_}{found}), $n->($m{$_}{'found ordinary'}), $n->($m{$_}{'found rare'}), pct($cum, $tot{found}) ] }
                           sort { $n->($m{$b}{found}) <=> $n->($m{$a}{found}) || $a cmp $b } keys %m ] } },
            { title => 'By batch', cols => [ 'batch', 'fixed', 'found' ], rows => [ map { my $x = $_; [ $x, map { $n->($b{$x}{$_}) } @c ] } @order ] });
}

# ── the cause tables ─────────────────────────────────────────────────────
my @CAUSE_FILES = ([ everyday => 'program' ], [ rosetta => 'program' ], [ pwc => 'program' ], [ pwcin => 'program' ], [ cpanr => 'distribution' ], [ cpand => 'distribution' ]);
my %DEN = (everyday => 122, rosetta => 650, pwc => 472, pwcin => 242, cpanr => 135, cpand => 94);

sub cause_path { return $_[0] eq 'everyday' ? 'baselines/everyday-baseline.tsv' : "baselines/$_[0]-causes.tsv" }
sub cause_key {
    my ($cause) = @_;
    my ($class, $key) = parse_cause($cause);
    # A cell older than the grammar has no key: its first word stands for it.
    return ($class, defined $key ? $key : $cause =~ /^(\S+)/ ? $1 : $class);
}
# rows of a cause table's text: [unit, class, key]
sub cause_rows {
    my ($text, $unit) = @_;
    my @r;
    for (split /\n/, $text) {
        next if /^#/ || !/\S/;
        my @f = split /\t/, $_, 5;
        next if @f < 4 || $f[1] eq 'verdict';
        my ($u) = $unit eq 'distribution' ? $f[0] =~ m{^[^/]+/([^/]+)/} : ($f[0]);
        push @r, [ $u // $f[0], cause_key($f[-1]) ];
    }
    return @r;
}

sub t_causes {
    my (@rows, @only, @top);
    for (@CAUSE_FILES) {
        my ($s, $unit) = @$_;
        my $text = slurp("$root/" . cause_path($s)) // next;
        my (%u, %k, %cls);
        for (cause_rows($text, $unit)) { my ($u, $c, $k) = @$_; $u{$u}{$k} = $c; $k{$k}{$u} = 1; $cls{$k} = $c }
        my @k = sort { keys %{ $k{$b} } <=> keys %{ $k{$a} } || $a cmp $b } keys %k;
        my $nu = keys %u;
        my @share;
        for my $top (5, 10, 20) {
            my %t = map { $_ => 1 } @k[ 0 .. ($top < @k ? $top : @k) - 1 ];
            push @share, pct(scalar(grep { !grep { !$t{$_} } keys %{ $u{$_} } } keys %u), $nu);
        }
        push @rows, [ $s, $unit, $nu, scalar(@k), (grep { keys %{ $k{$_} } == 1 } @k) + 0, @share ];
        my %by = (listed => 0, ours => 0, harness => 0);
        for my $x (values %u) {
            my %c = map { $_ => 1 } values %$x;
            my $ours = grep { !/^(?:not-supported|parked|perl-skip|perl-fails|harness)$/ } keys %c;
            $by{ $ours ? 'ours' : $c{harness} ? 'harness' : 'listed' }++;
        }
        my @last = split /\t/, ((grep { /^20/ } split /\n/, slurp("$root/baselines/$s-history.tsv") // '')[-1] // '');
        push @only, [ $s, $DEN{$s}, (@last > 4 ? $last[4] - $last[3] : ''), $nu, @by{qw(ours listed harness)}, pct($DEN{$s} - $by{listed}, $DEN{$s}) ];
        push @top, map { [ $s, $_, $cls{$_}, scalar keys %{ $k{$_} } ] } @k[ 0 .. ($#k < 9 ? $#k : 9) ] if $s =~ /^cpan/;
    }
    return ({ title => 'Concentration of causes: failing units, distinct cause keys, keys that hold ONE unit, and the % of failing units every one of whose keys is among the top 5 / 10 / 20 (a row carries one key: its first cause)',
              cols => [ 'sample', 'unit', 'failing units', 'cause keys', 'keys of one unit', 'cleared by top 5 %', 'top 10 %', 'top 20 %' ], rows => \@rows },
            { title => 'Failing units by who holds them: ours = at least one task key; listed = only docs/not-supported.md keys; the last column = the score with every task key fixed and nothing else changed',
              cols => [ 'sample', 'units', 'failing at the last recorded run', 'failing in the table as edited since', 'ours', 'listed only', 'harness', '% if every task key were fixed' ], rows => \@only },
            { title => 'The ten widest keys of the two CPAN samples', cols => [ 'sample', 'key', 'class', 'distributions' ], rows => \@top });
}

# The batches that TOOK a census: the keys they add are the first reading of the
# sample, not something a fix uncovered.
my %CENSUS = map { $_ => 1 } qw(s543p s543q s544c s545d s547a s551f);

sub t_uncover {
    my (@rows, @sum);
    for (@CAUSE_FILES) {
        my ($s, $unit) = @$_;
        my $path = cause_path($s);
        my @v = reverse git('log', '--format=%H %ad %s', '--date=short', '--', $path);
        my $o = git_objects(map { (split)[0] . ":$path" } @v);
        my ($prev, %ever, $gone_all, $new_all, $edits);
        ($gone_all, $new_all, $edits) = (0, 0, 0);
        for (@v) {
            my ($sha, $date, $subj) = split ' ', $_, 3;
            my $text = $o->{"$sha:$path"} // next;
            my @r = cause_rows($text, $unit);
            my %k = map { $_->[2] => 1 } @r;
            if ($prev) {
                my @gone = grep { !$k{$_} } keys %$prev;
                my @new  = grep { !$ever{$_} } keys %k;
                if (@gone || @new) {
                    my ($who) = $subj =~ /^(s\d+\w*)/;
                    my $census = defined $who && $CENSUS{$who};
                    push @rows, [ $s, $date, substr($sha, 0, 8), ($who // '') . ($census ? ' (census)' : ''), scalar(@gone), scalar(@new), scalar keys %k ];
                    if (!$census) { $gone_all += @gone; $new_all += @new; $edits++ }
                }
            }
            $prev = \%k; $ever{$_} = 1 for keys %k;
        }
        push @sum, [ $s, $edits, $gone_all, $new_all, $gone_all ? sprintf('%.2f', $new_all / $gone_all) : '' ] if $prev;
    }
    return ({ title => 'The uncovering rate, census edits left out: cause keys never seen before in a table, per key that left it', cols => [ 'sample', 'edits that moved a key', 'keys left', 'new keys', 'new per left' ], rows => \@sum },
            { title => 'Per edit of a cause table', cols => [ 'sample', 'date', 'commit', 'batch', 'keys left', 'new keys', 'keys now' ], rows => \@rows });
}

sub t_chain {
    my @r = rec('chain.tsv');
    my %s; $s{ $_->[4] }++ for @r;
    my %b = map { $_->[3] => 1 } grep { $_->[3] =~ /^s/ } @r;
    return { title => 'The Mojolicious chain: ' . @r . ' layers, ' . join(', ', map { "$s{$_} $_" } sort keys %s) . '; batches named: ' . join(' ', sort keys %b),
             cols => [ 'layer', 'what stopped a program', 'task', 'batch', 'state' ], rows => \@r };
}

# ── the ceiling ──────────────────────────────────────────────────────────
sub t_ceiling {
    my %w;
    $w{ $_->[0] }{ $_->[1] } = $_->[2] for rec('walk.tsv');
    my @x;
    if (my $v = $w{cpanr}) {
        my $all = 0; $all += $_ for values %$v;
        push @x, [ 'names of CPAN in random order (the kind 3 walk)', $all, 'own XS', $v->{xs}, pct($v->{xs}, $all) ];
    }
    if (my $v = $w{cpand}) {
        my $all = 0; $all += $_ for values %$v;
        my $own = $v->{xs} + $v->{'kind3:xs'};
        push @x, [ 'names of the same order (the kind 4 walk)', $all, 'own XS', $own, pct($own, $all) ];
        # The closure was taken for these verdicts only.
        my $clo = 0; $clo += $v->{$_} // 0 for ('xs-dep', 'admitted', 'stratum-full', 'needs-build', 'no-meta-closure', 'author-cap', 'nondeterministic', 'perl-fails', 'perl-version', 'skip-all');
        push @x, [ 'pure-Perl distributions with a non-core dependency, closure taken to a verdict', $clo, 'an XS distribution in the closure (runtime, build or test requires)', $v->{'xs-dep'}, pct($v->{'xs-dep'}, $clo) ];
    }
    my @c = rec('xs-culprits.tsv');
    my %c = map { $_->[0] => $_ } @c;
    push @x, [ 'those stopped candidates', $c{TOTAL}[1], 'every XS distribution reached has a PCL shim or a plain-Perl twin (upper bound)', $c{'ALL-FALLBACK'}[1], pct($c{'ALL-FALLBACK'}[1], $c{TOTAL}[1]) ];
    my @top = grep { $_->[0] !~ /^(?:TOTAL|ALL-FALLBACK)$/ } @c;
    my @t = ({ title => 'XS on CPAN, counted over the two walks', cols => [ 'population', 'size', 'what', 'count', '%' ], rows => \@x },
             { title => 'The fifteen XS distributions that stop the most candidates', cols => [ 'distribution', 'candidates that reach it', 'stopped by it alone', 'class', 'how' ], rows => [ @top[ 0 .. ($#top < 14 ? $#top : 14) ] ] });
    if (-e "$REC/ns-scan.tsv") {
        my (@ns, %pop);
        for (rec('ns-scan.tsv')) { if ($_->[0] eq 'POP') { $pop{ $_->[1] } = $_->[2] } else { push @ns, $_ } }
        push @t, { title => "The text shapes of the not-supported entries, UPPER BOUNDS (most uses of a construct work): files of the CPAN-D sample and its closures ($pop{files}), sample distributions with the shape in their own files ($pop{dists}), PWC-A programs ($pop{pwc})",
                   cols => [ 'entry', 'CPAN-D files', '%', 'distributions', '%', 'PWC-A programs', '%' ],
                   rows => [ map { [ $_->[0], $_->[1], pct($_->[1], $pop{files}), $_->[2], pct($_->[2], $pop{dists}), $_->[3], pct($_->[3], $pop{pwc}) ] }
                             sort { $b->[2] <=> $a->[2] || $b->[1] <=> $a->[1] || $a->[0] cmp $b->[0] } @ns ] };
        my $ids = PCLNsIds::read_ids("$root/docs/not-supported.md");
        my @live = grep { !$ids->{ids}{$_}{retired} && !/^ns-(?:index|how-to-read|short-list|ruled-refusal-shape)/ } @{ $ids->{order} };
        my %has = map { $_->[0] => 1 } @ns;
        push @t, { title => 'Entries', cols => [ 'live entries of docs/not-supported.md', 'with a text shape', 'without one (not countable by a scan)' ],
                   rows => [ [ scalar @live, scalar(grep { $has{$_} } @live), scalar(grep { !$has{$_} } @live) ] ] };
    }
    return @t;
}

# Program text only: no pod, no whole-line comment, nothing after __END__.
sub code_lines {
    my ($file) = @_;
    open my $h, '<:raw', $file or return;
    my ($pod, @l) = (0);
    while (<$h>) {
        last if /^__(?:END|DATA)__\s*$/;
        if (/^=(\w+)/) { $pod = $1 ne 'cut'; next }
        next if $pod || /^\s*#/;
        push @l, $_;
    }
    return @l;
}

sub scan_ns {
    require File::Find;
    my @shape = map { [ $_->[0], qr/$_->[1]/ ] } rec('ns-shapes.tsv');
    my (%files, %dist, %pwc, %n);
    my $read = sub {
        my ($file, $hit) = @_;
        my @l = code_lines($file);
        for my $s (@shape) { $hit->($s->[0]) if grep { $_ =~ $s->[1] } @l }
    };
    my $d = PCLPaths::cpand_dir();
    my %in;
    File::Find::find({ no_chdir => 1, wanted => sub {
        return if !/\.(?:pm|pl|t)\z/ || !-f;
        my ($own) = $File::Find::name =~ m{^\Q$d\E/corpus/cpand/([^/]+)/};
        $n{files}++; $in{$own} = 1 if defined $own;
        $read->($File::Find::name, sub { $files{ $_[0] }++; $dist{ $_[0] }{$own} = 1 if defined $own });
    } }, "$d/corpus/cpand", "$d/deps");
    for my $p (sort glob PCLPaths::pwc_dir() . '/corpus/pwc/*.pl') { $n{pwc}++; $read->($p, sub { $pwc{ $_[0] }++ }) }
    my $out = "$REC/ns-scan.tsv";
    open my $o, '>', $out or die "where-we-are.pl: $out: $!\n";
    print $o "# The count of `tools/where-we-are.pl scan-ns` (", strftime('%F', gmtime), "): the regexes of ns-shapes.tsv over every .pm / .pl / .t file of the CPAN-D sample and its closures, and over the PWC-A programs.\n",
             "# UPPER BOUNDS: a line that holds the construct, not one that meets the divergence.\n# columns: POP name size / ns-id files sample-distributions(own files) pwc-programs\n";
    print $o "POP\tfiles\t$n{files}\nPOP\tdists\t", scalar(keys %in), "\nPOP\tpwc\t$n{pwc}\n";
    printf $o "%s\t%d\t%d\t%d\n", $_->[0], $files{ $_->[0] } // 0, scalar(keys %{ $dist{ $_->[0] } // {} }), $pwc{ $_->[0] } // 0 for @shape;
    close $o or die "where-we-are.pl: $out: $!\n";
    print "$out: $n{files} files, ", scalar(keys %in), " distributions, $n{pwc} programs\n";
}

# What a piece of Lisp TEXT in the data form is.
my @TEXT_KIND = ('comment or `use` note', 'container initialiser', 'code');
sub text_kind {
    my ($s) = @_;
    $s =~ s/\\n/\n/g;
    $s =~ s/^\s*;.*$//mg;
    return 0 if $s !~ /\S/ || $s =~ /^\s*\((?:p-eval-always \()?p-note-inc [^()]*\)+\s*$/;
    return 1 if $s =~ /^\s*\((?:make-array|make-hash-table|make-p-box)\b[^()]*\)\s*$/;
    return 2;
}

sub scan_ir {
    my %exported;
    for (split /\n/, slurp("$root/docs/ir-op-inventory.tsv") // '') { $exported{$1} = 1 if /^([^#\t]+)\t/ }
    require File::Find;
    my @every;
    File::Find::find({ no_chdir => 1, wanted => sub { push @every, $_ if /\.pl\z/ && -f } }, "$root/everyday");
    my @pop = ([ 'perl-tests', sort glob "$root/perl-tests/*.t" ], [ 'everyday', sort @every ], [ 'pwc', sort glob PCLPaths::pwc_dir() . '/corpus/pwc/*.pl' ]);
    my (%head, @rows);
    for my $p (@pop) {
        my ($name, @files) = @$p;
        my %n = map { $_ => 0 } qw(files failed forms any code);
        my @kind = (0, 0, 0);
        for my $file (@files) {
            my $pid = open(my $h, '-|') // die "where-we-are.pl: fork: $!\n";
            if (!$pid) {
                open STDERR, '>', '/dev/null'; open STDIN, '<', '/dev/null';
                exec 'timeout', 300, "$root/pl2cl", '--emit-sexp', $file or exit 127;
            }
            my $s = do { local $/; <$h> } // '';
            close $h;
            $n{files}++;
            if ($?) { $n{failed}++; next }
            $n{forms} += () = $s =~ /^\(/mg;
            my @k = (0, 0, 0);
            $k[ text_kind($1) ]++ while $s =~ /\(\|p-cl-text(?:-wrap)?\| "((?:[^"\\]|\\.)*)"/gs;
            $kind[$_] += $k[$_] for 0 .. 2;
            $n{any}++ if $k[1] + $k[2];
            $n{code}++ if $k[2];
            $s =~ s/"(?:[^"\\]|\\.)*"/""/gs;
            my %in;
            $in{$1}++ while $s =~ /\(\|((?:[^|\\]|\\.)*)\|/g;
            for (keys %in) { next if !$exported{$_} && !/^[a-z][a-z0-9*-]*$/ || /^p-(?:cl-text|data-form|bucket)/; $head{$_}{$name}[0] += $in{$_}; $head{$_}{$name}[1]++ }
        }
        push @rows, [ 'POP', $name, @n{qw(files failed forms)}, @kind, @n{qw(any code)} ];
    }
    my $out = "$REC/ir-emitted.tsv";
    open my $o, '>:encoding(UTF-8)', $out or die "where-we-are.pl: $out: $!\n";
    my ($sha) = git('rev-parse', '--short=8', 'HEAD');
    print $o "# What `pl2cl --emit-sexp` prints for three populations, by `tools/where-we-are.pl scan-ir` (", strftime('%F', gmtime), ', tree ', $sha // '?', ").\n",
             "# POP rows: population, files, files the tool refused, top-level forms, then the pieces of Lisp TEXT the form still holds (p-cl-text, p-cl-text-wrap, at any depth): comments and `use` notes / container initialisers (one make-array, make-hash-table or make-p-box call) / code; files with a piece of the last two kinds; files with a piece of code.\n",
             "# HEAD rows: a symbol in head position that is an exported runtime name or a plain lower-case name: occurrences and files, per population.  What stands inside the text pieces is not counted.\n",
             "# columns: POP name files refused forms notes initialisers code files-with-text files-with-code / HEAD symbol (occurrences files) x perl-tests everyday pwc\n";
    print $o join("\t", @$_), "\n" for @rows;
    for my $s (sort keys %head) { print $o join("\t", 'HEAD', $s, map { my $c = $head{$s}{ $_->[0] } // [ 0, 0 ]; @$c } @pop), "\n" }
    close $o or die "where-we-are.pl: $out: $!\n";
    print "$out: ", scalar(@rows), " populations, ", scalar(keys %head), " names\n";
}

# ── speed ────────────────────────────────────────────────────────────────
sub t_bench {
    my (@rows, %band);
    my @band = ('faster than perl (< 1x)', '1x to 1.5x', '1.5x to 5x', 'beyond 5x');
    for (rec('bench.tsv')) {
        my ($n, @v) = @$_;
        my ($p, $c) = (median(@v[ 0 .. 2 ]), median(@v[ 3 .. 5 ]));
        my $r = $p ? $c / $p : next;
        my $b = $band[ $r < 1 ? 0 : $r <= 1.5 ? 1 : $r <= 5 ? 2 : 3 ];
        push @{ $band{$b} }, [ $n, $r ];
        push @rows, [ $n, sprintf('%.4f', $p), sprintf('%.4f', $c), sprintf('%.2f', $r) ];
    }
    my $n = @rows;
    my @sum = map { my $b = $band{$_} // []; [ $_, scalar @$b, pct(scalar @$b, $n), join(' ', map { sprintf '%s %.2f', @$_ } sort { $a->[1] <=> $b->[1] } @$b) ] } @band;
    my @first = map { my ($p, @v) = @$_; [ $p, median(@v[ 0 .. 2 ]), median(@v[ 3 .. 5 ]) ] } rec('firstrun.tsv');
    return ({ title => "The bench by band ($n rows, median of three rounds, start-up subtracted)", cols => [ 'band', 'rows', '%', 'which' ], rows => \@sum },
            { title => 'Whole processes, median of 3', cols => [ 'program', 'wall s', 'peak MB' ], rows => \@first },
            { title => 'Every bench row', cols => [ 'bench', 'perl s', 'pcl s', 'pcl/perl' ], rows => [ sort { $a->[3] <=> $b->[3] } @rows ] });
}
sub t_bounds  { return { title => 'The known bounds, their levers and the size a document gives', cols => [ 'bound', 'lever', 'size', 'status', 'source' ], rows => [ rec('bounds.tsv') ] } }
sub t_classes { return { title => 'Speed by class of program', cols => [ 'class', 'population', 'pcl / perl', 'what the clock holds', 'date', 'tree', 'source' ], rows => [ rec('classes.tsv') ] } }
sub t_jshost  { return { title => 'What a JavaScript host gives and lacks, as docs/js-target-plan.md says it', cols => [ 'need', 'verdict', 'what the document says', 'section' ], rows => [ rec('js-host.tsv') ] } }

# ── layers ───────────────────────────────────────────────────────────────
# The layer of a file; undef = it says nothing about a fix (tests, baselines,
# generated artifacts, records).
sub layer_of {
    my ($f) = @_;
    return undef if $f =~ m{^(?:Pl/t|tools/t|perl-tests|baselines|everyday|ir-conform|dot-claude-in-home-dir|briefs-and-rules-for-claude-subagents|docs/ir-op-inventory)};
    return undef if $f =~ m{^cl/pcl-(?:pack|mro|warnings|uniprops)\.lisp$};
    return 'harness and tools' if $f =~ m{^(?:tools/|cl/pcl-test\.lisp|cl/skip-registry|\.github/|\.claude/)};
    return 'runtime' if $f =~ m{^cl/};
    return 'shims' if $f =~ m{^lib/};
    return 'parser and scoping' if $f =~ m{^vendor/PPI|^Pl/(?:Parser|PExpr|Binder|Environment|ProtoCache|PPI\w*|VendorPPI|InterpScan|StringInterpolation|TokenUtils|AskPerl)\b};
    return 'code generation' if $f =~ m{^Pl/|^pl2cl$};
    return 'docs' if $f =~ m{^docs/|\.md$};
    return 'harness and tools';
}

sub t_layers {
    my $T = tasks();
    my @closed = grep { $_->{shut} && $_->{shut} ge $since } values %{ $T->{t} };
    my %want = map { $_->{id} => {} } @closed;
    my (@ids, %n, $no_id, $all);
    ($no_id, $all) = (0, 0);
    for (git('log', '--no-merges', "--since=$since", '--format=%s')) { $all++; $no_id++ if !/#\d/ }
    for (git('log', '--no-merges', "--since=$since", '--numstat', '--no-renames', '--format=C %s', '--', qw(Pl cl lib tools vendor docs pl2cl .github))) {
        if (/^C (.*)/) { my %i = map { $_ => 1 } $1 =~ /#(\d+)/g; @ids = keys %i; next }
        my ($add, $del, $f) = /^(\d+|-)\t(\d+|-)\t(.*)$/ or next;
        my $l = layer_of($f) // next;
        $_ = $_ eq '-' ? 0 : $_ for $add, $del;
        # A commit that names several tasks is shared out between them.
        for (grep { $want{$_} } @ids) { $want{$_}{$l} += ($add + $del) / @ids }
    }
    my (%main, %touch, $un);
    $un = 0;
    for my $id (keys %want) {
        my %l = %{ $want{$id} };
        delete $l{docs} if keys %l > 1;
        if (!%l) { $un++; next }
        my ($m) = sort { $l{$b} <=> $l{$a} || $a cmp $b } keys %l;
        $main{$m}++; $touch{$_}++ for keys %l;
    }
    my $att = @closed - $un;
    my @L = ('parser and scoping', 'code generation', 'runtime', 'shims', 'harness and tools', 'docs');
    return { title => 'Tasks with a closing date from ' . $since . ' on: ' . @closed . ', of them ' . $un . " that no commit subject names with a file of a layer; commits in the span: $all, without a task number in the subject: $no_id",
             cols => [ 'layer', 'tasks whose changed lines are mostly here', '% of the attributed', 'tasks that touch it' ],
             rows => [ map { [ $_, $main{$_} // 0, pct($main{$_} // 0, $att), $touch{$_} // 0 ] } @L ] };
}

sub t_sizes {
    my (@f, %tot);
    my $add = sub {
        my ($path, $what) = @_;
        open my $h, '<:raw', "$root/$path" or return;
        my $n = 0; $n++ while <$h>;
        push @f, [ $path, $n, $what ]; $tot{$what} += $n;
    };
    for my $p (map { s{^\Q$root\E/}{}r } glob("$root/cl/*.lisp")) { $add->($p, $p =~ /pcl-(?:pack|mro|warnings|uniprops)/ ? 'cl: generated or data' : $p =~ /pcl-test|skip-reg/ ? 'cl: test layer' : 'cl: runtime') }
    $add->($_, 'Pl: ' . (layer_of($_) // 'other')) for map { s{^\Q$root\E/}{}r } glob("$root/Pl/*.pm $root/Pl/*/*.pm");
    @f = sort { $b->[1] <=> $a->[1] } @f;
    return ({ title => 'Lines by group', cols => [ 'group', 'lines' ], rows => [ map { [ $_, $tot{$_} ] } sort { $tot{$b} <=> $tot{$a} } keys %tot ] },
            { title => 'The twenty longest files', cols => [ 'file', 'lines', 'group' ], rows => [ @f[ 0 .. ($#f < 19 ? $#f : 19) ] ] });
}

# ── the host's shape in the IR ───────────────────────────────────────────
sub t_hostshape {
    my (%pop, %head);
    for (rec('ir-emitted.tsv')) { my ($k, $n, @v) = @$_; if ($k eq 'POP') { $pop{$n} = \@v } else { $head{$n} = \@v } }
    # The inventory: name -> family, contract; the family's rule from the .md.
    my (%fam, %con, %rule, %names, $cur);
    for (split /\n/, slurp("$root/docs/ir-op-inventory.tsv") // die "where-we-are.pl: no docs/ir-op-inventory.tsv\n") {
        next if /^#/ || /^name\t/;
        my @f = split /\t/, $_, -1;
        $fam{ $f[0] } = $f[2]; $con{ $f[0] } = $f[4] ne 'UNCLASSIFIED'; $names{ $f[2] }++;
    }
    for (split /\n/, slurp("$root/docs/ir-op-inventory.md") // '') {
        if (/^## (.+?) \(\d+\)/) { $cur = $1 }
        elsif (defined $cur && !$rule{$cur} && /^ir-spec §10 row/) { $rule{$cur} = /expands? to exactly/ ? 'expansion' : 'rule' }
        elsif (defined $cur && !$rule{$cur} && /^\*No ir-spec §10 row/) { $rule{$cur} = /ir-spec §/ ? 'elsewhere' : 'none' }
    }
    my %LABEL = (rule => 'a meaning row in ir-spec 10', expansion => 'an ir-spec 10 row that defines it by its Lisp expansion',
                 elsewhere => 'no row; the inventory points at another ir-spec section', none => 'no row and no pointer');
    my (%n, %used, %occ);
    for my $name (keys %fam) {
        my $r = $rule{ $fam{$name} } // 'none';
        $n{$r}++;
        my $h = $head{$name} // next;
        my $o = $h->[0] + $h->[2] + $h->[4];
        $used{$r}++ if $o; $occ{$r} += $o;
    }
    my $tot = 0; $tot += $_ for values %occ;
    my @host = grep { !exists $fam{$_} && !/^pl-/ } keys %head;    # pl-NAME is a Perl sub
    my $hocc = sub { my $s = 0; $s += $_->[0] + $_->[2] + $_->[4] for map { $head{$_} } @_; return $s };
    my @census = split /\n/, slurp("$REC/seam-census.md") // '';
    my ($totals) = grep { /^Totals:/ } @census;
    $totals = '' if !defined $totals;
    my ($expr, $seam) = $totals =~ /\*\*(\d+) expressions.*?\*\*(\d+) seam/;
    my @kind = map { /^\| (\d+) \| `(\w+:\S+|Plain)` \|/ ? [ $2, $1 ] : () } grep { /`(?:Include|Scheduled|Sub|Break|End|Data|Plain)\b/ } @census;
    my @raw;
    for my $f (sort map { s{^\Q$root\E/}{}r } glob("$root/Pl/*.pm")) {
        next if $f eq 'Pl/CLForm.pm';
        my $c = () = (slurp("$root/$f") // '') =~ /^(?!\s*#).*?\bPl::CLForm(?:::|->)raw(?:_wrap)?\b/mg;
        push @raw, [ $f, $c ] if $c;
    }
    my @t = ({ title => 'Pieces of Lisp TEXT the data form of the IR still carries (p-cl-text, at any depth), per population', cols => [ 'population', 'files', 'refused', 'top-level forms', @TEXT_KIND, 'files with an initialiser or code', '%', 'files with code', '%' ],
               rows => [ map { [ $_, @{ $pop{$_} }[ 0 .. 6 ], pct($pop{$_}[6], $pop{$_}[0]), $pop{$_}[7], pct($pop{$_}[7], $pop{$_}[0]) ] } sort keys %pop ] },
             { title => 'The exported vocabulary (' . keys(%fam) . ' names, ' . (grep { $con{$_} } keys %con) . ' with a Contract tail) by how its meaning is given: names, names met in the three populations, their occurrences',
               cols => [ 'the meaning is given by', 'names', 'names met', 'occurrences', '% of occurrences' ],
               rows => [ map { [ $LABEL{$_}, $n{$_} // 0, $used{$_} // 0, $occ{$_} // 0, pct($occ{$_} // 0, $tot) ] } qw(rule expansion elsewhere none) ] },
             { title => 'Plain host (Common Lisp) or compiler-made names in head position: ' . @host . ' names, ' . $hocc->(@host) . ' occurrences; the fifteen most frequent', cols => [ 'name', 'occurrences' ],
               rows => [ map { [ $_, $hocc->($_) ] } grep { defined } (sort { $hocc->($b) <=> $hocc->($a) || $a cmp $b } @host)[ 0 .. 14 ] ] });
    push @t, { title => "Statements lowered through the v1 text seam (perl-tests): $seam beside $expr expressions", cols => [ 'kind', 'statements' ], rows => \@kind } if defined $seam;
    push @t, { title => 'Call sites that wrap Lisp text as a form (Pl::CLForm raw / raw_wrap, fully named)', cols => [ 'file', 'sites' ], rows => \@raw };
    return @t;
}

# ── the call (last: the tables above it are read at run time) ───────────
if ($cmd eq 'scan-ns') { scan_ns(); exit 0 }
if ($cmd eq 'scan-ir') { scan_ir(); exit 0 }
my $sub = $TABLE{$cmd} or die "where-we-are.pl: no table '$cmd' (", join(' ', sort keys %TABLE), ")\n";
emit($_) for $sub->();
exit 0;
