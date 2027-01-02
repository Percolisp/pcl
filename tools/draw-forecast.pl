#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later
#
# draw-forecast.pl -- what the sample draws say about the causes NOT SEEN YET
# (#8506, s556p2; docs/details-plan-s556.md section 3).
#
#   tools/draw-forecast.pl > baselines/details-plan-s556/forecast.tsv
#
# RECORDS ONLY: the cause tables as their CENSUS wrote them (`git show
# SHA:baselines/X-causes.tsv`: later edits take fixed rows out), the manifests
# (names of ADMITTED units only) and the task store (the silent mark, the
# frequency, duplicate_of).  A new draw is one line of @DRAWS.  A cause = a key
# of the cause column (`#A + #B` gives two); HARNESS rows are not causes; a
# duplicate counts as the task it duplicates.  Output: section, draw, class,
# measure, value, low, high, note.  Intervals are 95 %.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin/lib";
use Digest::SHA qw(sha256_hex);
use JSON::PP;
use Module::CoreList;
use PCLPaths;
use PCLTriage qw(silent_marked default_store);
binmode STDOUT, ':utf8';

my $ROOT  = PCLPaths::root($FindBin::Bin);
my $STORE = default_store();

# label, corpus, kind, census commit, units judged by the one run, date, code, ids filed by its census
my @DRAWS = map { my %d; @d{qw(label corpus kind sha n date code filed)} = @$_; \%d } (
    ['Rosetta', 'rosetta', 1, 'de929bec1', 650, '2026-11-27', -111, [[5460, 5471], [5500, 5518], [5560, 5561]]],
    ['PWC-A',   'pwc',     1, 'c2afbf019', 472, '2026-12-01', -123, [[5881, 5891]]],
    ['PWC-A2',  'pwcb',    1, '7f619c9fb', 124, '2026-12-26', -192, []],
    ['PWC-IN',  'pwcin',   2, 'fe516cded', 242, '2026-12-05', -133, [[6040, 6041]]],
    ['PWC-FED', 'pwcfed',  2, 'a01e107b0', 298, '2026-12-24', -162, [[7320, 7320]]],
    ['CPAN-R',  'cpanr',   3, 'cac032ad8', 136, '2026-12-06', -136, [[6140, 6157]]],
    ['CPAN-R2', 'cpanrb',  3, 'e8887f9bc', 127, '2026-12-22', -155, [[6970, 6984]]],
    ['CPAN-R3', 'cpanrc',  3, '988ce671b', 128, '2026-12-24', -166, [[7400, 7415]]],
    ['CPAN-R4', 'cpanrd',  3, '76b6b0825', 132, '2026-12-27', -197, [[8620, 8631]]],
    ['CPAN-R5', 'cpanre',  3, '6c2b0fa99', 143, '2027-01-02', -220, [[9400, 9410]]],
    ['CPAN-D',  'cpand',   4, '85bb51868',  94, '2026-12-18', -148, [[6620, 6647]]],
    ['CPAN-D2', 'cpandb',  4, '9ada301e1',  93, '2026-12-24', -166, [[7420, 7434]]],
    ['CPAN-D3', 'cpandc',  4, 'b22b66125',  90, '2026-12-27', -197, [[8650, 8666]]],
    ['CPAN-D4', 'cpandd',  4, '0b15e3c9f',  85, '2027-01-02', -220, [[9430, 9435]]],
    ['CPAN-X',  'cpanx',   5, '4bbc1262d', 100, '2026-12-22', -155, [[6991, 7004]]],
    ['CPAN-X2', 'cpanxb',  5, 'b4a957582', 100, '2026-12-24', -166, [[7440, 7446]]],
    ['CPAN-X3', 'cpanxc',  5, '5df9535ca',  99, '2027-01-02', -217, [[9360, 9363]]],
);
my %BY = map { $_->{label} => $_ } @DRAWS;
my @PAIRS = (['PWC-A', 'PWC-A2'], ['PWC-IN', 'PWC-FED'], ['CPAN-R', 'CPAN-R2'], ['CPAN-R2', 'CPAN-R3'], ['CPAN-R3', 'CPAN-R4'], ['CPAN-R4', 'CPAN-R5'],
             ['CPAN-D', 'CPAN-D2'], ['CPAN-D2', 'CPAN-D3'], ['CPAN-D3', 'CPAN-D4'], ['CPAN-X', 'CPAN-X2'], ['CPAN-X2', 'CPAN-X3']);
# one cause under two keys, not said by a duplicate_of field: #6158 is the confirm-row of #2500;
# #6984 is the task of the entry ns-use-bytes; ns-lvalue-subs the entry that lists #6979.
my %SAME = ('#6158' => '#2500', 'NS:ns-use-bytes' => '#6984', 'NS:ns-lvalue-subs' => '#6979');
my @CLASSES = qw(all ours ordinary-silent ordinary-loud rare-silent rare-loud listed);

# ---- reading ----
sub slurp_cmd { my @c = @_; open my $h, '-|', @c or die "cannot run @c: $!"; local $/; my $x = <$h>; close $h or die "failed: @c"; return $x }
sub causes_at {
    my ($d, $sha) = @_;
    my @rows;
    for my $l (split /\n/, slurp_cmd('git', '-C', $ROOT, 'show', "$sha:baselines/$d->{corpus}-causes.tsv")) {
        next if $l =~ /^\s*(?:#|$)/;
        my @f = split /\t/, $l;
        my ($unit) = $d->{kind} < 3 ? $f[0] =~ m{^\w+/(.+)} : $f[0] =~ m{^\w+/([^/]+)/};
        my ($keys, $note) = $f[4] =~ /^(.*?) -- (.*)/ ? ($1, $2) : ($f[4], '');
        next if $keys =~ /^HARNESS/;
        push @rows, { unit => $unit, keys => [map { norm($_) } $keys =~ /(#\d+|NS:[\w-]+)/g], note => $note };
    }
    return \@rows;
}
my %task;
sub task {
    my ($id) = @_;
    return $task{$id} //= do {
        open my $h, '<:raw', "$STORE/$id.json" or die "draw-forecast: no task $id in $STORE: $!\n";
        local $/;
        JSON::PP->new->utf8->decode(scalar <$h>);
    };
}
sub norm {
    my ($k) = @_;
    $k = $SAME{$k} // $k;
    return $k if $k !~ /^#(\d+)/;
    my $dup = task($1)->{duplicate_of} // '';
    return $dup =~ /^#?(\d+)/ ? "#$1" : $k;
}
# A loud task without a frequency counts as ordinary, as the triage does for a silent one.
sub class_of {
    my ($k) = @_;
    return 'listed' if $k =~ /^NS:/;
    my $t = task($k =~ /(\d+)/);
    return (($t->{frequency} // 'ordinary') eq 'rare' ? 'rare' : 'ordinary')
         . (silent_marked($t->{subject}, $t->{description} // '') ? '-silent' : '-loud');
}
sub in_class { my ($k, $c) = @_; my $x = class_of($k); return $c eq 'all' || $c eq $x || ($c eq 'ours' && $x ne 'listed') }
sub units_in_order {
    my ($d) = @_;
    open my $h, '<', "$ROOT/baselines/$d->{corpus}-corpus.tsv" or die $!;
    my (%u, %clos);
    while (<$h>) {
        if (/^# closure: (\S+)\t\w\t([^\t\n]*)/) { $clos{$1} = [map { s/-v?[\d._]+\z//r } split ' ', $2]; next }
        next if /^#/;
        my ($p) = split /\t/;
        my ($unit) = $d->{kind} < 3 ? $p =~ m{^\w+/(.+)} : $p =~ m{^\w+/([^/]+)/};
        $u{$unit} = 1;
    }
    $d->{closure} = \%clos;
    return $d->{kind} < 3 ? [sort keys %u] : [map { $_->[1] } sort { $a->[0] cmp $b->[0] } map { [sha256_hex("cpanr-s547:$_"), $_] } keys %u];
}

# ---- the arithmetic ----
sub pois_cdf { my ($k, $l) = @_; my ($t, $s) = (exp(-$l), 0); for my $i (0 .. $k) { $s += $t; $t *= $l / ($i + 1) } return $s }
sub bisect { my ($f) = @_; my ($a, $b) = (0, 500); for (1 .. 80) { my $m = ($a + $b) / 2; $f->($m) ? ($a = $m) : ($b = $m) } return $a }
sub pois_ci { my ($k) = @_; return ($k ? bisect(sub { 1 - pois_cdf($k - 1, $_[0]) < 0.025 }) : 0, bisect(sub { pois_cdf($k, $_[0]) > 0.025 })) }
# Chao's estimate, the bias-corrected incidence form (Chao2): S + (m-1)/m * Q1(Q1-1) / (2(Q2+1)); log-normal interval.
sub chao {
    my ($s, $q1, $q2, $m) = @_;
    my $a  = ($m - 1) / $m;
    my $f0 = $a * $q1 * ($q1 - 1) / (2 * ($q2 + 1));
    return ($s, $s, undef) if $f0 <= 0;               # under two singletons: no estimate
    my $v = $a * $q1 * ($q1 - 1) / (2 * ($q2 + 1)) + $a**2 * $q1 * (2 * $q1 - 1)**2 / (4 * ($q2 + 1)**2)
          + $a**2 * $q1**2 * $q2 * ($q1 - 1)**2 / (4 * ($q2 + 1)**4);
    my $c = exp(1.96 * sqrt(log(1 + $v / $f0**2)));
    return ($s + $f0, $s + $f0 / $c, $s + $f0 * $c);
}
sub f2 { my ($x) = @_; return $x eq int($x) ? $x : sprintf '%.2f', $x }
sub row { my @r = @_; $#r = 7; print join("\t", map { !defined $_ ? '' : /^-?[\d.]+(?:e-?\d+)?\z/ ? f2($_) : $_ } @r), "\n" }
sub counts {    # of { cause => { unit => 1 } }: S, Q1, Q2, Q3+, incidences
    my ($c, $class) = @_;
    my @n = map { scalar keys %{ $c->{$_} } } grep { in_class($_, $class) } keys %$c;
    my $u = 0; $u += $_ for @n;
    return (scalar @n, scalar(grep { $_ == 1 } @n), scalar(grep { $_ == 2 } @n), scalar(grep { $_ > 2 } @n), $u, \@n);
}

# ---- output ----
chomp(my $head = slurp_cmd('git', '-C', $ROOT, 'rev-parse', '--short', 'HEAD'));
print "# forecast.tsv -- #8506 (s556p2): the discovery curves and the unseen causes, per draw.  Section 3 of docs/details-plan-s556.md.\n",
      "# Made by tools/draw-forecast.pl (its header says from what), @{[ (localtime)[5] + 1900 ]}-@{[ sprintf '%02d-%02d', (localtime)[4] + 1, (localtime)[3] ]}, tree $head; the task store as of that day.\n",
      "# section\tdraw\tclass\tmeasure\tvalue\tlow95\thigh95\tnote\n";
for my $d (@DRAWS) {
    $d->{rows}  = causes_at($d, $d->{sha});
    $d->{order} = units_in_order($d);
    for my $r (@{ $d->{rows} }) { $d->{c}{$_}{ $r->{unit} } = 1 for @{ $r->{keys} } }
}
# (a) the discovery curve: causes seen in the order the rule drew the units, and in a random order (rarefaction)
for my $d (@DRAWS) {
    my (%seen, %by, $i);
    for my $k (keys %{ $d->{c} }) { push @{ $by{$_} }, $k for keys %{ $d->{c}{$k} } }
    my $N = @{ $d->{order} };
    my %known = map { $_ => 1 } @{ $d->{order} };
    for my $u (keys %by) { die "draw-forecast: $d->{label}: $u is not in the manifest\n" if !$known{$u} }
    for my $q (1 .. 4) {
        my $m = int($N * $q / 4 + 0.5);
        my %s = map { $_ => 1 } map { @{ $by{$_} // [] } } @{ $d->{order} }[0 .. $m - 1];
        for my $class ('all', 'ours', 'ordinary-silent') {
            my $exp = 0;
            for my $n (@{ (counts($d->{c}, $class))[5] }) { my $p = 1; $p *= ($N - $m - $_) / ($N - $_) for 0 .. $n - 1; $exp += 1 - ($p < 0 ? 0 : $p) }
            row('curve', $d->{label}, $class, "causes after $m units", scalar(grep { in_class($_, $class) } keys %s), undef, undef, sprintf 'random order: %.1f', $exp);
        }
    }
}
# (b), (c) the frequencies and the estimates
sub estimates {
    my ($label, $c, $m, $note) = @_;
    for my $class (@CLASSES) {
        my ($s, $q1, $q2, $q3, $u) = counts($c, $class);
        row('freq', $label, $class, 'causes seen S', $s, undef, undef, "in 1 unit $q1, in 2 $q2, in 3+ $q3; $m units$note");
        next if !$s;
        my ($e, $lo, $hi) = chao($s, $q1, $q2, $m);
        row('chao', $label, $class, 'causes in all, at least', $e, $lo, $hi, defined $hi ? sprintf("unseen %.0f", $e - $s) : "no estimate: fewer than two causes met once");
        my ($a, $b) = pois_ci($q1);
        row('good-turing', $label, $class, 'unseen causes met per 100 further units', 100 * $q1 / $m, 100 * $a / $m, 100 * $b / $m,
            sprintf 'share of cause meetings that would be new f1/n = %d/%d = %.0f %%', $q1, $u, 100 * $q1 / $u);
    }
}
estimates($_->{label}, $_->{c}, $_->{n}, '') for @DRAWS;
# the script draws once more with the AUTHOR as the unit
for my $l ('PWC-A', 'PWC-IN') {
    my $d = $BY{$l}; my (%c, %a);
    my $au = sub { $_[0] =~ /^\d+-c\d+-(.+?)(?:-(?:ch|week|perl)\b.*)?\z/ ? $1 : die "no author in $_[0]\n" };
    $a{ $au->($_) } = 1 for @{ $d->{order} };
    for my $k (keys %{ $d->{c} }) { $c{$k}{ $au->($_) } = 1 for keys %{ $d->{c}{$k} } }
    estimates("$l by author", \%c, scalar(keys %a), ' (authors)');
}
# the estimator scored on the draw that followed: Good-Toulmin, sum over k of (-1)^(k+1) t^k Q_k, t = n2 / n1 cut at 1
for my $p (@PAIRS) {
    my ($x, $y) = map { $BY{$_} } @$p;
    my %fresh = map { $_ => 1 } @{ $y->{order} };
    delete @fresh{ @{ $x->{order} } };                    # PWC-FED holds programs PWC-IN had
    my $n2 = keys(%fresh) < @{ $y->{order} } ? keys %fresh : $y->{n};
    my %new;
    for my $k (keys %{ $y->{c} }) { my @u = grep { $fresh{$_} } keys %{ $y->{c}{$k} }; $new{$k} = 1 if @u && !$x->{c}{$k} }
    for my $class (@CLASSES) {
        my $n = (counts($x->{c}, $class))[5];
        my $t = $n2 / $x->{n}; $t = 1 if $t > 1;
        my ($g, $v) = (0, 0);
        for my $k (@$n) { $g -= (-$t)**$k; $v += $t**(2 * $k) }
        row('hindcast', "$p->[0] -> $p->[1]", $class, 'causes the second draw shows and the first did not', scalar(grep { in_class($_, $class) } keys %new),
            undef, undef, sprintf 'predicted from the first %.1f +- %.1f, t = %.2f', $g, 1.96 * sqrt $v, $t);
    }
    my @l1 = grep { /^NS:/ } keys %{ $x->{c} }; my @l2 = grep { /^NS:/ } keys %{ $y->{c} };
    my $both = grep { $x->{c}{$_} } @l2;
    row('recapture', "$p->[0] -> $p->[1]", 'listed', 'listed entries in all (Chapman)', (@l1 + 1) * (@l2 + 1) / ($both + 1) - 1, undef, undef,
        sprintf '%d then %d, %d in both; a listed entry is seldom fixed, so this pair is close to a clean recapture', scalar @l1, scalar @l2, $both);
}
# the rate of NEW ordinary silent wrongs a census FILES (with a row or behind one), and the chance the next draw files none
my %filed;
for my $d (@DRAWS) {
    my @ids = map { $_->[0] .. $_->[1] } @{ $d->{filed} };
    @ids = grep { -e "$STORE/$_.json" && (task($_)->{duplicate_of} // '') !~ /^#/ } @ids;
    for my $class ('ordinary-silent', 'ordinary-loud', 'rare-silent') {
        my @k = grep { class_of("#$_") eq $class && task($_)->{subject} !~ /^HARNESS|corpus tooling/ } @ids;
        my $n = $d->{label} eq 'PWC-FED' ? 125 : $d->{n};
        my ($lo, $hi) = pois_ci(scalar @k);
        row('filed', $d->{label}, $class, 'new tasks per 100 units', 100 * @k / $n, 100 * $lo / $n, 100 * $hi / $n, scalar(@k) . " in $n: " . join ' ', @k);
        $filed{ $d->{label} }{$class} = [scalar @k, $n];
    }
}
for my $g (['kind 1, now', 100, 'PWC-A2'], ['kind 2, now', 100, 'PWC-FED'], ['kinds 1 + 2, now', 100, 'PWC-A2', 'PWC-FED'], ['kind 3, now', 128, 'CPAN-R2', 'CPAN-R3', 'CPAN-R4', 'CPAN-R5'],
           ['kind 4, now', 90, 'CPAN-D2', 'CPAN-D3', 'CPAN-D4'], ['kind 5, now', 100, 'CPAN-X2', 'CPAN-X3'], ['kinds 3 to 5, now', 100, 'CPAN-R2', 'CPAN-R3', 'CPAN-R4', 'CPAN-R5', 'CPAN-D2', 'CPAN-D3', 'CPAN-D4', 'CPAN-X2', 'CPAN-X3'],
           ['kinds 3 to 5, first draws', 100, 'CPAN-R', 'CPAN-D', 'CPAN-X']) {
    my ($name, $next, @l) = @$g;
    my ($k, $n) = (0, 0);
    for (@l) { $k += $filed{$_}{'ordinary-silent'}[0]; $n += $filed{$_}{'ordinary-silent'}[1] }
    my ($lo, $hi) = pois_ci($k);
    row('rate', $name, 'ordinary-silent', 'new tasks per 100 units', 100 * $k / $n, 100 * $lo / $n, 100 * $hi / $n, "$k in $n units");
    row('rate', $name, 'ordinary-silent', "chance in % that a draw of $next files none, the rate unchanged", 100 * ($n / ($n + $next))**($k + 0.5), undef, undef, 'k and its error both counted (Poisson, Jeffreys prior)');
}
# if the rate falls as 1 / (units read) -- what a long flat tail of causes, each fixed when met, gives -- the k tasks of the
# units M0 .. M1 fix its one constant; the draws until a draw is as likely clean as not (0.69 expected)
for my $g (['kind 3', 128, 136, 666, 15], ['kind 4', 90, 94, 362, 11], ['kind 5', 100, 100, 299, 2]) {
    my ($name, $next, $m0, $m1, $k) = @$g;
    my @d = map { my $a = $_ / log($m1 / $m0); my ($i, $m) = (0, $m1); while ($a * log(($m + $next) / $m) > log 2) { $m += $next; $i++ } $i + 1 } $k, pois_ci($k);
    row('decline', $name, 'ordinary-silent', "the draw (of $next) that is first as likely clean as not, IF the rate falls as 1/units", @d, "$k tasks between unit $m0 and unit $m1; a rate that does not fall never gets there");
}
row('needed', '-', 'ordinary-silent', "clean units that show a rate below $_ per 100 (95 %, one-sided)", 300 / $_, undef, undef, 'none found; ' . sprintf('%.0f units with one found', 474.4 / $_)) for 0.5, 1, 2, 3, 5;
# the causes that came to light BEHIND the census: keys a table gained by edit afterwards
for my $d (@DRAWS) {
    my %later;
    for my $sha (split /\n/, slurp_cmd('git', '-C', $ROOT, 'log', '--format=%h', "$d->{sha}..HEAD", '--', "baselines/$d->{corpus}-causes.tsv")) {
        for my $r (@{ causes_at($d, $sha) }) { for my $k (@{ $r->{keys} }) { $later{$k} = 1 if !$d->{c}{$k} } }
    }
    my %gone = %{ $d->{c} };
    for my $r (@{ causes_at($d, 'HEAD') }) { delete $gone{$_} for @{ $r->{keys} } }
    row('behind', $d->{label}, 'all', 'causes that entered the table after its census', scalar(keys %later), undef, undef,
        scalar(keys %gone) . ' of the ' . keys(%{ $d->{c} }) . ' first ones left it; entered: ' . join ' ', sort keys %later);
}
# (d) where the failing statement stands (baselines/details-plan-s556/forecast-where.tsv, a hand reading) and how many closures load it
open my $w, '<', "$ROOT/baselines/details-plan-s556/forecast-where.tsv" or die "draw-forecast: no forecast-where.tsv: $!";
my (%where, %load, $closures);
for my $l (qw(CPAN-D CPAN-D2 CPAN-D3 CPAN-D4 CPAN-X CPAN-X2 CPAN-X3)) { for my $c (values %{ $BY{$l}{closure} }) { $closures++; my %s = map { $_ => 1 } @$c; $load{$_}++ for keys %s } }
while (<$w>) {
    chomp; next if /^#/;
    my ($l, $dist, $key, $loc, $culprit) = split /\t/;
    die "draw-forecast: no such pair: $_\n" if !$BY{$l}{c}{ norm($key) }{$dist};
    die "draw-forecast: $culprit is not in the closure of $dist\n" if $loc eq 'closure' && $culprit ne '?' && !grep { $_ eq $culprit } @{ $BY{$l}{closure}{$dist} };
    $where{$l}{"$dist\t" . norm($key)} = [$loc, $culprit];
}
my ($agree, $asked) = (0, 0);
for my $l (qw(CPAN-D CPAN-D2 CPAN-D3 CPAN-D4 CPAN-X CPAN-X2 CPAN-X3)) {
    my $d = $BY{$l};
    my (%pairs, %cause, %once, %machine);
    for my $r (@{ $d->{rows} }) {
        for my $k (@{ $r->{keys} }) {
            my $e = $where{$l}{"$r->{unit}\t$k"} or die "draw-forecast: $l $r->{unit} $k has no row in forecast-where.tsv\n";
            next if $pairs{"$r->{unit}\t$k"}++;
            $cause{$k}{ $e->[0] }{ $r->{unit} } = 1;
            my $m = 'own';                                     # the second reader: a program, on the census note alone
            for my $mod ($r->{note} =~ /\b([A-Z]\w*(?:::\w+)*)/g) {
                (my $n = $mod) =~ s/::/-/g;
                if (grep { my $c = $_; $n eq $c || index($n, "$c-") == 0 } @{ $d->{closure}{ $r->{unit} } }) { $m = 'closure'; last }
                $m = 'core' if $mod =~ /::/ && Module::CoreList::is_core($mod);
            }
            if ($e->[0] ne 'unknown') { $asked++; $m eq $e->[0] ? $agree++ : $ENV{DF_DISAGREE} && warn "$l $r->{unit} $k hand $e->[0] program $m: $r->{note}\n" }
        }
    }
    my (@wt, %seen_c);
    for my $e (values %{ $where{$l} }) { push @wt, $load{ $e->[1] } if $e->[0] eq 'closure' && $e->[1] ne '?' && !$seen_c{ $e->[1] }++ }
    @wt = sort { $a <=> $b } @wt;
    row('weight', $l, 'all', "closures (of $closures) that load a culprit of this draw, median", $wt[$#wt / 2], $wt[0], $wt[-1], scalar(@wt) . ' culprits, ' . grep({ $_ >= 10 } @wt) . ' loaded by 10 or more; low and high are the extremes');
    my (%n, %u);
    for my $k (keys %cause) { for my $loc (keys %{ $cause{$k} }) { $n{$loc} += keys %{ $cause{$k}{$loc} }; $u{$loc}++ if keys %{ $d->{c}{$k} } == 1 } }
    my ($pn, $pu) = (0, 0); $pn += $_ for values %n; $pu += $_ for values %u;
    row('where', $l, 'all', "cause meetings whose failing statement stands: $_", $n{$_} // 0, undef, undef, sprintf '%.0f %% of %d', 100 * ($n{$_} // 0) / $pn, $pn),
    row('where', $l, 'all', "causes met ONCE (the unseen mass) that stand: $_", $u{$_} // 0, undef, undef, sprintf '%.0f %% of %d', 100 * ($u{$_} // 0) / $pu, $pu) for qw(own closure core unknown);
}
row('where', 'all', 'all', 'hand reading and program reading agree, %', 100 * $agree / $asked, undef, undef, "$agree of $asked pairs, `unknown' left out");
my ($loads, $ones) = (0, 0); for (values %load) { $loads += $_; $ones++ if $_ == 1 }
row('weight', 'all', '-', 'chance in % that a dependency a further closure loads is one no closure held (Good-Turing)', 100 * $ones / $loads, undef, undef, "$ones of " . keys(%load) . " dependencies are in one closure only; $loads loads");
my %cul;
for my $l (keys %where) { for my $p (keys %{ $where{$l} }) { my ($loc, $c) = @{ $where{$l}{$p} }; next if $loc ne 'closure' || $c eq '?'; my ($dist, $k) = split /\t/, $p; $cul{"$c\t$k"}{"$l $dist"} = 1 } }
for my $x (sort { ($load{ (split /\t/, $b)[0] } // 0) <=> ($load{ (split /\t/, $a)[0] } // 0) || $a cmp $b } keys %cul) {
    my ($c, $k) = split /\t/, $x;
    row('weight', $c, class_of($k), "closures (of $closures) that load it", $load{$c} // 0, undef, undef, "$k broke " . keys(%{ $cul{$x} }) . ' distributions');
}
# the data: every cause of every census
for my $d (@DRAWS) {
    for my $k (sort { keys %{ $d->{c}{$b} } <=> keys %{ $d->{c}{$a} } || $a cmp $b } keys %{ $d->{c} }) {
        row('cause', $d->{label}, class_of($k), $k, scalar keys %{ $d->{c}{$k} });
    }
}
