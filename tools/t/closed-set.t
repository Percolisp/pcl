#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# closed-set.t -- tools/closed-set/run-all and the batched mode of
# tools/closed-set/ClosedSet.pm on a two-row fixture table (batch s553t), and
# the shape and the keys of the real causes files.
#
# The fixture's cells tell perl from PCL by a fact neither will change: the
# length of a printed reference (a machine address against PCL's small ids).
# About 15 s: it runs PCL a dozen times.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin;
use lib "$FindBin::Bin/../closed-set", "$FindBin::Bin/../lib";
use ClosedSet;

my $root   = ClosedSet::pcl_root();
my $runall = "$root/tools/closed-set/run-all";
my $tmp    = tempdir(CLEANUP => 1);

sub spew { my ($f, $s) = @_; open my $o, '>', $f or die "$f: $!"; print $o $s; close $o; return }
sub sh { my $o = `@_ 2>&1 </dev/null`; return ($o, $? >> 8) }

# ── the fixture: ROWS good (the same under both), bad (differs), and column
# c6 of good, which stops a PCL program that is a BATCH while it is compiled:
# the cells after it in the batch must come back through the fallback.
mkdir "$tmp/tables";
spew("$tmp/tables/toy.pl", <<"EOP");
use strict; use warnings;
use FindBin; use lib '$root/tools/closed-set';
use ClosedSet;
EOP
open my $o, '>>', "$tmp/tables/toy.pl" or die;
print $o <<'EOP';
my $pre = "use strict; no warnings; my \$shared = 'S';\nsub ispcl { my \$x; return length(\\\$x) < 18 }\n";
sub cells {
  my @c;
  for my $i (1 .. 6) {
    push @c, ClosedSet::cell(id => "t-good-c$i", set => 'toy', name => 'good', shape => "c$i", pre => $pre,
      body => ($i == 6 ? 'BEGIN { my $x; if (length(\$x) < 18 && $0 =~ /batch\.pl\z/) { exit 3 } } ' : '')
            . "sub nm%N% { 'n$i' } \$shared .= $i; print \"\$shared \", nm%N%(), \"\\n\";");
    push @c, ClosedSet::cell(id => "t-bad-c$i", set => 'toy', name => 'bad', shape => "c$i", pre => $pre,
      body => 'print ispcl() ? "pcl\n" : "perl\n";');
  }
  push @c, ClosedSet::cell(id => 't-good-refused', set => 'toy', name => 'good', shape => 'c7', pre => $pre, body => 'my $x = ;');
  push @c, ClosedSet::cell(id => 't-good-exit', set => 'toy', name => 'good', shape => 'c8', pre => $pre, flags => 'rc01',
                           body => 'print "x\n"; die "gone\n";');
  return \@c;
}
ClosedSet::cli('toy', \&cells);
EOP
close $o;
my $causes = "$tmp/tables/causes-toy.tsv";
my $cmd = "$^X $runall --tables $tmp/tables --outdir $tmp/out --history $tmp/history.tsv --jobs 2";

# ── the two modes, cell by cell ─────────────────────────────────────────────
my ($g, $grc) = sh("$^X $tmp/tables/toy.pl gen $tmp/cells");
is($grc, 0, 'the fixture table generates') or diag($g);
my ($rows, $st) = ClosedSet::run_batched(tables => [ { dir => "$tmp/cells" } ], jobs => 2);
my ($solo)      = ClosedSet::run_batched(tables => [ { dir => "$tmp/cells", alone => 1 } ], jobs => 2);
is_deeply($rows->{"$tmp/cells"}, $solo->{"$tmp/cells"}, 'the batched mode gives the per-cell verdicts');
my %v = map { chomp(my $r = $_); my @f = split /\t/, $r; ($f[5] => $f[4]) } @{ $rows->{"$tmp/cells"} };
is(scalar(keys %v), 14, 'no cell is lost');
is($v{'t-good-c1'}, 'SAME',   'a cell that agrees');
is($v{'t-good-c5'}, 'SAME',   'a write to a shared lexical and a sub of one name do not reach the next cell');
is($v{'t-bad-c1'},  'SILENT', 'a cell that differs in silence');
is($v{'t-good-c6'}, 'SAME',   'the cell that stops its batch is answered alone');
is($v{'t-good-refused'}, 'PERL-REFUSES', 'a cell perl refuses is out, and does not refuse its batch');
like($v{'t-good-exit'}, qr{^(?:SAME|STDERR-ONLY)\z}, 'an uncaught die agrees (its message names the file: stderr may differ)');
cmp_ok(scalar(@{ $st->{fallback} }), '>=', 1, 'the fallback ran (' . @{ $st->{fallback} } . ' cells)');

# a call of run_batched ends the transpile servers it started (at most one per worker slot and flag)
{
  my $live = sub { return scalar grep { /--xserver\b.*pcl-closed-set-xs-$$-/ } split /\n/, qx{ps -ww -eo args} };
  my $n;
  for (1 .. 50) { $n = $live->(); last if !$n; select undef, undef, undef, 0.1 }
  is($n, 0, 'no transpile server outlives its run_batched');
}

# ── cells with module files: a directory each, run twice in a cache of its own ─
mkdir "$tmp/two";
{
  my $mark = q{my $d = $ENV{PCL_CACHE_DIR}; my $first = $d && !-e "$d/mark"; if ($first) { open my $o, '>', "$d/mark"; close $o }};
  my $mod  = { 'mods/TwCs.pm' => "package TwCs;\nuse Exporter 'import'; our \@EXPORT = ('twf');\nsub twf (\$) { return \"<\$_[0]>\" }\n1;\n" };
  my $use  = 'use TwCs; my @r = (twf 1, 2); print "@r\n"; ';
  my @t = map { { set => 'two', name => $_->[0], shape => 's', id => "w-$_->[0]", flags => $_->[1], files => $mod, src => "$_->[2]\n" } }
    [ equal   => '',           "use lib 'mods'; $use" ],
    [ iswitch => 'inc-switch', $use ],
    [ ienv    => 'inc-env',    $use ],
    [ warm    => '',           "$mark print \$first ? \"x\\n\" : \"y\\n\";" ],
    [ lost    => '',           "$mark print !\$d || \$first ? \"y\\n\" : \"x\\n\";" ],
    [ server  => '',           'print length($ENV{PCL_XSERVER} // "") ? "a server\n" : "none\n";' ],
    [ refused => '',           'my $x = ;' ];
  ClosedSet::write_cells("$tmp/two", \@t);
  my $both = sub { my ($r) = @_; return join ' ', map { chomp(my $l = $_); my @f = split /\t/, $l; "$f[1]=$f[4]" } @{ $r->{"$tmp/two"} } };
  my ($r) = ClosedSet::run_batched(tables => [ { dir => "$tmp/two" } ], jobs => 2);
  is($both->($r), 'equal=SAME iswitch=SAME ienv=SAME warm=SILENT>SAME lost=SAME>SILENT server=SAME refused=PERL-REFUSES',
     'cold and warm: equal, right only on the second run, right only on the first; mods/ by use lib, -I, PERL5LIB; no transpile server for a cell');
  my $a = ClosedSet::ask_cells(dir => "$tmp/two", jobs => 1, only => { 'w-equal' => 1 });
  is(join('', @$a), "equal\ts\tSAME\tSAME\tSAME\t-\tw-equal\n", 'the third run, with --ask-perl-about-imports');
  ok(!-e "$tmp/two/run/w-equal/cache", 'the cell\'s cache does not outlive it');
}

# ── run-all: NEW, an empty row, the exit status ─────────────────────────────
spew($causes, "# none\n");
my ($out, $rc) = sh($cmd);
is($rc, 1, 'NEW cells: exit status 1') or diag($out);
like($out, qr/^CLOSED-SETS: 7 of 13 cells identical to perl -- \S+ gen v2-\d+$/m, 'the steering line');
like($out, qr/^toy: 7 of 13   NEW 6   FIXED 0   EMPTY ROWS: bad \(0 of 6\)$/m, 'the table line names the empty row');
like($out, qr/^    EMPTY bad: 0 of 6 identical -- NEW x6$/m, 'the empty row is one line with its causes');
like($out, qr/^    NEW t-bad-c1 \(SILENT\)$/m, 'a NEW cell is named');

spew($causes, "DECIDED:ref-address\tname=^bad\$\tTOY\t6\n");
($out, $rc) = sh($cmd);
is($rc, 0, 'every differing cell keyed: exit status 0') or diag($out);
like($out, qr/NEW 0   FIXED 0/, '... and nothing moved');

spew($causes, "DECIDED:ref-address\tname=^bad\$\tTOY\t5\n");
($out, $rc) = sh($cmd);
is($rc, 1, 'more cells than the line stands for: exit status 1');
like($out, qr/NEW 1 /, '... counted as the excess');

spew($causes, "DECIDED:ref-address\tname=^bad\$\tTOY\t6\nDECIDED:ref-address\tname=^good\$\tTOY\t2\n");
($out, $rc) = sh($cmd);
is($rc, 0, 'a FIXED line does not fail the run');
like($out, qr/^    FIXED DECIDED:ref-address name=\^good\$: 2 -> 0$/m, '... and is named, with its count');

spew($causes, "DECIDED:ref-address\tname=^bad\$\tTOY\n");
($out, $rc) = sh($cmd);
isnt($rc, 0, 'a line without its number of cells is refused');
like($out, qr/no number of cells/, '... by name');
spew($causes, "DECIDED:ref-address\tname=^bad\$\tTOY\t6\n");

# ── --quick ─────────────────────────────────────────────────────────────────
my @c = map { my $n = $_; map { { id => "x-$n-$_", name => "r$n", shape => "s$_" } } 1 .. 20 } 1 .. 20;
my $q = ClosedSet::quick_third(\@c);
cmp_ok(scalar(keys %$q), '<', 200, '--quick is about a third (' . keys(%$q) . ' of 400)');
is_deeply(ClosedSet::quick_third([ reverse @c ]), $q, '... the same cells whatever the order');
my (%r, %s);
/^x-(\d+)-(\d+)$/ && ($r{$1} = $s{$2} = 1) for keys %$q;
is(keys(%r) . ' ' . keys(%s), '20 20', '... with every row and every column in it');
is(scalar(keys %{ ClosedSet::quick_third([ { id => 'only', name => 'a', shape => 'b' } ]) }), 1, '... a row of one cell too');

# ── --record ────────────────────────────────────────────────────────────────
($out, $rc) = sh("$cmd --quick --record");
is($rc, 2, '--record with --quick: refused') or diag($out);
like($out, qr/^--record REFUSED: .*third/m, '... saying why');
SKIP: {
  my $r = "$tmp/repo";
  mkdir $r; mkdir "$r/cl"; spew("$r/cl/pcl-runtime.lisp", ";\n"); spew("$r/new", "x\n");
  my (undef, $grc2) = sh("git -C $r init -q && git -C $r add cl && git -C $r -c user.name=t -c user.email=t\@t commit -qm t");
  skip 'no git here', 3 if $grc2;
  ($out, $rc) = sh("env PCL_ROOT=$r $cmd --record");
  is($rc, 2, '--record from a dirty tree: refused');
  like($out, qr/^--record REFUSED: the tree is dirty \(1 change/m, '... saying why');
  ok(!-e "$tmp/history.tsv", '... and nothing is written');
}

# ── the real causes files: shape, and keys as the verdict register's ────────
my $strict = ClosedSet::keys_are_strict($root);
for my $f (sort glob("$root/tools/closed-set/causes-*.tsv")) {
  my ($t) = $f =~ m{causes-([^/]+)\.tsv\z};
  my $rules = eval { ClosedSet::read_causes($f) };
  ok($rules, "causes-$t.tsv is readable") or do { diag($@); next };
  is(join(', ', map { $_->{line} } grep { ($_->{cells} // '') !~ /^[1-9]\d*\z/ } @$rules), '', "causes-$t.tsv: every line says how many cells it stands for");
  ok(-x "$root/tools/closed-set/$t.pl", "causes-$t.tsv has its table");
  TODO: {
    local $TODO = $strict ? undef : 'advisory in a git worktree: the task store is a checkout as old as the branch';
    is(join("\n", ClosedSet::key_problems($rules, $root)), '', "causes-$t.tsv: every task key is OPEN, every NS: id is live");
  }
}

done_testing();
