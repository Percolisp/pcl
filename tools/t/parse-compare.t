#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# parse-compare.t -- tools/parse-compare/run.sh and report.pl on three small files written here (docs/details-plan-s556.md
# section 4): two that PCL groups as perl does, and one that is also transpiled with a bent table (`||` tighter than `+`),
# whose statement the comparer must report -- a comparer that reports nothing is worth nothing if it cannot report.
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use lib "$RealBin/../lib";
use PCLPaths ();
use PCLConfine ();

my $root = PCLPaths::root("$RealBin/..");
my $dir = tempdir(CLEANUP => 1);
plan skip_all => 'bubblewrap (bwrap) is not installed, or its self-test fails here'
  if !PCLConfine::bwrap() || PCLConfine::self_test(cache => "$dir/confined", root => $root);
plan tests => 8;

my %file = (
  one   => "my (\$x, \$y) = (3, 4);\nprint \$x + \$y * 2 . \"\\n\";\nprint join(',', map { \$_ * 2 } grep { \$_ > 1 } \$x, \$y), \"\\n\";\n",
  two   => "sub f { return \$_[0] > 1 && \$_[0] < 9 ? 'in' : 'out' }\nmy %h = (a => [1, 2]);\nprint f(\$h{a}[1]), ' ', scalar(\@{ \$h{a} }), \"\\n\" if !\$h{b} or \$h{c};\n",
  three => "my (\$p, \$q) = (0, 5);\nmy \$r = 1;\nprint \$p || \$q + \$r, \"\\n\";\nprint \$q - \$r, \"\\n\";\n",
);
mkdir "$dir/src" or die $!;
my $list = '';
for my $n (sort keys %file) {
  open my $h, '>', "$dir/src/$n.pl" or die $!; print $h $file{$n}; close $h;
  $list .= join("\t", $n, 'fixture', "$n.pl", "$dir/src/$n.pl") . "\n";
}
open my $l, '>', "$dir/files.tsv" or die $!; print $l $list; close $l;
$ENV{PCL_CONFINED_DIR} = "$dir/confined";

my $tool = "$root/tools/parse-compare";
sub run { my @c = @_; open my $p, '-|', @c or die "@c: $!"; my $o = join '', <$p>; close $p; return ($o, $? >> 8) }

my ($out, $rc) = run("$tool/run.sh", "$dir/plain", '.', '', "$dir/files.tsv");
is($rc, 0, 'three files run') or diag($out);
($out, $rc) = run($^X, "$tool/report.pl", "$dir/plain");
is($rc, 0, 'PCL groups them as perl does') or diag($out);
like($out, qr/^PARSE-COMPARE: [1-9][0-9]* statements of 3 files compared, 0 differ$/m, 'and the summary says so');
like($out, qr/^parentheses\t[1-9]/m, 'parentheses were written from PCL trees');

($out, $rc) = run("$tool/run.sh", "$dir/bent", '^three$', 'P:||:prec=100', "$dir/files.tsv");
is($rc, 0, 'the third file runs with a bent table') or diag($out);
($out, $rc) = run($^X, "$tool/report.pl", "$dir/bent");
is($rc, 1, 'the planted grouping error makes the report fail');
like($out, qr/^PARSE-COMPARE: [1-9][0-9]* statements of 1 files compared, 1 differ$/m, 'one statement differs') or diag($out);
like($out, qr/^DIFF     three three\.pl line 3$/m, 'and it is the planted one');
