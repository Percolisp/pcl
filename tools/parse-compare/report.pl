# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# report.pl OUTDIR -- the totals of a run of run.sh, every statement that differs, and one summary line; exit 1 when a statement
# differs or a file gave no result.  A difference is READ before it is PCL's: Deparse's own rewriting makes some (section 4).
use strict; use warnings;
my $O = shift // die "usage: report.pl OUTDIR\n";
my (%t, @d, @st, %seen);
open my $l, '<', "$O/LIST" or die "$O/LIST: $! (not an output directory of run.sh)\n";
while (<$l>) {
  chomp; my ($id, $s, $rel) = split /\t/; next if !-d "$O/$id"; push @st, $s if !$seen{$s}++; my $c = $t{$s} ||= {}; $c->{files}++;
  my (%n, $why, $done); my $diff = 0;
  if (open my $f, '<', "$O/$id/ins.tsv") { while (<$f>) { chomp; my @f = split /\t/; $n{$f[1]} = $f[2] if $f[0] eq 'S'; $n{$f[1] eq '=' ? 'stmt-assign' : 'other'}++ if $f[0] eq 'M' } }
  else { $c->{'no PCL tree'}++; print "NO TREE  $id $rel\n" }
  if (open my $f, '<', "$O/$id/res.tsv") { while (<$f>) { chomp; my @f = split /\t/, $_, 4;
    if ($f[0] eq 'N') { $n{$f[1]} = $f[2] } elsif ($f[0] eq 'R') { ($why, my $m) = @f[1, 2]; print "STOPPED  $id $rel: $why ", $m // '', "\n" }
    elsif ($f[0] eq 'X') { $c->{'refused by perl'}++; print "REFUSED  $id $rel line $f[1]: $f[3]\n" }
    elsif ($f[0] eq 'D') { $diff++; push @d, "DIFF     $id $rel line $f[1]\n    perl: $f[2]\n    PCL:  $f[3]\n" } elsif ($f[0] eq 'E') { $done = 1 } } }
  if (($why // '') eq 'perl-cannot') { $c->{'perl cannot compile it'}++; next }
  if (!$done) { $c->{'no result'}++; print "NO RESULT $id $rel\n"; next }
  $c->{compared}++; $c->{differ} += $diff; $c->{statements} += $n{chunks} // 0; $c->{parentheses} += $n{inserted} // 0;
  $c->{operators} += $n{ops} // 0; $c->{'in a tree'} += $n{ops_ok} // 0; $c->{$_} += $n{$_} // 0 for qw(stmt-assign other);
}
print @d;
my %a;
print join("\t", 'totals', @st, 'all'), "\n";
for my $k ('files', 'perl cannot compile it', 'no result', 'no PCL tree', 'refused by perl', 'compared', 'statements', 'parentheses', 'operators', 'in a tree', 'stmt-assign', 'other', 'differ') {
  $a{$k} = 0; $a{$k} += $t{$_}{$k} // 0 for @st; print join("\t", $k, (map { $t{$_}{$k} // 0 } @st), $a{$k}), "\n" }
print "PARSE-COMPARE: $a{statements} statements of $a{compared} files compared, $a{differ} differ\n";
exit($a{differ} || $a{'no result'} || $a{'refused by perl'} ? 1 : 0);
