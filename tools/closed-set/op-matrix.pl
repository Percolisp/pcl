#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# op-matrix.pl -- perl's operators x operand values x contexts, perl against
# PCL (batch s556m, task #8539; docs/closed-set-reads-s543.md "The operator
# matrix").  The lists are in OpMatrix.pm.
#
#   op-matrix.pl leg STATE [--minutes N] [--jobs N] [--ops A,B] [--group N]
#       run operators that STATE does not hold yet, for at most N minutes
#       (default 28), then stop: queue the same command again until it prints
#       `ALL DONE'.  An operator is written when its last cell is in; a leg
#       that dies loses only the operators it was running.
#       Small operators run together, up to N cells (default 1500).  A group is a
#       process of its own: a transpile server (ClosedSet.pm, one a worker, 50 MB)
#       ends with the process that asked for it, so a leg keeps those of one group.
#   op-matrix.pl keys STATE [--bless FILE]
#       key every differing cell by op-matrix-keys.tsv; the number per
#       operator and the causes in the order of the cells they close.  Exits 1
#       on a cell without a key.  --bless writes the baseline.
#   op-matrix.pl show STATE OP [REGEX]     the differing cells, both answers
#   op-matrix.pl ops                       the list of operators
#   op-matrix.pl gen DIR | run DIR ... | report ...    as every table has them:
#       the standing SIXTEENTH that run-all runs (OpMatrix::standing_cells)
use strict;
use warnings;
use FindBin;
use lib $FindBin::Bin, "$FindBin::Bin/../lib";
use File::Path qw(make_path);
use Getopt::Long qw(GetOptionsFromArray);
use ClosedSet;
use OpMatrix;

# One differing cell's two answers, out of a finished run directory.
sub answers {
  my ($dir) = @_;
  my %a;
  for my $d (sort { ($a =~ /(\d+)\z/)[0] <=> ($b =~ /(\d+)\z/)[0] } glob "$dir/run/batch.*") {
    my @s = map { ClosedSet::batch_split(ClosedSet::_slurp("$d/$_")) } 'perl/p.out', 'pcl/q.out', 'pcl/q.err';
    for my $id (keys %{ $s[0] }) { $a{$id} = [ map { $_->{$id} ? $_->{$id}[0] : '' } @s ] if $s[1]{$id} }
  }
  return \%a;
}

sub one_line {
  my ($s, $max) = @_;
  $s = ClosedSet::mask($s // '');
  $s =~ s/([^ -~])/$1 eq "\n" ? ' ' : sprintf '\\x%02x', ord $1/ge;
  $s =~ s/\s+\z//;
  return length $s > $max ? substr($s, 0, $max) . '...' : $s;
}

sub leg {
  my ($state, @rest) = @_;
  die "usage: op-matrix.pl leg STATE [--minutes N] [--jobs N] [--ops A,B] [--group N]\n" if !defined $state;
  my %o = (minutes => 28, jobs => 4, group => 1500);
  GetOptionsFromArray(\@rest, \%o, qw(minutes=f jobs=i ops=s group=i)) or exit 2;
  my %want = map { $_ => 1 } split /,/, $o{ops} // '';
  make_path("$state/ops");
  my $t0 = time;
  my @todo = grep { !-e "$state/ops/$_.tsv" && (!%want || $want{$_}) } map { $_->{op} } OpMatrix::ops();
  my $cell_s = 0.06;                                 # seconds a cell at four jobs (a group with cells that hang takes longer)
  while (@todo) {
    my (@names, @cells);
    while (@todo && (!@cells || @cells < $o{group} / 2)) { my $op = shift @todo; push @names, $op; push @cells, @{ OpMatrix::matrix_cells($op) } }
    if (time - $t0 + 1.3 * $cell_s * @cells > 60 * $o{minutes}) { print "STOPPED at the time limit: ", @names + @todo, " operators to go\n"; return }
    system($^X, "$FindBin::Bin/op-matrix.pl", 'group', $state, $o{jobs}, @names) == 0 or die "op-matrix: the group @names ended with status $?\n";
  }
  print "ALL DONE\n";
  return;
}

# The operators NAMES, run and written: `leg' starts this as a process of its own.
sub group {
  my ($state, $jobs, @names) = @_;
  my $t1    = time;
  my @cells = @{ OpMatrix::matrix_cells(@names) };
  my $dir = "$state/work";
  ClosedSet::rm_tree($dir);
  ClosedSet::write_cells($dir, \@cells);
  my ($rows, $st) = ClosedSet::run_batched(tables => [ { dir => $dir } ], jobs => $jobs);
  my $ans = answers($dir);
  my %text;
  for my $row (@{ $rows->{$dir} }) {
    chomp $row;
    my @f = split /\t/, $row;
    my @a = ('') x 3;
    if ($f[4] !~ /^(?:SAME|STDERR-ONLY|PERL-REFUSES)\z/) {
      my $r = "$dir/run/$f[5]";
      my $x = -d $r ? [ map { ClosedSet::_slurp("$r/$_") } 'perl/p.out', 'pcl/q.out', 'pcl/q.err' ] : $ans->{ $f[5] };
      @a = (one_line($x->[0], 300), one_line($x->[1], 300), one_line($x->[2], 300));
    }
    $text{ $f[1] } .= join("\t", @f[1 .. 5], @a) . "\n";
  }
  my ($head, $code, $gen) = ClosedSet::tree_ids();
  for my $op (@names) {
    ClosedSet::_spew("$state/ops/$op.new", "# tree $head, code $code, generation $gen, perl $^V, " . scalar(localtime) . "\n" . ($text{$op} // ''));
    rename "$state/ops/$op.new", "$state/ops/$op.tsv" or die "$op.tsv: $!";
  }
  printf "%s: %d cells, %d batches, %d fallback, %d s\n", join(',', @names), scalar(@cells), $st->{batches}, scalar(@{ $st->{fallback} }), time - $t1;
  ClosedSet::rm_tree($dir);
  return;
}

# STATE's rows: [ { name shape perlclass pclclass id perl pcl err } ].
sub state_rows {
  my ($state) = @_;
  my @r;
  for my $o (OpMatrix::ops()) {
    for my $l (split /\n/, ClosedSet::_slurp("$state/ops/$o->{op}.tsv")) {
      next if $l =~ /^#/;
      my %c;
      @c{qw(name shape perlclass pclclass id perl pcl err)} = split /\t/, $l, -1;
      ($c{shape} = $c{id}) =~ s{^[^.]+\.}{};          # the values and the context
      push @r, \%c;
    }
  }
  return \@r;
}
sub differs { return $_[0]{pclclass} !~ /^(?:SAME|STDERR-ONLY|PERL-REFUSES)\z/ }

sub show {
  my ($state, $op, $re) = @_;
  $re //= '.';
  print join("\t", @$_{qw(shape pclclass perl pcl err)}), "\n" for grep { differs($_) && $_->{name} =~ /^(?:$op)\z/ && "$_->{shape} $_->{pclclass}" =~ /$re/ } @{ state_rows($state) };
  return;
}

# ---------------------------------------------------------------- the KEYS
# op-matrix-keys.tsv: ClosedSet.pm's causes format, whose patterns may also
# read the two answers (perl= pcl= err=); the 4th column is the whole table's
# count.  A cause that is no task (the plan's rule: a RARE new one is a row
# here) has the key ROW:slug and one line
#   # ROW:slug <TAB> frequency <TAB> reproducer <TAB> perl <TAB> PCL <TAB> why
my $KEYS = "$FindBin::Bin/op-matrix-keys.tsv";
sub loud { return $_[0]{pclclass} ne 'SILENT' || $_[0]{perl} !~ /\bDIES R=/ && $_[0]{pcl} =~ /\bDIES R=|^\z/ }

sub keys_of {
  my ($state, @rest) = @_;
  my %o;
  GetOptionsFromArray(\@rest, \%o, qw(bless=s)) or exit 2;
  my $rules = ClosedSet::read_causes($KEYS, qw(perl pcl err));
  my (%op, %key, %taken, @none);
  for my $c (@{ state_rows($state) }) {
    my $n = $op{ $c->{name} } //= { cells => 0, same => 0, refused => 0, ruled => 0, left => 0, none => 0, keys => {} };
    if ($c->{pclclass} eq 'PERL-REFUSES') { $n->{refused}++; next }
    $n->{cells}++;
    if (!differs($c)) { $n->{same}++; next }
    my $r = ClosedSet::cause_of($rules, $c);
    if (!$r) { $n->{none}++; push @none, $c; next }
    my $k = $r->{key};
    $taken{ $r->{line} }++;
    $n->{ $k =~ /^(?:NS|DECIDED):/ ? 'ruled' : 'left' }++;
    push @{ $n->{keys}{$k}{ loud($c) ? 'loud' : 'silent' } }, $c->{shape};
    $key{$k}{n}++;
    $key{$k}{ loud($c) ? 'loud' : 'silent' }++;
    $key{$k}{ops}{ $c->{name} }++;
  }
  my @f = qw(cells same ruled left none refused);
  my %sum;
  my @ops = grep { $op{$_} } map { $_->{op} } OpMatrix::ops();
  my $table = join("\t", '# operator', @f, 'keys') . "\n";
  for my $op (@ops) {
    my $n = $op{$op};
    $sum{$_} += $n->{$_} for @f;
    my %k = map { $_ => scalar(map { @$_ } values %{ $n->{keys}{$_} }) } keys %{ $n->{keys} };
    $table .= join("\t", $op, @$n{@f}, join(' ', map { "$_=$k{$_}" } sort { $k{$b} <=> $k{$a} || $a cmp $b } keys %k) || '-') . "\n";
  }
  my $done  = grep { !$op{$_}{left} && !$op{$_}{none} } @ops;
  my $total = join("\t", 'total', @sum{@f}, "operators " . @ops . ", with nothing left $done") . "\n";
  my $causes = join('', map { my $k = $key{$_}; join("\t", $_, $k->{n}, $k->{silent} // 0, $k->{loud} // 0, scalar(keys %{ $k->{ops} }),
                              join(' ', (sort { $k->{ops}{$b} <=> $k->{ops}{$a} || $a cmp $b } keys %{ $k->{ops} })[0 .. (keys %{ $k->{ops} } > 6 ? 5 : keys(%{ $k->{ops} }) - 1)])) . "\n" }
                    sort { $key{$b}{n} <=> $key{$a}{n} || $a cmp $b } keys %key);
  print $table, $total, "\n# key\tcells\tsilent\tloud\toperators\twhich\n", $causes;
  print "NO KEY\t$_->{id}\t$_->{pclclass}\n" for @none;
  for my $r (@$rules) { my $t = $taken{ $r->{line} } // 0; print "COUNT line $r->{line} $r->{key} $r->{pattern}: ", $r->{cells} // '-', " -> $t\n" if $t != ($r->{cells} // -1) }
  if ($o{bless}) {
    my %from;                                          # an operator run again after a merge has another tree
    $from{$_}++ for map { ClosedSet::_slurp("$state/ops/$_.tsv") =~ m{^# tree \S+ (code \S+ generation \S+ perl [^\s,]+)} } @ops;
    ClosedSet::_spew($o{bless}, "# op-matrix.tsv -- perl's operators x operand values x contexts: the whole run, every differing cell keyed (tools/closed-set/op-matrix.pl).\n"
      . join('', map { "# $from{$_} operators run on $_\n" } sort keys %from) . "# OP lines: cells perl accepts, identical, ruled (NS: DECIDED:), left (a task or a ROW), without a key, refused by perl.\n"
      . "# CELL lines: operator, key, silent or loud, the shapes (a value an operand, then the context).  Edited row by row, or blessed again from a whole run that was read.\n"
      . join('', map { "OP\t$_\n" } grep { !/^#/ } split /\n/, $table)
      . join('', map { my $op = $_; my $h = $op{$op}{keys}; map { my $k = $_; map { "CELL\t$op\t$k\t$_\t@{ $h->{$k}{$_} }\n" } sort keys %{ $h->{$k} } } sort keys %$h } @ops));
  }
  exit(@none ? 1 : 0);
}

my %MORE = (leg => \&leg, group => \&group, show => \&show, keys => \&keys_of,
            ops => sub { print join("\t", $_->{op}, join('', @{ $_->{slots} }), $_->{expr}), "\n" for OpMatrix::ops(); return });
ClosedSet::cli('op-matrix', \&OpMatrix::standing_cells, %MORE);
