# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

package ClosedSet;
# ClosedSet.pm -- the shared half of the three closed-set generators
# (tools/closed-set/builtins.pl, overload.pl, local.pl; batch s543ad, task
# #5740's step 1: read a CLOSED SET of perl against perl's own table once,
# as a generated matrix, instead of finding its wrong cells one at a time).
#
# A generator builds CELLS (one small program each) from a table it reads
# from the running perl at run time; this module writes them, runs each one
# under perl and under PCL, and classifies the pair:
#
#   SAME          stdout and exit status agree (after the address mask)
#   STDERR-ONLY   they agree, only stderr differs (a warning): counted, not chased
#   SILENT        stdout or exit status differs and PCL said nothing
#   LOUD          PCL dies / refuses / says something where perl runs
#   DROP          PCL announced `PCL: statement dropped`
#   OUT           PCL announced an unsupported construct (a not-supported id)
#   PERL-REFUSES  `perl -c` rejects the cell: out by rule 9, never compared
#
# EVERY run of a cell goes through a memory + time fence (the s513 probe
# rule): $PCL_PROBE if set, else ~/pcl-agent-scratch/s513/probe.sh when it is
# there, else a portable fallback (`ulimit -v` 2 GB + `timeout 120`).  Each
# cell runs in a fresh directory of its own (perl and PCL apart), with stdin
# from /dev/null, so a cell that creates or deletes a file touches only that.
#
# Core perl only (Pl/t/core-deps-01.t); no path outside the checkout is
# written down (Pl/t/no-hardcoded-paths-01.t): the PCL tree comes from
# PCLPaths::root, perl's build tree from PCLPaths::perl_suite_t's search.
use strict;
use warnings;
use File::Basename qw(dirname);
use File::Path qw(make_path remove_tree);
use File::Spec;
use POSIX ();
use FindBin;
use lib "$FindBin::Bin/../lib";
use PCLPaths ();

our $VERSION = '1';

# The PCL tree this script belongs to.
sub pcl_root { return PCLPaths::root("$FindBin::RealBin/..") }

# perl's build tree (the directory holding toke.c, regen/opcodes), found by
# the search PCLPaths uses for perl's own t/; undef when there is none.
sub build_tree {
  my $t = eval { PCLPaths::perl_suite_t() };
  return undef if !defined $t;
  my $d = dirname($t);
  return -f "$d/toke.c" ? $d : undef;
}

# The fence every run goes through, as a list to prepend to the command.
sub fence {
  if (defined $ENV{PCL_PROBE} && length $ENV{PCL_PROBE}) { return ($ENV{PCL_PROBE}) }
  my $p = "$ENV{HOME}/pcl-agent-scratch/s513/probe.sh";
  return ($p) if defined $ENV{HOME} && -x $p;
  return ('sh', '-c', 'ulimit -v 2097152; exec timeout -k 5 120 "$@"', 'fence');
}

# The identity of the tree a run measures: the head sha and the last commit
# that touched the code (Pl cl lib vendor).
sub tree_ids {
  my $root = pcl_root();
  my $head = `git -C "$root" rev-parse --short=8 HEAD 2>/dev/null` // '';
  my $code = `git -C "$root" log -1 --format=%h --abbrev=8 -- Pl cl lib vendor 2>/dev/null` // '';
  chomp($head, $code);
  my $gen = '';
  if (open my $fh, '<', "$root/cl/pcl-runtime.lisp") {
    while (<$fh>) { if (/defparameter \*pcl-cache-generation\* "([^"]+)"/) { $gen = $1; last } }
  }
  return ($head || '?', $code || '?', $gen || '?');
}

# Write CELLS (array of { id, set, name, shape, src }) under DIR/cells/ and
# an index DIR/cells.tsv (id, set, name, shape).
sub write_cells {
  my ($dir, $cells) = @_;
  make_path("$dir/cells");
  open my $ix, '>', "$dir/cells.tsv" or die "cells.tsv: $!";
  for my $c (@$cells) {
    open my $fh, '>', "$dir/cells/$c->{id}.pl" or die "$c->{id}: $!";
    print $fh $c->{src};
    close $fh;
    print $ix join("\t", $c->{id}, $c->{set}, $c->{name}, $c->{shape}), "\n";
  }
  close $ix;
  return scalar @$cells;
}

sub read_index {
  my ($dir) = @_;
  open my $ix, '<', "$dir/cells.tsv" or die "$dir/cells.tsv: $!";
  my @c;
  while (<$ix>) {
    chomp;
    my ($id, $set, $name, $shape) = split /\t/;
    push @c, { id => $id, set => $set, name => $name, shape => $shape };
  }
  return \@c;
}

sub _slurp {
  my ($f) = @_;
  open my $fh, '<:raw', $f or return '';
  local $/;
  my $s = <$fh>;
  return $s // '';
}

# Run ONE command in a fresh directory WD, stdout / stderr into files there;
# returns the exit status (a signal = 128 + signo).
sub _run1 {
  my ($wd, $tag, @cmd) = @_;
  make_path($wd);
  my $pid = fork();
  die "fork: $!" if !defined $pid;
  if (!$pid) {
    chdir $wd or POSIX::_exit(99);
    open STDIN, '<', File::Spec->devnull or POSIX::_exit(99);
    open STDOUT, '>', "$tag.out" or POSIX::_exit(99);
    open STDERR, '>', "$tag.err" or POSIX::_exit(99);
    { no warnings 'exec'; exec { $cmd[0] } @cmd; }
    POSIX::_exit(98);
  }
  waitpid($pid, 0);
  my $st = $?;
  my $rc = ($st & 127) ? 128 + ($st & 127) : ($st >> 8);
  if (open my $r, ">", "$wd/$tag.rc") { print $r "$rc\n"; close $r }
  return $rc;
}

# The address mask: a reference's address and a process id are not compared.
sub mask {
  my ($s) = @_;
  $s =~ s/0x[0-9a-f]+/0xADDR/g;
  $s =~ s/-?\b\d{12,}\b/NUMADDR/g;     # an address used as a number (`-$ref`, `$ref + 0`)
  return $s;
}

# Classify one cell from its three runs.
sub classify {
  my (%r) = @_;     # check_rc, perl_out, perl_err, perl_rc, pcl_out, pcl_err, pcl_rc
  return ('REFUSES', 'PERL-REFUSES') if $r{check_rc} != 0;
  my $pk = $r{perl_rc} == 0 ? 'RUNS' : "DIES-$r{perl_rc}";
  my $same_out = mask($r{perl_out}) eq mask($r{pcl_out}) && $r{perl_rc} == $r{pcl_rc};
  my $e = $r{pcl_err};
  if ($same_out) {
    return ($pk, ($r{perl_err} eq $e) ? 'SAME' : 'STDERR-ONLY');
  }
  return ($pk, 'DROP') if $e =~ /PCL: statement dropped/;
  return ($pk, "OUT")  if $e =~ /PCL: unsupported|\bns-[a-z]|removed in perl 5\.42/;
  # PCL said something perl did not (a die perl does not have, a refusal, a
  # Lisp condition, or a harness EVAL-ERR line that perl's run lacks).
  my $pe = $r{perl_err};
  my %pl = map { $_ => 1 } split /\n/, mask($pe);
  my @extra = grep { !$pl{$_} } split /\n/, mask($e);
  return ($pk, 'LOUD') if @extra;
  return ($pk, 'SILENT');
}

# Run every cell of DIR (its cells.tsv) with JOBS workers; write one TSV row
# per cell into OUT: set, name, shape, perl-class, pcl-class, id.  ONLY
# (optional) = a hash of ids to run.
sub run_cells {
  my (%o) = @_;
  my ($dir, $jobs, $out, $only) = @o{qw(dir jobs out only)};
  $jobs ||= 1;
  $jobs = 3 if $jobs > 3;              # the s543 rule: --jobs at most 3 inside a leg
  my $root   = pcl_root();
  my $runpcl = "$root/runpcl";
  my @fence  = fence();
  my $cells  = read_index($dir);
  @$cells = grep { $only->{$_->{id}} } @$cells if $only;
  my $rdir = "$dir/run";
  make_path($rdir);
  my @kids;
  for my $w (0 .. $jobs - 1) {
    my $pid = fork();
    die "fork: $!" if !defined $pid;
    if (!$pid) {
      open my $part, '>', "$rdir/part.$w" or die "part: $!";
      for my $i (grep { $_ % $jobs == $w } 0 .. $#$cells) {
        my $c   = $cells->[$i];
        my $src = File::Spec->rel2abs("$dir/cells/$c->{id}.pl");
        my $cd  = "$rdir/$c->{id}";
        remove_tree($cd);
        my $crc = _run1("$cd/check", 'c', @fence, 'timeout', '-k', '2', '20', $^X, '-c', $src);
        my ($prc, $qrc) = (0, 0);
        my %r = (check_rc => $crc, perl_out => '', perl_err => '', perl_rc => 0,
                 pcl_out => '', pcl_err => '', pcl_rc => 0);
        if ($crc == 0) {
          $prc = _run1("$cd/perl", 'p', @fence, 'timeout', '-k', '2', '30', $^X, $src);
          $qrc = _run1("$cd/pcl",  'q', @fence, 'timeout', '-k', '2', '60', $runpcl, $src);
          %r = (%r, perl_out => _slurp("$cd/perl/p.out"), perl_err => _slurp("$cd/perl/p.err"),
                perl_rc => $prc, pcl_out => _slurp("$cd/pcl/q.out"),
                pcl_err => _slurp("$cd/pcl/q.err"), pcl_rc => $qrc);
          # runpcl's two wrapper lines on an uncaught die are not the program's
          $r{pcl_err} =~ s/^While evaluating the form.*\n?//mg;
        }
        my ($pk, $qk) = classify(%r);
        print $part join("\t", $c->{set}, $c->{name}, $c->{shape}, $pk, $qk, $c->{id}), "\n";
      }
      close $part;
      POSIX::_exit(0);
    }
    push @kids, $pid;
  }
  waitpid($_, 0) for @kids;
  my @rows;
  for my $w (0 .. $jobs - 1) {
    open my $p, '<', "$rdir/part.$w" or next;
    push @rows, <$p>;
    close $p;
    unlink "$rdir/part.$w";
  }
  my %ord = map { $cells->[$_]{id} => $_ } 0 .. $#$cells;
  @rows = sort { $ord{(split /\t/, $a)[5] =~ s/\n//r} <=> $ord{(split /\t/, $b)[5] =~ s/\n//r} } @rows;
  my ($head, $code, $gen) = tree_ids();
  open my $fh, '>', $out or die "$out: $!";
  print $fh "# closed-set run: tree $head, code $code, generation $gen, perl $^V, ",
            scalar(localtime), ", cells ", scalar(@rows), "\n";
  print $fh "# set\tname\tshape\tperl-class\tpcl-class\tid\n";
  print $fh @rows;
  close $fh;
  return scalar @rows;
}

# Apply a CAUSES file to a run TSV: each causes line is
#   KEY <TAB> FIELD=REGEX[;FIELD=REGEX...] <TAB> note
# (FIELD one of name shape pclclass id); the FIRST matching line names a
# differing cell's cause.  Writes the final TSV (set, name, shape,
# perl-class, pcl-class, cause) and returns the per-cause counts.
sub apply_causes {
  my (%o) = @_;
  my ($run, $causes, $out) = @o{qw(run causes out)};
  my @rules;
  if (defined $causes && -f $causes) {
    open my $cf, '<', $causes or die "$causes: $!";
    while (<$cf>) {
      chomp;
      next if /^#(?!\d)/ || !/\S/;          # a comment; a line opening with `#N` is a task key
      my ($key, $pat, $cls) = split /\t/;
      my %m = map { my ($f, $r) = split /=/, $_, 2; ($f => qr/$r/) } split /;/, $pat;
      push @rules, [$key, \%m, $cls // ""];
    }
  }
  open my $in, '<', $run or die "$run: $!";
  my @hdr;
  my @rows;
  while (<$in>) {
    chomp;
    if (/^#/) { push @hdr, $_ if !/^# set\t/; next }
    my @f = split /\t/;
    my ($set, $name, $shape, $pk, $qk, $id) = @f;
    my ($cause, $cclass) = ("", "");
    if ($qk ne 'SAME' && $qk ne 'PERL-REFUSES' && $qk ne 'STDERR-ONLY') {
      my %v = (name => $name, shape => $shape, pclclass => $qk, id => $id);
      for my $r (@rules) {
        my $ok = 1;
        for my $f (keys %{ $r->[1] }) { $ok = 0, last if ($v{$f} // '') !~ $r->[1]{$f} }
        if ($ok) { ($cause, $cclass) = ($r->[0], $r->[2]); last }
      }
      $cause ||= 'UNASSIGNED';
    }
    push @rows, [$set, $name, $shape, $pk, $qk, $cause, $id, $cclass];
  }
  my %n;
  $n{$_->[5]}++ for grep { length $_->[5] } @rows;
  open my $fh, '>', $out or die "$out: $!";
  print $fh "$_\n" for @hdr;
  print $fh "# set\tname\tshape\tperl-class\tpcl-class\tcause\tid\tcause-class\n";
  print $fh join("\t", @$_), "\n" for @rows;
  close $fh;
  return (\%n, \@rows);
}

# Class counts of a run (or final) TSV, as a hash.
sub class_counts {
  my ($rows) = @_;
  my %n;
  $n{$_->[4]}++ for @$rows;
  return \%n;
}

1;
