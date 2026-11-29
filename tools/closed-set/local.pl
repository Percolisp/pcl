#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# local.pl -- closed set C of batch s543ad (task #5740): every TARGET KIND
# perl lets `local` take, crossed with the POSITION of the `local`, perl
# against PCL, one program per cell.
#
#   local.pl gen DIR               write the cells into DIR
#   local.pl run DIR [--jobs N] [--out F] [--only ID,...]
#   local.pl report RUN CAUSES OUT
#
# THE SET is the list of terms perl's op.c lets `local` (OPpLVAL_INTRO)
# apply to -- Perl_localize hands each to op_lvalue_flags, whose `case` list
# is the closed set of lvalue op types (a package scalar / array / hash, an
# element and a slice of either, a glob, the special variables, a paren list
# of them) -- and `perldoc perlsub` "Temporary Values via local()" (the
# elements of lexical aggregates, `delete local`, the special variables).
# The target spellings below are that set written as perl code; which of
# them perl REFUSES is perl's own answer (`perl -c` is run first: a refused
# cell is PERL-REFUSES, a run-time refusal is perl's DIES and is compared).
#
# Each cell prints the target's value INSIDE the scope, from a sub called
# inside it (dynamic scope), AFTER the scope, and the value of the `local`
# expression itself where the position has one.
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin";
use lib "$FindBin::Bin/../lib";
use ClosedSet;

my $HERE = $FindBin::Bin;

my $ALL = 'd($g) . "/" . d($g2) . "/" . dl(@ga) . "#" . scalar(@ga) . "/" . dh(\%gh)';

# id => [ spelling, value, extra reader (or ''), kind ]
#   kind: S scalar, A array, H hash, E element, SL slice, G glob, X special, L list
my @T = (
  [s_plain  => '$g',        '"L"', '', 'S'],
  [s_qual   => '$main::g',  '"L"', '', 'S'],
  [s_brace  => '${g}',      '"L"', '', 'S'],
  [s_sym    => '${"g"}',    '"L"', '', 'S'],
  [s_ref    => '$$sr',      '"L"', '', 'S'],
  [s_refblk => '${$sr}',    '"L"', '', 'S'],
  [a_plain  => '@ga',       '(7, 8)', '', 'A'],
  [a_qual   => '@main::ga', '(7, 8)', '', 'A'],
  [a_brace  => '@{ga}',     '(7, 8)', '', 'A'],
  [a_sym    => '@{"ga"}',   '(7, 8)', '', 'A'],
  [a_ref    => '@$ar',      '(7, 8)', '', 'A'],
  [h_plain  => '%gh',       '(n => 9)', '', 'H'],
  [h_qual   => '%main::gh', '(n => 9)', '', 'H'],
  [h_brace  => '%{gh}',     '(n => 9)', '', 'H'],
  [h_sym    => '%{"gh"}',   '(n => 9)', '', 'H'],
  [h_ref    => '%$hr',      '(n => 9)', '', 'H'],
  [ae_plain => '$ga[1]',    '"E"', '', 'E'],
  [ae_neg   => '$ga[-1]',   '"E"', '', 'E'],
  [ae_far   => '$ga[5]',    '"E"', '', 'E'],
  [ae_ref   => '$ar->[1]',  '"E"', '', 'E'],
  [ae_refb  => '$$ar[1]',   '"E"', '', 'E'],
  [ae_brace => '${ga[1]}',  '"E"', '', 'E'],
  [ae_nest  => '$gn[0][1]', '"E"', 'dl(@{$gn[0]})', 'E'],
  [ae_lex   => '$la[1]',    '"E"', 'dl(@la) . "#" . scalar(@la)', 'E'],
  [ae_expr  => '$ga[$i]',   '"E"', '', 'E'],
  [he_plain => '$gh{k}',    '"E"', '', 'E'],
  [he_new   => '$gh{n}',    '"E"', '', 'E'],
  [he_ref   => '$hr->{k}',  '"E"', '', 'E'],
  [he_refb  => '$$hr{k}',   '"E"', '', 'E'],
  [he_brace => '${gh{k}}',  '"E"', '', 'E'],
  [he_nest  => '$gn2{a}{b}', '"E"', 'dh($gn2{a})', 'E'],
  [he_lex   => '$lh{k}',    '"E"', 'dh(\%lh)', 'E'],
  [he_expr  => '$gh{$kk}',  '"E"', '', 'E'],
  [as_plain => '@ga[0,1]',  '("S1", "S2")', '', 'SL'],
  [as_ref   => '@$ar[0,1]', '("S1", "S2")', '', 'SL'],
  [as_arrow => '$ar->@[0,1]', '("S1", "S2")', '', 'SL'],
  [as_lex   => '@la[0,1]',  '("S1", "S2")', 'dl(@la) . "#" . scalar(@la)', 'SL'],
  [hs_plain => '@gh{qw(k j)}', '("S1", "S2")', '', 'SL'],
  [hs_ref   => '@{$hr}{qw(k j)}', '("S1", "S2")', '', 'SL'],
  [hs_arrow => '$hr->@{qw(k j)}', '("S1", "S2")', '', 'SL'],
  [hs_lex   => '@lh{qw(k j)}', '("S1", "S2")', 'dh(\%lh)', 'SL'],
  [hs_kv    => '%gh{"k"}',  '(k => "S1")', '', 'SL'],
  [g_plain  => '*g',        '\"GV"', 'd($g) . "|" . dl(@g)', 'G'],
  [g_qual   => '*main::g',  '\"GV"', 'd($g) . "|" . dl(@g)', 'G'],
  [x_us     => '$_',        '"L"', 'd($_)', 'X'],
  [x_rs     => '$/',        '":"', 'd($/)', 'X'],
  [x_ofs    => '$,',        '"-"', 'd($,)', 'X'],
  [x_ors    => '$\\',       '"!"', 'd($\\)', 'X'],
  [x_lsep   => '$"',        '"+"', '"@ga"', 'X'],
  [x_semi   => '$;',        '":"', 'd($;)', 'X'],
  [x_zero   => '$0',        '"P0"', 'd($0) =~ s{.*/}{}r', 'X'],
  [x_autof  => '$|',        '1', 'd($|)', 'X'],
  [x_evalerr => '$@',       '"ERR"', 'd($@)', 'X'],
  [x_argv   => '@ARGV',     '("b1")', 'dl(@ARGV)', 'X'],
  [x_envel  => '$ENV{PCLX}', '"E1"', 'd($ENV{PCLX})', 'X'],
  [x_env    => '%ENV',      '(PCLX => "E1")', 'd($ENV{PCLX}) . "#" . (exists $ENV{HOME} ? 1 : 0)', 'X'],
  [x_sigel  => '$SIG{USR1}', '"IGNORE"', 'd($SIG{USR1})', 'X'],
  [x_sig    => '%SIG',      '(USR1 => "IGNORE")', 'd($SIG{USR1})', 'X'],
  [x_incel  => '$INC{"Zz.pm"}', '"1"', 'exists $INC{"Zz.pm"} ? "Y" : "N"', 'X'],
  [x_inc    => '%INC',      '()', 'exists $INC{"strict.pm"} ? "Y" : "N"', 'X'],
  [x_arylen => '$#ga',      '0', '', 'X'],
  [l_sa     => '($g, @ga)', '("L1", "L2", "L3")', '', 'L'],
  [l_se     => '($g, $gh{k})', '("L1", "L2", "L3")', '', 'L'],
  [l_elems  => '($ga[0], $gh{k})', '("L1", "L2", "L3")', '', 'L'],
  [l_nest   => '(($g, $g2), $ga[0])', '("L1", "L2", "L3")', '', 'L'],
  [l_nest2  => '($g, ($g2, $ga[0]))', '("L1", "L2", "L3")', '', 'L'],
  [l_symarr => '($g, @{"ga"})', '("L1", "L2", "L3")', '', 'L'],
  [l_symh   => '($g, %{"gh"})', '("L1", "L2", "L3")', '', 'L'],
  [l_slice  => '($g, @gh{qw(k j)})', '("L1", "L2", "L3")', '', 'L'],
  [l_glob   => '(*g, $g2)', '(\"GV", "L2")', 'd($g) . "|" . dl(@g)', 'L'],
);

# id => [ template, needs-element ]: TGT VAL; the template sets @v when the
# position has a value.
my @P = (
  [p01_stmt    => 'local TGT;'],
  [p02_assign  => 'local TGT = VAL;'],
  [p03_modif   => 'local TGT = VAL if $c;'],
  [p04_ternary => '$c ? (local TGT = VAL) : 0;'],
  [p04v_ternary => '@v = $c ? (local TGT = VAL) : 0;'],
  [p05_and     => '$c && (local TGT = VAL);'],
  [p05v_list   => '@v = ("x", (local TGT = VAL));'],
  [p05w_concat => '@v = ("x" . (local TGT = VAL));'],
  [p06_delete  => '@v = (delete local TGT);', 'E'],
  [p06b_delbin => '@v = ("x" . delete local TGT);', 'E'],
  [p07_tail    => 'sub vt { local TGT = VAL } $vs = vt(); @v = vt();'],
  [p08_streval => 'eval q{local TGT = VAL; main::show(); 1} or print "EVALFAIL\n";'],
  [p09_do      => '@v = do { local TGT = VAL; (READ) };'],
  [p10_noassign => '@v = (local TGT);'],
  [p11_derefblk => '@v = @{[ local TGT = VAL ]};'],
  [p12_unless  => 'local TGT = VAL unless !$c;'],
  [p13_foreach => 'for my $z (1) { local TGT = VAL; print "LOOP:", READ, "\n" }'],
);

my $PRELUDE = <<'EOP';
no strict; no warnings;
our $g = "G"; our @g = (5); our $g2 = "G2"; our @ga = (1, 2, 3); our %gh = (k => "v", j => "w");
our $ar = \@ga; our $hr = \%gh; our $sr = \$g;
our @gn = ([1, 2], [3, 4]); our %gn2 = (a => { b => "B" });
my @la = (1, 2, 3); my %lh = (k => "v", j => "w");
my $c = 1; my $i = 1; my $kk = "k";
$_ = "U0"; @ARGV = ("a1"); $ENV{PCLX} = "E0";
sub d { my $v = shift; return "U" if !defined $v; $v =~ s/\n/\\n/g; $v }
sub dl { join(",", map { d($_) } @_) }
sub dh { my $h = shift; join(",", map { "$_=" . d($h->{$_}) } sort keys %$h) }
my (@v, $vs);
EOP

sub cell_src {
  my ($t, $p) = @_;
  my ($tid, $tgt, $val, $extra, $kind) = @$t;
  my ($pid, $tpl) = @$p;
  my $read = $ALL . ($extra ? ' . " | " . ' . $extra : '');
  my $code = $tpl;
  $code =~ s/TGT/$tgt/g;
  $code =~ s/VAL/$val/g;
  $code =~ s/READ/$read/g;
  my $src = "# closed-set cell: local $tid $pid\n$PRELUDE";
  $src .= "sub show { print \"SUB:\", $read, \"\\n\" }\n";
  $src .= "{\n  $code\n  print \"IN:\", $read, \"\\n\";\n  show();\n}\n";
  $src .= "print \"AFTER:\", $read, \"\\n\";\n";
  $src .= "print \"V:\", dl(\@v), \" VS:\", d(\$vs), \"\\n\";\n";
  return $src;
}

sub cells {
  my @c;
  for my $t (@T) {
    for my $p (@P) {
      next if $p->[2] && $t->[4] ne 'E' && $t->[4] ne 'SL';   # delete local: elements and slices
      push @c, { id => "l-$t->[0]-$p->[0]", set => 'local', name => $t->[0], shape => $p->[0],
                 src => cell_src($t, $p) };
    }
  }
  # #5330's second shape: two `delete local` of one hash in one list
  push @c, { id => 'l-he_two-p06c_deltwo', set => 'local', name => 'he_two', shape => 'p06c_deltwo',
             src => cell_src([he_two => '$gh{k}', '"E"', '', 'E'],
                             [p06c_deltwo => '@v = (delete local $gh{k}, delete local $gh{j});']) };
  return \@c;
}

sub cmd_gen {
  my ($dir) = @_;
  die "usage: local.pl gen DIR\n" if !defined $dir;
  my $n = ClosedSet::write_cells($dir, cells());
  print "wrote $n cells into $dir (", scalar(@T), " targets x ", scalar(@P), " positions)\n";
}

sub cmd_run {
  my ($dir, @rest) = @_;
  die "usage: local.pl run DIR [--jobs N] [--out F] [--only ID,...]\n" if !defined $dir;
  my %o = (jobs => 1, out => "$HERE/results/local-run.tsv");
  while (@rest) {
    my $k = shift @rest;
    if    ($k eq '--jobs') { $o{jobs} = shift @rest }
    elsif ($k eq '--out')  { $o{out} = shift @rest }
    elsif ($k eq '--only') { $o{only} = { map { $_ => 1 } split /,/, shift @rest } }
    else { die "unknown option $k\n" }
  }
  my $n = ClosedSet::run_cells(dir => $dir, jobs => $o{jobs}, out => $o{out}, only => $o{only});
  print "ran $n cells -> $o{out}\n";
}

sub cmd_report {
  my ($run, $causes, $out) = @_;
  die "usage: local.pl report RUN CAUSES OUT\n" if !defined $out;
  my ($n, $rows) = ClosedSet::apply_causes(run => $run, causes => $causes, out => $out);
  my $cc = ClosedSet::class_counts($rows);
  print "classes: ", join(' ', map { "$_=$cc->{$_}" } sort keys %$cc), "\n";
  print "causes: ", join(' ', map { "$_=$n->{$_}" } sort { $n->{$b} <=> $n->{$a} } keys %$n), "\n";
}

my $cmd = shift @ARGV // '';
if    ($cmd eq 'gen')    { cmd_gen(@ARGV) }
elsif ($cmd eq 'run')    { cmd_run(@ARGV) }
elsif ($cmd eq 'report') { cmd_report(@ARGV) }
else { die "usage: local.pl gen DIR | run DIR [--jobs N] | report RUN CAUSES OUT\n" }
