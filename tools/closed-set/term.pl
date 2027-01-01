#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# term.pl -- the closed set "the grammar of a term" (batch s557n from s557f's
# study, docs/term-reducer-design-s557.md section 2): what may stand in perl's
# `term', `subscripted', `indirob' and `block' (perly.y), perl against PCL.
#
#   term.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# SEVEN TABLES IN ONE, the table's name in front of the row's and the column's:
#   chain   one primary x one step of the postfix chain
#   two     a first step x a second one
#   block   a body x the slot a block in term position stands in
#   front   a term x the operator before or after it
#   indir   the object of an indirect call x what follows
#   handle  the handle / comparator / program of a list operator x what follows
#   after   a call that ends in a block (or a comparable list) x what follows
#
# A CELL is a line perl compiles AND answers: `gen' asks the running perl about
# every one of them (each in a forked child) and keeps those.  A line where
# perl dies is no cell.  Each cell prints the list the line yields; a hash read
# in another order is the same answer (the list is sorted).
#
# What s557f's first run of these cells told apart for the instrument's reason
# is not in the table: a reference read as a number (`- 1' behind a code
# reference; the row $$$rsr holds a number where $$rsr held a reference), the
# age of a file (-M: now -d), a hash of two keys inside one string (%o has one),
# a glob that an earlier cell had assigned (every cell is a process of its own).
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use File::Temp qw(tempfile);
use ClosedSet;

my $PRE = <<'EOP';
no strict; no warnings;
package Kl; sub new { shift; "new(Kl|@_)" } sub meth { shift; "meth(Kl|@_)" } sub METH { shift; "METH(Kl|@_)" } sub m { "Kl.m" } sub names { (3,1,2) }
package klow; sub new { shift; "new(klow|@_)" } sub meth { shift; "meth(klow|@_)" } sub METH { shift; "METH(klow|@_)" } sub m { "klow.m" }
package Kl::Sub; sub new { shift; "new(KlS|@_)" } sub meth { shift; "meth(KlS|@_)" } sub METH { shift; "METH(KlS|@_)" } sub m { "KlS.m" }
package KLC; sub new { shift; "new(KLC|@_)" } sub meth { shift; "meth(KLC|@_)" } sub METH { shift; "METH(KLC|@_)" } sub m { "KLC.m" }
package Ob; sub m { shift; "m(@_)" } sub new { shift; "new(ob|@_)" } sub meth { shift; "meth(ob|@_)" } sub METH { shift; "METH(ob|@_)" }
package Get; sub A { $main::ar } sub H { $main::hr } sub C { $main::cr } sub S { $main::sr } sub G { $main::gr } sub O { $main::ob }
package main;
sub id { $_[0] } sub fA { $ar } sub fH { $hr } sub fC { $cr } sub fS { $sr } sub fG { $gr } sub fO { $ob } sub fcc { $cr } sub cmpf { $b <=> $a }
sub only(&) { my $c = shift; "only" . $c->() } sub opt(&;@) { my $c = shift; "opt" . $c->() . "@_" }
sub id2 { @_ }
sub init {
  $buf = ''; close GG; open GG, '>', \$buf; select((select(GG), $| = 1)[0]);
  $x = 4; @a = (1,2,3); %h = (k => 6, l => 7); %o = (k => 6); $sr = \$x; $ar = \@a; $hr = \%h; $cr = sub { "c(@_)" }; $gr = \*GG; $ob = bless {}, 'Ob'; $mn = 'm'; $mr = \$mn;
  $rsr = \$sr; $rar = \$ar; $rhr = \$hr; $rcr = \$cr; $rgr = \$gr; $rob = \$ob; $rrsr = \$rsr; $rrar = \$rar; $rrhr = \$rhr; $rrcr = \$rcr; $rrgr = \$rgr; $rrob = \$rob;
  @waA = @{$paA = [$ar]}; @waH = @{$paH = [$hr]}; @waC = @{$paC = [$cr]}; @waS = @{$paS = [$sr]}; @waG = @{$paG = [$gr]}; @waO = @{$paO = [$ob]};
  %whA = %{$phA = {v=>$ar}}; %whH = %{$phH = {v=>$hr}}; %whC = %{$phC = {v=>$cr}}; %whS = %{$phS = {v=>$sr}}; %whG = %{$phG = {v=>$gr}}; %whO = %{$phO = {v=>$ob}};
  $gA = sub { $ar }; $gH = sub { $hr }; $gC = sub { $cr }; $gS = sub { $sr }; $gG = sub { $gr }; $gO = sub { $ob };
  ($lA,$lH,$lC,$lS,$lG,$lO) = ($paA,$paH,$paC,$paS,$paG,$paO);
  ($nA,$nH,$nC,$nS,$nG,$nO) = qw(A H C S G O);
  ($VA,$VH,$VC,$VS,$VG,$VO) = ($ar,$hr,$cr,$sr,$gr,$ob); ($gvA,$gvH,$gvC,$gvS,$gvG,$gvO) = (\*VA,\*VH,\*VC,\*VS,\*VG,\*VO);
  %VA = (v=>$ar); %VH = (v=>$hr); %VC = (v=>$cr); %VS = (v=>$sr); %VG = (v=>$gr); %VO = (v=>$ob);
  $cc = sub { my @o = @_; sub { "in(@_)out(@o)" } }; $rcc = \$cc; $ca = sub { [ "r@_", 8 ] }; $ch = sub { +{ k => "r@_" } };
  $cmp = sub { $b <=> $a }; $rcmp = \$cmp; $sh = '/bin/sh'; $rsh = \$sh; $_ = $shu = '/bin/sh'; }
sub sh1 { my $v = $_[0]; !defined $v ? 'undef' : ref $v ? 'REF:' . ref $v : ref \$v eq 'GLOB' ? "$v" : $v }
sub T { my ($c, $sorted) = @_; init(); @_ = ('A0','A1'); my @r = eval { &$c }; my $e = $@;
  if ($e ne '') { $e =~ s/\n.*//s; print STDERR "$e\n"; print "DIED\n"; exit 9 }
  my @s = map { sh1($_) } @r; @s = sort @s if $sorted;
  my $o = join('|', @s); $o =~ s/\n/~/g; $o =~ s/\(0x[0-9a-f]+\)//g; print "$o\n" }
EOP

my @C;
my %seen;
# one cell of TABLE; its id is the table's letter, its row's number, its column's
my (%ri, %ci);
sub add {
  my ($t, $r, $c, $code) = @_;
  my $i = $ri{$t}{$r} //= 1 + keys %{ $ri{$t} };
  my $j = $ci{$t}{$c} //= 1 + keys %{ $ci{$t} };
  my $id = sprintf 't-%s-%02d-%02d', $t, $i, $j;
  die "term.pl: two cells are called $id ($r, $c)\n" if $seen{$id}++;
  my $sorted = $code =~ /(?<!\w)%/ ? ', 1' : '';
  push @C, { id => $id, name => "$t $r", shape => "$t $c", code => $code, body => "T(sub { $code\n}$sorted);" };
  return;
}

# --- a primary that yields the reference, then one step
my %ref = (A => '$ar', H => '$hr', C => '$cr', S => '$sr', G => '$gr', O => '$ob');
my @steps = (    # name, kind of reference, text, the text without its arrow
  ['->[ ]',         'A', '->[1]',          '[1]'],
  ['->{ }',         'H', '->{k}',          '{k}'],
  ['->( )',         'C', '->(7)',          '(7)'],
  ['->( ) empty',   'C', '->()',           '()'],
  ['->m',           'O', '->m'],
  ['->m( )',        'O', '->m(3)'],
  ['->$m',          'O', '->$mn'],
  ['->$m( )',       'O', '->$mn(3)'],
  ['->$$m( )',      'O', '->$$mr(3)'],
  ['->${ }( )',     'O', '->${\"m"}(3)'],
  ['->$*',          'S', '->$*'],
  ['->@*',          'A', '->@*'],
  ['->%*',          'H', '->%*'],
  ['->&*',          'C', '->&*'],
  ['->**',          'G', '->**'],
  ['->$#*',         'A', '->$#*'],
  ['->@[ ]',        'A', '->@[0,1]'],
  ['->@{ }',        'H', '->@{qw(k l)}'],
  ['->%[ ]',        'A', '->%[0,1]'],
  ['->%{ }',        'H', '->%{"k","l"}'],
  ['->*{N}',        'G', '->*{PACKAGE}'],
  ['->**{N}',       'G', '->**{PACKAGE}'],
);
my @prim = (     # name, text from: the kind K, the reference $v, its name n
  ['$x',           sub { $_[1] }],
  ['$$r',          sub { "\$\$r$_[2]" }],
  ['$$$r',         sub { "\$\$\$rr$_[2]" }],
  ['${$r}',        sub { "\${\$r$_[2]}" }],
  ['${ S; E }',    sub { "\${ my \$z = 1; \$r$_[2] }" }],
  ['$a[i]',        sub { "\$wa$_[0]\[0]" }],
  ['$h{k}',        sub { "\$wh$_[0]\{v}" }],
  ['f( )',         sub { "f$_[0]()" }],
  ['f ( ) arg',    sub { "id($_[1])" }],
  ['( )',          sub { "($_[1])" }],
  ['do { }',       sub { "do { $_[1] }" }],
  ['do { S; E }',  sub { "do { 1; $_[1] }" }],
  ['X->m',         sub { "Get->$_[0]" }],
  ['$c->( )',      sub { "\$g$_[0]->()" }],
  ['&$c',          sub { "&\$g$_[0]" }],
  ['&$c( )',       sub { "&\$g$_[0]()" }],
  ['&{ }',         sub { "&{\$g$_[0]}" }],
  ['&{ }( )',      sub { "&{\$g$_[0]}()" }],
  ['&f',           sub { "&f$_[0]" }],
  ['&f( )',        sub { "&f$_[0]()" }],
  ['( )[ ]',       sub { "(0,$_[1])[1]" }],
  ['*g{S}',        sub { "*V$_[0]\{SCALAR}->\$*" }],
  ['${*g}',        sub { "\${*V$_[0]}" }],
  ['@$r[i]',       sub { "\@\$l$_[0]\[0]" }],
);
my @first = (    # the first of two steps: yields the reference the second takes
  ['[ ]',          sub { "\$wa$_[0]\[0]" }],
  ['->[ ]',        sub { "\$pa$_[0]-\>[0]" }],
  ['->{ }',        sub { "\$ph$_[0]-\>{v}" }],
  ['->( )',        sub { "\$g$_[0]->()" }],
  ['->m',          sub { "Get->$_[0]" }],
  ['->m( )',       sub { "Get->$_[0]()" }],
  ['->$m',         sub { "Get->\$n$_[0]" }],
  ['->$m( )',      sub { "Get->\$n$_[0]()" }],
  ['->$*',         sub { "\$r$_[2]->\$*" }],
  ['->&*',         sub { "\$g$_[0]->&*" }],
  ['->**',         sub { "\$gv$_[0]->**->\$*" }],
  ['->*{N}',       sub { "\$gv$_[0]->*{SCALAR}->\$*" }],
  ['*g{N}',        sub { "*V$_[0]\{SCALAR}->\$*" }],
  ['*$g{N}',       sub { "*\$gv$_[0]\{SCALAR}->\$*" }],
  ['*{ }{N}',      sub { "*{\$gv$_[0]}{SCALAR}->\$*" }],
  ['*g{HASH}{k}',  sub { "*V$_[0]\{HASH}{v}" }],
  ['@{ }[i]',      sub { "\@{\$pa$_[0]}[0]" }],
);
sub chain_cells {
  for my $part ([ chain => \@prim ], [ two => \@first ]) {
    my ($t, $rows) = @$part;
    for my $p (@$rows) {
      for my $s (@steps) {
        my ($sn, $k, $tx, $el) = @$s;
        my $base = $p->[1]->($k, $ref{$k}, $ref{$k} =~ s/^\$//r);
        add($t, $p->[0], $sn, $base . $tx);
        add($t, $p->[0], "$sn elided", $base . $el) if defined $el;
      }
    }
  }
  return;
}

# --- what stands in front of a term and behind it
my @term = ('$x', '$$sr', '$$$rsr', '${$sr}', '$a[1]', '$h{k}', '$$ar[1]', '$$rar[1]', '$ar->[1]', '$$rar->[1]', '$$hr{k}', '$hr->{k}',
  '$#a', '$#$ar', '$#{$ar}', '$#$$rar', '$#{$$rar}', '$sr->$*', '$ar->$#*', '$rar->$*->[1]',
  '@$ar', '@$$rar', '@{$ar}', '%$hr', '%$$rhr', '@$ar[0,1]', '@$$rar[0,1]', '@{$ar}[0,1]', '%$$rar[0,1]', '%$$rhr{"k"}',
  '*$gr', '*$$rgr', '*{$gr}', '*$gr{PACKAGE}', '*$$rgr{PACKAGE}', '*{$gr}{PACKAGE}', '*{"main::GG"}',
  '&$cr', '&$$rcr', '&{$cr}', '&{$$rcr}', '&$cr(1)', '&$$rcr(1)', '&{$cr}(1)', '&{$$rcr}(1)', '&$cc->(1)', '&{$cc}->(1)', '&$cc()->(1)',
  '&$$rcc->(1)', '&fcc->(1)', '&$ca->[1]', '&$ca()[1]', '&$ca()->[1]', '&$ch->{k}', '&{$ca}->[1]', '& $cr(1)', '& id(1)');
my $AFTER_WRITE = '$x, "@a", $h{k}, scalar(@a)';
my @op = (
  ['(none)', '%s'], ['\\', 'ref(\\%s)'], ['\\ (sp)', 'ref(\\ %s)'], ['-', '-%s'], ['!', '!%s'], ['+', '+%s'], ['~', '~%s'],
  ['defined', 'defined %s'], ['scalar', 'scalar %s'], ['ref', 'ref %s'],
  ['++T', "(++%s, $AFTER_WRITE)"], ['--T', "(--%s, $AFTER_WRITE)"], ['T++', "(%s++, $AFTER_WRITE)"], ['T--', "(%s--, $AFTER_WRITE)"],
  ['-e', '-e %s'], ['- -', '- -%s'], ['T ** 2', '%s ** 2'], ['-T ** 2', '-%s ** 2'], ['T x 2', '%s x 2'], ['T =~', '%s =~ /./'],
  ['T = 5', "(%s = 5, $AFTER_WRITE)"], ['-e(-f )', '-e (-f %s)'],
);
sub front_cells {
  for my $t (@term) {
    for my $p (@op) {
      next if $t =~ /^&/ && $p->[0] =~ /\+\+|--|= 5/;
      add('front', $t, $p->[0], sprintf $p->[1], $t);
    }
  }
  return;
}

# --- a block in term position
my @slot = (
  ['${ }', '${ %s }', '$sr'], ['@{ }', '@{ %s }', '$ar'], ['%{ }', '%%{ %s }', '$hr'], ['&{ }', '&{ %s }', '$cr'],
  ['&{ }( )', '&{ %s }(5)', '$cr'], ['*{ }', '*{ %s }', '$gr'], ['$#{ }', '$#{ %s }', '$ar'], ['${ }[ ]', '${ %s }[1]', '$ar'],
  ['@{ }[ ]', '@{ %s }[0,1]', '$ar'], ['${ }->[ ]', '${ %s }->[1]', '$rar'], ['@{ }{ }', '@{ %s }{"k"}', '$hr'],
  ['*{ }{N}', '*{ %s }{PACKAGE}', '$gr'], ['->${ }', '$ob->${ %s }(3)', '\\"m"'],
  ['print { }', 'print { %s } "pp"; $buf', '$gr'], ['print({ } )', 'print({ %s } "pp"); $buf', '$gr'],
  ['printf { }', 'printf { %s } "%%s","pp"; $buf', '$gr'],
  ['system { }', 'system { %s } "sh","-c","exit 3"', '"/bin/sh"'], ['system({ } )', 'system({ %s } "sh","-c","exit 3")', '"/bin/sh"'],
  ['m { }', 'm { %s } 3', '$ob'], ['m { }( )', 'm { %s } (3)', '$ob'], ['sort { }', 'sort { %s } 3,1,2', '$b <=> $a'],
  ['map { }', 'map { %s } 1,2', '$_ + 1'], ['do { }', 'do { %s }', '$ar'], ['eval { }', 'eval { %s }', '$ar'],
  ['"${ }"', '"${ %s }"', '$sr'], ['"@{ }"', '"@{ %s }"', '$ar'],
);
my @body = (
  ['E', '%s'], ['E;', '%s;'], ['; E', '; %s'], ['no strict; E', 'no strict; %s'], ['my; E', 'my $q = 1; %s'], ['S; E', '$x = 9; %s'],
  ['S; E;', '$x = 9; %s;'], ['if', 'if (1) { %s } else { 0 }'], ['E if', '%s if 1'], ['L: E', 'LL: %s'], ['return in do', 'do { 1; %s }'],
  ['{ E }', '({ k => %s })->{k}'], ['# c E', "# c\n %s"], ['E, E', '(0, %s)[1]'],
);
sub block_cells {
  for my $s (@slot) {
    for my $b (@body) { add('block', $s->[0], $b->[0], sprintf $s->[1], sprintf $b->[1], $s->[2]) }
  }
  return;
}

# --- the word, scalar or block before the arguments
my @obj = (['Class', 'Kl'], ['unseen Class', 'Unkn'], ['lower class', 'klow'], ['Q::Class', 'Kl::Sub'], ['Class::', 'Kl::'], ['caps class', 'KLC'],
  ['a sub name', 'fA'], ['handle', 'GG'], ['STDERR-like', 'GW'], ['$x', '$ob'], ['$$x', '$$rob'], ['${$x}', '${$rob}'], ['{ E }', '{$ob}'], ['$_', '$_']);
my @aft = (['(nothing)', ''], ['"t"', ' "t"'], ['1, 2', ' 1, 2'], ['( )', '(1)'], [' ( )', ' (1)'], [', 9', ', 9'], ['=> 9', ' => 9'], ['->m', '->m'],
  ['|| 5', ' || 5'], ['. "z"', ' . "z"'], ['? :', ' ? 5 : 6'], ['or 5', ' or 5'], ['- 1', ' - 1'], ['-1', ' -1'], ['[0]', ' [4]'], ['{ }', ' {a=>1}'],
  ['$v', ' $x'], ['@a', ' @a'], ['eq', ' eq "z"'], ['x 2', ' x 2']);
# A column that would read a reference as a number is no cell.
sub addr_col {
  my ($o, $a) = @_;
  return ($a eq '- 1' || $a eq '-1' && $o ne '$x') && $o =~ /^\$[x\$\{]/;
}
sub sort_col {
  my ($o, $a) = @_;
  return $o ne '{ E }' && !addr_col($o, $a) && $a =~ /1, 2|@|\( \)|, 9|or|eq|x 2|->|"t"|-/;
}
sub slot_cells {
  for my $o (@obj) {
    for my $a (@aft) {
      add('indir', "new $o->[0]",  $a->[0], "new $o->[1]$a->[1]");
      add('indir', "meth $o->[0]", $a->[0], "meth $o->[1]$a->[1]");
      add('indir', "METH $o->[0]", $a->[0], "METH $o->[1]$a->[1]");
      add('indir', "c ? new $o->[0] : 0", $a->[0], "(1 ? new $o->[1]$a->[1] : 0)");
      (my $h = $o->[1]) =~ s/rob/rgr/g;
      $h =~ s/ob/gr/g;
      if (!addr_col($o->[0], $a->[0])) {
        add('handle', "print $o->[0]",   $a->[0], "print $h$a->[1]; \$buf");
        add('handle', "print($o->[0] )", $a->[0], "print($h$a->[1]); \$buf");
      }
      next if !sort_col($o->[0], $a->[0]);
      (my $c = $o->[1]) =~ s/rob/rcmp/g;
      $c =~ s/ob/cmp/g;
      $c = 'cmpf' if $o->[0] eq 'a sub name';
      add('handle', "sort $o->[0]",   $a->[0], "sort $c$a->[1]");
      add('handle', "sort($o->[0] )", $a->[0], "sort($c$a->[1])") if $a->[0] !~ /^(?:or 5|eq|x 2)\z/;
    }
  }
  # what begins a term there and is an operator elsewhere (toke.c: XTERM): a glob,
  # a hash, a call, a readline
  for my $o (@obj[0 .. 5]) {
    for my $a ('* 2', '% 2', '& 1', '<GG>', '*GG', '%o', '&id(3)', '/ 2', '< 4', '== 3', '&& 5', '// 5', '=~ /K/', '..5') {
      add('indir', "$_ $o->[0]", $a, "$_ $o->[1] $a") for qw(new meth);
    }
  }
  for my $o (['$p', '$sh'], ['$$p', '$$rsh'], ['${$p}', '${$rsh}'], ['{$p}', '{$sh}'], ['$_', '$shu']) {
    for my $f ('system', 'CORE::system') {
      add('handle', "system $o->[0]",   $f, "$f $o->[1] 'sh','-c','exit 3'");
      add('handle', "system($o->[0] )", $f, "$f($o->[1] 'sh','-c','exit 3')");
    }
  }
  return;
}

# --- a call that ends in a block, and what follows it
my @call = (['f(&) { }', 'only { 3 }'], ['f(&;@) { }', 'opt { 3 }'], ['f(&) sub { }', 'only sub { 3 }'], ['f(&)( sub )', 'only(sub { 3 })'],
  ['do { }', 'do { 3 }'], ['eval { }', 'eval { 3 }'], ['map { }', 'map { $_ } 3'], ['map { } (arg)', 'map { $_ }'], ['sort { }', 'sort { $a <=> $b }']);
my @next = ('', '? 5 : 6', '|| 5', '&& 5', '// 5', '. "z"', '== 3', 'eq "z"', 'ne "z"', '=~ /3/', '!~ /3/', 'x 2', '* 2', '/ 2', '% 2', '** 2', '+ 1', '- 1',
  '-1', '+1', '< 4', '> 4', '<= 4', '<=> 4', 'cmp 4', '| 1', '& 1', '^ 1', '<< 1', '..5', ', 9', '=> 9', 'or 5', 'and 5', 'xor 5', '-e "/"', '-d "/"', '@a',
  '$x', '(1,2)', '"t"', '[1]', '{a=>1}', '!1', '\$x', '%o', '&id(3)', '*GG', '<GG>', '->[0]');
sub after_cells {
  for my $c (@call) {
    for my $n (@next) {
      my $col = length $n ? $n : '(nothing)';
      add('after', $c->[0], $col, "$c->[1] $n");
      add('after', "list: $c->[0]", $col, "id2(1, $c->[1] $n)") if $c->[0] =~ /^f/;
    }
  }
  return;
}

# The ids of the cells perl compiles and answers: one perl, a child per cell.
sub answered {
  my ($cells) = @_;
  my ($fh, $file) = tempfile("pcl-term-$$-XXXXX", TMPDIR => 1, SUFFIX => '.pl', UNLINK => 1);
  print $fh $PRE, <<'EOP';
sub ask { my ($id, $src) = @_; my $p = fork(); die "fork: $!" if !defined $p;
  if (!$p) { open STDOUT, '>', '/dev/null'; open STDERR, '>', '/dev/null'; my $ok = eval $src; exit($ok ? 0 : 1) }
  waitpid $p, 0; syswrite STDOUT, "$id\n" if !$?; }
EOP
  for my $c (@$cells) {
    my $src = "$c->{body} 1";
    $src =~ s/([\\'])/\\$1/g;
    print $fh "ask('$c->{id}', '$src');\n";
  }
  close $fh or die "$file: $!";
  my @cmd = (ClosedSet::fence(), $^X, $file);
  open my $in, '-|', @cmd or die "term.pl: $cmd[0]: $!\n";
  my %ok = map { chomp; ($_ => 1) } <$in>;
  close $in or die "term.pl: perl could not be asked about the cells (status $?)\n";
  return \%ok;
}

sub cells {
  chain_cells();
  block_cells();
  front_cells();
  slot_cells();
  after_cells();
  my $ok = answered(\@C);
  return [ map { ClosedSet::cell(id => $_->{id}, set => 'term', name => $_->{name}, shape => $_->{shape}, pre => $PRE, body => $_->{body}) }
           grep { $ok->{ $_->{id} } } @C ];
}

ClosedSet::cli('term', \&cells);
