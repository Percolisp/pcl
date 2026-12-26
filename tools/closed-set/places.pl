#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# places.pl -- closed set D (batch s553t): every kind of scalar PLACE x every
# WAY OF WRITING one, perl against PCL.
#
#   places.pl gen DIR | run DIR [--jobs N] [--batched] | report RUN CAUSES OUT
#
# perl's rule: op.c Perl_op_lvalue_flags -- one `case` list says which ops are
# an lvalue, WHATEVER writes through them, and every writer hands its operand
# to it (the assignment, the compound assignment, `\', the `foreach' list, a
# call's arguments, a builtin's written slot).  So a place that works under
# one writer works under all.
#
# ROWS (@P): a `my' and an `our' scalar, an array and a hash element, a nested
# element that autovivifies, `$$r', `${$r}', `$r->[0]', `$r->{k}', a one-
# element slice, `$_', `$_[0]', a `local'-ed scalar, a ternary of scalars and
# of elements, a parenthesised scalar, `my $x' at the site, `(my $x = INIT)',
# a substr and a vec lvalue, an lvalue sub's result; an element and a `${...}'
# over a CALL and a subscript that counts, whose reader prints how often the
# place's expression ran.
# COLUMNS (@W): `=' (void, valued, tested); every assignment variant of
# %overload::ops + the three logical ones; ++ / -- ; a list assignment's first
# and last member; `\'; the aliases ($_[0], a method's, a `\$' prototype,
# foreach, map, grep); chomp chop s/// tr/// pos; local; the builtins that
# write an argument (writers() below reads them from prototype("CORE::NAME")
# and dies on one it does not know); a handle or a reference vivified in it.
# A cell prints R (the expression's value, where the column takes one) and P
# (the place read back through its owner).
use strict;
use warnings;
use FindBin;
use lib "$FindBin::Bin", "$FindBin::Bin/../lib";
use ClosedSet;
use Pod::Functions ();
use overload ();

my $PRE = <<'EOP';
use strict; no strict 'refs'; no warnings;
our $os; my $lvv;
sub d { my $v = shift; return 'U' if !defined $v; return 'REF:' . ref($v) if ref $v; $v =~ s/([^ -~])/sprintf '<%02x>', ord $1/ge; return "'$v'" }
sub aw { $_[0] = 7; return }
sub mw { $_[1] = 7; return }
sub pw(\$) { ${ $_[0] } = 7; return }
sub lv :lvalue { $lvv }
sub fh { open my $o, '>', 'in.txt' or die; print $o "L1\nL2\n"; close $o; open my $i, '<', 'in.txt' or die; return $i }
package TSC { sub TIESCALAR { my $v = 42; bless \$v, shift } sub FETCH { ${ $_[0] } } sub STORE { ${ $_[0] } = $_[1] . 't' } }
EOP

# id => [ setup (INIT = the column's initial value), place, reader ]
my @P = (
  [my       => 'my $x = INIT;',                     '$x',            'd($x)'],
  [our      => '$os = INIT;',                       '$os',           'd($os)'],
  [aelem    => 'my @a = (1, INIT, 3);',             '$a[1]',         'd($a[1]) . "#" . @a'],
  [helem    => 'my %h = (k => INIT, j => 3);',      '$h{k}',         'd($h{k}) . "#" . keys(%h)'],
  [nested   => 'my %n;',                            '$n{a}[1]{b}',   'd($n{a}[1]{b})'],
  [deref    => 'my $v = INIT; my $r = \$v;',        '$$r',           'd($v)'],
  [derefb   => 'my $v = INIT; my $r = \$v;',        '${$r}',         'd($v)'],
  [refelem  => 'my @a = (INIT, 3); my $r = \@a;',   '$r->[0]',       'd($a[0]) . "#" . @a'],
  [refhelem => 'my %h = (k => INIT); my $r = \%h;', '$r->{k}',       'd($h{k}) . "#" . keys(%h)'],
  [slice    => 'my @a = (1, INIT, 3);',             '@a[1]',         'd($a[1]) . "#" . @a'],
  [topic    => '$_ = INIT;',                        '$_',            'd($_)'],
  [arg      => 'my $v = INIT;',                     '$_[0]',         'd($v)', 'SUB'],
  [localed  => '$os = "old"; local $os = INIT;',    '$os',           'd($os)'],
  [ternary  => 'my $x = INIT; my $t = 1;',          '($t ? $x : $os)', 'd($x) . d($os)'],
  [ternelem => 'my @a = (1, INIT); my %h = (k => 3); my $t = 1;', '($t ? $a[1] : $h{k})', 'd($a[1]) . d($h{k})'],
  [paren    => 'my $x = INIT;',                     '($x)',          'd($x)'],
  [mysite   => '',                                  'my $m',         'd($m)'],
  [myinit   => '',                                  '(my $m = INIT)', 'd($m)'],
  [substr   => 'my $x = INIT; $x = "$x" . "cd";',   'substr($x, 0, 2)', 'd($x)'],
  [vec      => 'my $x = ""; vec($x, 0, 8) = INIT;', 'vec($x, 0, 8)', 'd($x)'],
  [lvsub    => '$lvv = INIT;',                      'lv()',          'd($lvv)'],
  # a place whose EXPRESSION has a side effect (#8209): $N counts its evaluations
  [callelem => 'my %h = (k => INIT); my $N = 0; my $F = sub { $N++; \%h };', '$F->()->{k}', 'd($h{k}) . "#$N"'],
  [callref  => 'my $v = INIT; my $N = 0; my $F = sub { $N++; \$v };', '${ $F->() }', 'd($v) . "#$N"'],
  [sidekey  => 'my @a = (1, INIT, 3); my $N = 1;',  '$a[$N++]',      'd($a[1]) . "#$N"'],
);

# The builtins that write an argument slot.  The prototype says which take a
# reference to a scalar; each has a column or a reason.
my %WRITER = (
  read    => ['$R = read($fh, PLACE, 2);', 'my $fh = fh();'],
  sysread => ['$R = sysread($fh, PLACE, 2);', 'my $fh = fh();'],
  undef   => ['undef PLACE;'],
  tie     => ['tie(PLACE, "TSC"); $R = PLACE;'],
  pos     => ['pos(PLACE) = 1; $R = PLACE =~ /\G2/g ? 1 : 0;'],
);
my %NOT_WRITER = (recv => 'a socket', lock => 'a no-op without threads', tied => 'reads', untie => 'reads (tie has the column)');
# the builtins that put a new HANDLE into an undefined place
my %VIVIFIES = (
  open    => ['open(PLACE, "<", "in.txt"); $R = readline(PLACE);', 'fh();'],
  opendir => ['opendir(PLACE, "."); $R = defined(readdir(PLACE)) ? 1 : 0;'],
  pipe    => ['pipe(PLACE, my $w); $R = defined fileno($w) ? 1 : 0;'],
  sysopen => ['sysopen(PLACE, "in.txt", 0); $R = readline(PLACE);', 'fh();'],
);
sub writers {
  my @w;
  for my $n (sort keys %Pod::Functions::Type) {
    my $p = eval { prototype("CORE::$n") };
    next if !defined $p || $p !~ /\\\$|\\\[\$/;
    next if $NOT_WRITER{$n};
    my $t = $WRITER{$n} or die "places.pl: the builtin `$n' ($p) takes a scalar by reference: give it a column or a reason\n";
    push @w, [$n, 12, @$t];
  }
  push @w, map { [$_, 'undef', @{ $VIVIFIES{$_} }] } sort keys %VIVIFIES;
  return @w;
}

# id => [ initial value, code (PLACE; $R is the value), extra setup, NOWRAP ]
sub columns {
  my @w = ([assign => 12, 'PLACE = 7;'], [chain => 12, '$R = (PLACE = 7);'],);
  my %slug = ('+' => 'add', '-' => 'sub', '*' => 'mul', '/' => 'div', '%' => 'mod', '**' => 'pow', '<<' => 'shl',
              '>>' => 'shr', 'x' => 'rep', '.' => 'cat', '&' => 'band', '|' => 'bor', '^' => 'bxor',
              '&.' => 'sand', '|.' => 'sor', '^.' => 'sxor');
  my %cat = map { $_ => 1 } map { split ' ', $overload::ops{$_} } qw(assign binary);
  for my $op (sort grep { /=\z/ } keys %cat) {
    my $s = $slug{ $op =~ s/=\z//r } // die "places.pl: no name for the operator $op\n";
    push @w, ["as_$s", 12, $op =~ /\.=\z/ && $op ne '.=' ? "use feature 'bitwise'; PLACE $op \"3\";" : "PLACE $op 3;"];
  }
  push @w, (
    [as_and => 12, 'PLACE &&= 3;'], [as_or => 0, 'PLACE ||= 3;'], [as_dor => 'undef', 'PLACE //= 3;'],
    [inc => 12, 'PLACE++;'], [preinc => 12, '$R = ++PLACE;'], [postinc => 12, '$R = PLACE++;'],
    [predec => 12, '$R = --PLACE;'], [postdec => 12, '$R = PLACE--;'],
    [list_first => 12, '(PLACE, my $z) = (7, 8); $R = $z;'], [list_last => 12, '(my $z, PLACE) = (7, 8); $R = $z;'],
    [refwrite => 12, 'my $ref = \PLACE; $$ref = 7;'],
    [argwrite => 12, 'aw(PLACE);'], [methwrite => 12, 'main->mw(PLACE);'],
    [protoref => 12, 'pw(PLACE);'],
    [foreach => 12, 'for my $e (PLACE) { $e = 7 }'], [foreach_s => 12, 'for (PLACE) { s/1/z/ }'],
    [map => 12, 'my @j = map { $_ = 7 } PLACE;'], [grep => 12, 'my @j = grep { $_ .= 8 } PLACE;'],
    [chomp => '"12\n"', '$R = chomp(PLACE);'], [chomp_as => 12, 'chomp(PLACE = "9\n");'], [chop => 12, '$R = chop(PLACE);'],
    [subst => 12, '$R = PLACE =~ s/1/a/;'], [trans => 12, '$R = PLACE =~ tr/1/z/;'],
    [local => 12, '{ local PLACE = 7; $R = READER; }'],
    [readline => 12, 'PLACE = <$fh>;', 'my $fh = fh();'], [readappend => 12, 'PLACE .= <$fh>;', 'my $fh = fh();'],
    [substr4 => 12, '$R = substr(PLACE, 0, 1, "z");'], [substrl => 12, 'substr(PLACE, 0, 1) = "z";'],
    [vecl => 12, 'vec(PLACE, 0, 8) = 65;'],
    [memhandle => 12, 'open(my $o, ">", \PLACE); print $o "hi"; close $o;'],
    [viv_push => 'undef', 'push @{ PLACE }, 7;'], [viv_elem => 'undef', 'PLACE->{x} = 7;'],
  );
  return (@w, writers());
}

sub cells {
  my @c;
  for my $w (columns()) {
    my ($wid, $init, $code, $setup) = @$w;
    for my $p (@P) {
      my ($pid, $ps, $place, $reader, $wrap) = @$p;
      my $op = $code;
      $op =~ s/\bREADER\b/$reader/g;
      $op =~ s/\bPLACE\b/$place/g;
      $op = "(sub { $op })->(\$v);" if $wrap;
      my $body = 'my $R; ' . ($setup ? "$setup " : '') . "$ps\n$op\n"
               . "print 'R=', d(\$R), ' P=', $reader, \"\\n\";\n";
      $body =~ s/\bINIT\b/$init/g;
      # in a SUB of its own: PCL keeps a `my` scalar of a sub in a raw slot, one of a
      # batch's block in a box, and the writers that miss the raw slot are findings
      $body = "sub cell%N% {\n${body}return }\ncell%N%();\n";
      push @c, ClosedSet::cell(id => "p-$pid-$wid", set => 'places', name => $pid, shape => $wid,
                               flags => 'rc01', pre => $PRE, body => $body);
    }
  }
  return \@c;
}

ClosedSet::cli('places', \&cells);
