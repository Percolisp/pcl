#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# THE GRAMMAR OF A TERM (#7670, docs/term-reducer-design-s557.md): each rule of
# perly.y has one reader in Pl::PExpr.
# Part 1: the values, perl beside PCL on one program per step (one SBCL launch
#         each).  `same' rows were right before too and are what a wrong fix
#         breaks; a `refused' row is a statement PCL drops: loud, never silent.
# Part 2: the guard: nobody else asks the questions that have moved.
# The whole grammar, cell by cell: tools/closed-set/term.pl.
use v5.20;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $root    = "$RealBin/../..";
my $DIR     = tempdir(CLEANUP => 1);
my @sbcl_rt = PCLCore::sbcl_prefix("$root/cl/pcl-runtime.lisp");

# Each line of PROGRAM is `label => code'; the value is the list CODE yields.  A
# line PCL drops, or that dies, is that line's answer only.
my $TOP = <<'EOP';
use strict; use warnings; no warnings;
sub T { my ($l, $c) = @_; my @r = eval { $c->('A0', 'A1') }; my $e = $@; $e =~ s/ at .*//s;
  print "$l\t", ($e ne '' ? "DIED $e" : join('|', map { defined $_ ? $_ : 'undef' } @r)), "\n" }
EOP
sub compare {
  my ($pre, @lines) = @_;
  my ($fh, $pl) = tempfile(DIR => $DIR, SUFFIX => '.pl');
  my $n = 0;
  print $fh $TOP, $pre, map { "T(" . $n++ . ", sub { $_->[1] });\n" } @lines;
  close $fh;
  my $answers = sub { my %a = map { /^(\d+)\t(.*)/ ? ($1 => $2) : () } split /\n/, $_[0]; return \%a };
  my $perl = $answers->(scalar `$^X $pl 2>$DIR/perl.err`);
  my ($cl, $err) = PCLCore::transpile_raw("$root/pl2cl $pl");
  open my $out, '>', "$pl.lisp" or die "$pl.lisp: $!";
  print $out $cl;
  close $out;
  my $pcl = $answers->(scalar `cd $DIR && sbcl @sbcl_rt --load $pl.lisp 2>$DIR/pcl.err`);
  for my $i (0 .. $#lines) {
    my ($what, $code) = @{ $lines[$i] };
    BAIL_OUT("perl does not answer: $code") if !defined $perl->{$i};
    my $want = $what eq 'refused' ? 'DIED PCL: statement not supported' : $perl->{$i};
    is($pcl->{$i} // 'no answer', $want, "$what: $code");
  }
  return;
}

# ── step 1: a cast and its operand are a TERM: nothing binds tighter (#9070 #8202 #7571)
compare(<<'EOP',
my $v = 3; my $r = \$v; my @l = (4, 5, 6); my $ar = \@l; my %h = (k => 7); my $hr = \%h; my $f = sub { 2 }; my $y = 5; my $q = \\$y;
sub inc { ${$_[0]}++; 1 }
EOP
  [ cast    => '$$r ** 2' ],
  [ cast    => '${$r} ** 2' ],
  [ cast    => '-$$r ** 2' ],
  [ cast    => '!$$r ** 2' ],
  [ cast    => '$$r ** 2 ** 0' ],
  [ cast    => 'my $t = 0; $t += $$_ ** 2 for map { \$_ } @l; $t' ],
  [ cast    => '@$ar ** 2' ],
  [ cast    => '$#$ar ** 2' ],
  [ cast    => '$#{$ar} ** 2' ],
  [ cast    => '&$f ** 3' ],
  [ cast    => 'my $m = [1]; $#{$m}++; scalar @$m' ],
  [ cast    => 'my $m = [1, 2, 3]; my $o = $#$m--; ($o, "@$m")' ],
  [ cast    => 'my $o = $$$q++; ($o, $y)' ],
  [ cast    => 'my $o = ${$$q}--; ($o, $y)' ],
  [ cast    => 'my $s = "x"; $$s++; 1' ],
  [ cast    => 'my @m; inc($m[1]); ${$m[1]}' ],
  [ same    => 'ref \\$$r' ],
  [ same    => 'ref \\@$ar' ],
  [ same    => '- -$$r' ],
  [ same    => '2 ** -$$r' ],
  [ same    => '2 ** $$r' ],
  [ same    => 'my $n = 3; my $p = \\$n; (++$$p, $n)' ],
  [ same    => 'my $n = 3; my $p = \\$n; ($$p--, $n)' ],
  [ same    => 'my $n = 3; my $p = \\$n; ($$p++, $$p++, $n)' ],
  [ same    => '$$hr{k} ** 2' ],
  [ same    => '$$ar[1] ** 2' ],
  [ same    => 'my $g = "/"; my $p = \\$g; -e $$p' ],
  [ same    => '~$$r & 7' ],
  [ same    => '$r->$* ** 2' ],
  [ same    => 'my $u; $$u++; $$u' ],
  [ cast    => 'my $n = {}; ${$n->{a}}++; ${$n->{a}}++; ${$n->{a}}' ],
);

# ── step 2: where the arguments of a call end (#8053 #6309 #3838; `f { } || x`)
compare(<<'EOP',
{ package Foo; sub new { my $c = shift; bless { v => "new(@_)" }, $c } sub meth { shift; "m(@_)" } sub v { $_[0]{v} } }
sub blk (&) { $_[0]->() } sub opt (&;@) { my $c = shift; "opt" . $c->() . "(@_)" } sub show { join "|", map { ref $_ ? $_->v : $_ } @_ } my @l = (7, 8); my $x = 4;
EOP
  [ end     => 'show(1 ? new Foo : 0)' ],
  [ end     => 'show(1 ? new Foo 1, 2 : 0)' ],
  [ end     => 'show(new Foo || "z")' ],
  [ end     => 'my $o = new Foo || die "none"; $o->v' ],
  [ end     => 'meth Foo . "z"' ],
  [ end     => 'meth Foo eq "z" ? 1 : 2' ],
  [ end     => 'show(new Foo && 7)' ],
  [ end     => '(blk { 0 } ? "yes" : "no", "name")' ],
  [ end     => 'blk { 0 } || "dflt"' ],                  # Plack::Test::Suite line 17
  [ end     => 'return blk { 2 } && "d"' ],
  [ end     => 'blk { 2 } . "d"' ],
  [ end     => 'blk { 2 } == 2 ? "e" : "n"' ],
  [ end     => 'blk { "ab" } =~ /b/ ? 1 : 0' ],
  [ end     => 'opt { 2 } || 4' ],
  [ end     => 'opt { 2 } ? 3 : 4' ],
  [ same    => 'show(new Foo - 1)' ],                    # a term begins: (-1) is the argument
  [ same    => 'show(new Foo !1)' ],
  [ same    => 'show(new Foo x => 1, lt => 2)' ],        # keys, not operators
  [ same    => 'show(new Foo $x ? 1 : 2)' ],
  [ same    => '(show(new Foo or 5))' ],
  [ same    => 'show(new Foo, 3)' ],
  [ same    => '(new Foo 1)->v . "z"' ],
  [ same    => 'opt { 2 } - 1' ],
  [ same    => 'opt { 2 } @l' ],
  [ same    => '(opt { 2 } (1, 2), 3)' ],
  [ same    => '(opt { 2 }, 5)' ],
  [ same    => 'opt { 2 } opt { 3 } 4' ],
  [ same    => '(1 ? opt { 2 } 3 : 0)' ],
  [ same    => 'opt { 2 } /4/ ? 1 : 2' ],
  # THE BREAKING CASE.  Behind the block, and behind the object, perl expects a
  # term: `* 2` is the glob *2, `% 2` the hash %2.  PCL refuses the statement; it
  # must not compute a product.
  [ refused => 'opt { 2 } * 2' ],
  [ refused => 'opt { 2 } % 2' ],
  [ refused => 'my @r = (1, opt { 2 } * 2); @r' ],
  [ refused => 'show(new Foo * 2)' ],
  [ refused => 'meth Foo % 2' ],
);

# ── step 3: the casts in front of an arrow or a list are the target's (#7521 #6601)
compare(<<'EOP',
{ package Foo; sub m { shift; "m(@_)" } sub o { $_[0] } }
my $o = bless {k => "v", a => [5, 6]}, "Foo"; my $g = \*STDOUT; my $c = sub { $o }; my $rc = \$c;
my $l = sub { "l(@_)" }; my $rl = \$l; my $rrl = \$rl; my $A = sub { [7, [9]] }; sub id { "id(@_)" } sub F () { 5 } my $x = 7; my @a = (3);
EOP
  [ arrow   => '&$c->{k}' ],
  [ arrow   => '&$c->{a}[1]' ],
  [ arrow   => '&$A->[1][0]' ],
  [ arrow   => '&$$rc->{a}->[0]' ],
  [ arrow   => 'scalar &$A->@*' ],
  [ arrow   => '&$c->m' ],
  [ arrow   => '&$c->m(1, 2)' ],
  [ arrow   => '&$$rc->o->m(3)' ],
  [ arrow   => '&{$c}->m(4)' ],
  [ arrow   => 'my $n = "m"; &$c->$n(5)' ],
  [ arrow   => 'my $r = \$g; *$$r->autoflush(1); "ok"' ],
  [ list    => '&$$rl(1)' ],
  [ list    => '&$$$rrl(1, 2)' ],
  [ list    => '(&$$rl(1) . "z", 2)' ],
  [ list    => '&$$rc()->m(7)' ],
  [ spaced  => 'my $r = \& id; $r->(1)' ],
  [ spaced  => '(& id(1), "a" . & id(2))' ],
  [ spaced  => '(defined & id ? 1 : 0, exists & nosuch ? 1 : 0)' ],
  [ spaced  => 'sub { return & id }->(8)' ],             # the live @_
  [ spaced  => 'my %d = (a => \& id); $d{a}->(3)' ],
  # THE BREAKING CASES: the live @_ goes to &$k, not to what it returns; a `&'
  # behind a value is the operator; `*$o' of an object is no glob.
  [ args    => 'my $k = sub { my @o = @_; sub { "got(@o|@_)" } }; sub { &$k->(5) }->(3, 4)' ],
  [ args    => 'my $k = sub { [@_] }; sub { &$k->[1] . &{$k}->[0] }->(3, 4)' ],
  [ same    => '&$l(1)' ],
  [ same    => '&{$l}(1)' ],
  [ same    => '($x & F, $a[0] & F, F & F, (3) & F)' ],
  [ same    => 'eval { *$o->m; 1 } ? "lived" : "died"' ],
);

# ── Part 2: the guard ───────────────────────────────────────────────────────
# A question that has moved has one function.  Each count below is the code
# lines of Pl/PExpr.pm that ask it themselves; a later step lowers it, nothing
# raises it (docs/term-reducer-design-s557.md, 5e).
my @COUNTS = (
  [ 'asks _call_args_end',                    qr/->_call_args_end\(/,        3 ],
  [ 'asks _arrow_invocant',                   qr/->_arrow_invocant\(/,       7 ],
  [ 'folds a cast run before an arrow itself', qr/->_all_arrow_deref_casts\(/, 2 ],
  [ 'folds a cast run without an arrow',      qr/->_all_scalar_casts\(/,     1 ],
  [ 'looks for xor as an end',                qr/eq 'xor'/,                 3 ],
  [ 'tests for a Cast token',                 qr/PPI::Token::Cast\b(?!->new)/, 34 ],
);
sub askers {
  my ($text, $re) = @_;
  $text =~ s/^=\w.*?^=cut$//gms;
  return scalar grep { s/(?<![\$\\])#.*//r =~ $re } split /\n/, $text;
}
my $pexpr = do { local $/; open my $h, "<", "$RealBin/../PExpr.pm" or die "PExpr.pm: $!"; <$h> };
for my $c (@COUNTS) {
  my ($what, $re, $max) = @$c;
  my $n = askers($pexpr, $re);
  cmp_ok($n, '<=', $max, "$what: no new asker") or diag("ask the one function; lower the count here when one goes");
  cmp_ok($n, '>', 0, "$what: the pattern still finds the askers there are");
}
is(askers("  last if \$op eq 'xor';   # an end\n# eq 'xor'\n", $COUNTS[4][1]), 1, 'an asker put back is counted, a comment is not');

done_testing;
