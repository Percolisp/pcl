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

# ── step 4: a block in term position is a block (#1952 #2096 #938)
compare(<<'EOP',
my $x = 4; my @a = (1, 2, 3); my $ar = \@a; our %hr0 = (k => 1, l => 2); my $hr = \%hr0; my $n = 0; our $name = 9; our @name = (8, 7);
sub sw { swap(@{ $n++; $ar }) } sub swap { @_[0, 1] = @_[1, 0]; "@_" } our @dflt = (5, 6); our @shift = (3, 4); sub nm { $name }
EOP
  [ block   => '@{ $n++; $ar }' ],
  [ block   => '${ $n++; \$x } . "z"' ],
  [ block   => '%{ 1; $hr } ? "t" : "f"' ],
  [ block   => '&{ 1; sub { "c(@_)" } }(3)' ],
  [ block   => '${ 1; $ar }[1] . ${ 1; $hr }{k}' ],
  [ block   => '(@{ 1; $ar }[0, 1], @{ 1; $hr }{qw(k l)}, $#{ 1; $ar })' ],
  [ block   => '@{ if ($x) { $ar } else { [0] } }' ],
  [ block   => '@{ $ar if $x }' ],
  [ block   => '${; do { j: \3 } }' ],                  # t/op/goto.t
  [ block   => 'map { ${ no strict; \$_ } } 1, 2' ],    # t/op/lex.t
  [ string  => '"<@{ $n++; $ar }><${ 1; \$x }>"' ],
  [ string  => '"<@{ my $t = $ar; [map { $_ * 2 } @$t] }>"' ],
  [ string  => '"<@{ $ar; }>"' ],
  # the block opens a scope: a `my' and a pragma end with it
  [ scope   => 'my $q = 1; my $r = ${ my $q = 5; \$q }; ($q, $r)' ],
  [ scope   => '(${ no strict "refs"; \${"name"} }, eval { my $s = "name"; $$s } // "strict")' ],
  [ scope   => 'my @s = map { my $i = $_; sub { ${ my $j = $i * 2; \$j } } } 1, 2; map { $_->() } @s' ],
  [ string  => 'my $w = "q"; "zqz" =~ /z${ 1; \$w }z/ ? 1 : 0' ],
  [ scope   => 'my $t = "a"; "@{ my $t = q(b); [$t] }$t"' ],
  [ scope   => 'my $k = 0; for my $i (1 .. 4) { my @z = @{ last if $i == 3; $k++; [1] } } $k' ],
  [ scope   => 'my $e = sub { my @z = @{ return "early" if $_[0]; [1] }; "late" }; ($e->(1), $e->(0))' ],
  # ... and is a PLACE: it runs once, and the write goes where its value points
  [ place   => '$n = 0; ${ $n++; \$x } = 7; ($x, $n)' ],
  [ place   => '$n = 0; ${ $n++; \$x } .= "b"; ($x, $n)' ],
  [ place   => '$n = 0; push @{ $n++; $ar }, 4; ("@a", $n)' ],
  [ place   => '$n = 0; @{ $n++; $ar }[0] = 11; ("@a", $n)' ],
  [ place   => '$n = 0; ${ $n++; $hr }{new}++; ($hr->{new}, $n)' ],
  [ place   => 'my %q; push @{ 1; $q{x} }, 1, 2; "@{ $q{x} }"' ],
  [ place   => 'my %q; push @{ +do { 1; $q{x} } }, 1; scalar @{ $q{x} }' ],
  [ place   => 'my %q; ${ 1; $q{x} }{y} = 3; $q{x}{y}' ],
  [ place   => 'my @s = (1, 2); my $r = \@s; swap(@{ 1; $r }); "@s"' ],
  [ place   => '$n = 0; { local ${ $n++; $hr }{k} = 44; $n .= $hr0{k} } ($hr0{k}, $n)' ],
  [ place   => '$n = 0; { local @{ $n++; $hr }{qw(k l)} = (4, 5); $n .= "$hr0{k}$hr0{l}" } ($hr0{k}, $n)' ],
  [ place   => '{ delete local ${ $hr }{k}; $n = exists $hr0{k} ? 1 : 0 } ($n, $hr0{k})' ],
  [ place   => '{ delete local ${ 1; $hr }{k}; $n = exists $hr0{k} ? 1 : 0 } ($n, $hr0{k})' ],
  # the handle, the program and the list of SUPER::m
  [ slot    => 'my $b = ""; open my $fh, ">", \$b; print { 1; $fh } "a", "b"; print({ my $q = $fh; $q } "c"); printf { $fh; } "%s", 1; close $fh; $b' ],
  [ slot    => 'system({ 1; "/bin/sh" } "sh", "-c", "exit 3") >> 8' ],
  # A NAME is asked for first: `{ name }' spells it, `{; name }' calls it
  [ name    => '(${ name }, "@{ name }", ${name})' ],
  [ name    => '(@{shift}, "@{ shift }")' ],
  [ name    => '(sub { @{shift;} })->([3, 4])' ],
  [ name    => '"ab" =~ /(a)(b)/; "@{^CAPTURE}"' ],
  [ name    => 'defined ${^WARNING_BITS} ? 1 : 0' ],
  [ name    => 'no strict; sub w1 { "name" } our $w1 = "v"; (${ w1 }, ${; w1 })' ],
  # a HASH is asked for first too
  [ hash    => 'map { ref } map +{ foo => $_ }, 1, 2' ],
  [ hash    => 'my %c = map {; "k$_" => 1 } 1, 2; join ",", sort keys %c' ],
  [ hash    => 'my @m = map { %$_ } { a => 1 }; "@m"' ],
  [ hash    => 'my $h = { %$hr, z => 1 }; ref $h' ],
  [ hash    => 'my @m = map { { foo => $_ } } 1; ref $m[0]' ],
  [ hash    => '%{ { foo => 1 } }' ],
  # the hot forms
  [ same    => '("${\ ($x)}", "@{[ 1, 2 ]}", @{ $ar }, ${ $ar }[0])' ],
  # a prefix ++ / -- starts the operand of a named unary
  [ unary   => 'my $i = 1; (lc ++$i, length --$i, $i)' ],
  [ unary   => 'my $i = 1; study ++$i; $i' ],
  # THE BREAKING CASE: a word before a block of several statements is perl's
  # indirect object, no argument: refused, never run as one.
  [ refused => 'nosuch { 1; $x } 3' ],
);

# ── step 5: the slot of a list operator, `LSTOP indirob listexpr' (#5621 #5622)
compare(<<'EOP',
our $buf = ""; open our $fh, ">", \$buf or die; our ($x, $y) = (5, 3); our @l = (3, 1, 2); our %h = (r => \$fh); our $ok = 1;
our $sub = sub { $b <=> $a }; our $rf = \$fh; our $rrf = \$rf; our $rs = \$sub; our $rx = \$x; our $ar = [7, 8]; our $p = "/bin/sh"; our $rp = \$p;
sub f { $a <=> $b } sub g { reverse @_ } sub out { close $fh; my $r = $buf; open $fh, ">", \$buf; $r }
sub sel { my $c = shift; my $q = select($fh); eval { $c->() }; select($q); out() } sub ex { $? >> 8 }
{ package Ob; sub new { my $c = shift; bless { v => "new(@_)" }, $c } sub system { ref $_[1] } sub v { $_[0]{v} } sub m { shift; join ",", map { ref || $_ } @_ }
  package De; our @ISA = "Ob"; sub h { $_[0]->SUPER::m({ a => 1 }) } sub i { my $s = shift; SUPER::m { $s, 1, 2 } } }
EOP
  [ handle  => 'print $$rf "a", "b"; out()' ],
  [ handle  => 'print ${$rf} "a", "b"; out()' ],
  [ handle  => 'print $$$rrf @l; out()' ],
  [ handle  => 'print($$rf "a", "b"); out()' ],
  [ handle  => 'print(${$rf} ("a", "b")); out()' ],
  [ handle  => 'printf $$rf "%s-%s", 1, 2; out()' ],
  [ handle  => 'print ${ $h{r} } "t"; out()' ],
  [ handle  => 'print ${fh} "t"; out()' ],
  [ handle  => 'print $$_ "q" for \$fh; out()' ],
  [ same    => 'print $fh @l; out()' ],
  [ same    => 'print {$ok ? $fh : *STDERR} "x"; out()' ],
  [ same    => 'my %t = (o => $fh); print { $t{o} } "x"; out()' ],
  [ same    => 'printf STDOUT "%s", ""; print STDOUT (""); 1' ],
  [ same    => 'print $fh -1; out()' ],
  [ same    => 'print $fh (1, 2); print($fh 3); out()' ],
  # no handle there: an operator, a subscript, a comma or nothing behind the scalar
  [ item    => '(sel(sub { print $x - 1 }), sel(sub { print $x-1 }), sel(sub { print($x - 1) }))' ],
  [ item    => '(sel(sub { print $x, $y }), sel(sub { print $x . $y }), sel(sub { print $x for 1, 2 }))' ],
  [ item    => '(sel(sub { print $$rx - 1 }), sel(sub { print $$rx, 1 }), sel(sub { print $$rx }), sel(sub { print $$rx x 2 }))' ],
  [ item    => '(sel(sub { print $$ar[0] }), sel(sub { print ${$ar}[0] - 1 }), sel(sub { print $$rx ? 1 : 2 }))' ],
  # THE BREAKING CASE: behind `$$x' a glued sign is binary; behind `$x' it is not
  [ item    => '(sel(sub { print $$rx -1 }), sel(sub { print ${$rx} -$y }), sel(sub { print $$rx +$y, 1 }))' ],
  [ item    => 'join ",", sort $$rx -1, 2' ],
  [ sort    => 'join "", sort $$rs @l' ],
  [ sort    => 'join "", sort ${$rs} 1, 2, 3' ],
  [ sort    => 'join "", sort($$rs @l)' ],
  [ sort    => 'join ",", (1 ? sort $$rs @l : 0), 9' ],
  [ same    => '(join("", sort $sub @l), join("", sort($sub @l)), join(",", sort $x, $y), join(",", sort($x, $y)))' ],
  [ same    => '(join("", sort f @l), join("", sort f (@l)), join("", sort f(@l)), join("", sort(f @l)))' ],
  [ same    => 'join "", sort(g(@l))' ],
  [ same    => '(join("", sort { $a <=> $b } @l), join("", sort({ $b <=> $a } @l)), join(",", sort $$ar[1], $$ar[0]))' ],
  [ program => 'system $p "sh", "-c", "exit 3"; ex()' ],
  [ program => 'system $$rp "sh", "-c", "exit 3" and 1; ex()' ],
  [ program => 'system(${$rp} "sh", "-c", "exit 3"); ex()' ],
  [ program => 'CORE::system($p "sh", "-c", "exit 3"); ex()' ],
  [ program => 'my $pid = fork; if (!$pid) { exec $p "sh", "-c", "exit 6" } waitpid $pid, 0; ex()' ],
  [ same    => 'my @a = ("sh", "-c", "exit 4"); system { $p } @a; ex()' ],
  [ same    => 'my @a = ("/bin/sh", "-c", "exit 6"); my $pid = fork; if (!$pid) { exec { $a[0] } @a } waitpid $pid, 0; ex()' ],
  [ same    => 'my $c = "exit"; system $c . " 5"; my $r = ex(); $c = "exit 4"; system $c; ($r, ex())' ],
  [ same    => 'my $c = "exit 4"; (system $c) == 0 or 1; (ex(), system($p, "-c", "exit 2") >> 8)' ],
  [ method  => '(Ob->new->system({ a => 1 }), Ob->new->system({ a => 1 }, 2))' ],
  [ same    => '(new Ob(1)->v, (new Ob)->v, (new Ob - 1)->v)' ],
  [ same    => '(De->new->h, De->new->i)' ],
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
  [ 'takes one statement off a group itself',  qr{schildren if @\w+ == 1 && \$\w+\[0\]->isa\('PPI::Statement'\)}, 1 ],
  [ 'reads the word of a slot',               qr{->_(?:is_print_handle_word|sort_word_role)\(}, 3 ],
  [ 'asks whether a term follows the scalar', qr{->_is_print_term_start\(},  3 ],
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
