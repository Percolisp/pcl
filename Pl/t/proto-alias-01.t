#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# proto-alias-01.t -- task #2860: a `$` PROTOTYPE slot imposes scalar CONTEXT
# on its argument expression and nothing else, so @_ still ALIASES a scalar
# lvalue argument (a scalar variable, an element of a named container, $_[N],
# a scalar assignment) exactly as it does without a prototype.
#
#   sub g ($) { $_[0] .= "!" }   my $t = "a"; g($t);   # perl: a!   PCL was: a
#
# Two independent copies, both SILENT wrongs:
#   1. a prototyped sub had no sub_info record, so its writes_args fact never
#      reached VarAnnotator and the caller's `$t` stayed a RAW slot (a value);
#   2. an element / scalar-assignment argument under a `$` slot was wrapped in
#      p-scalar, which unboxes -- a copy even with every optimisation off.
# Half 2 is Text::Balanced's shape: `sub { extract_variable($_[0], '') }` hands
# its $_[0] to a `(;$$)` sub that takes `\$_[0]` and sets pos() on it; with a
# copy, extract_multiple's field loop never advanced (#2067 / #1512).
#
# Every expected string below was probed on perl 5.40.3 and uses no spelling
# newer than 5.36 (CI's perl is 5.38).
#
# NOT here: `$_[0] =~ /x/g; pos($_[0])` straight on an @_ element records no
# pos with or without a prototype -- task #1567; the rows below take pos
# through `\$_[0]`, the spelling Text::Balanced uses.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 16;

sub transpile {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return scalar `$pl2cl $pl_file 2>/dev/null`;
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = transpile($code);
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ------------------------------------------- 1. half 1: the writes_args fact

is(run_cl(q{sub g  ($)   { $_[0] .= "!" }
sub g2 ($$)  { $_[0] .= "!"; $_[1] .= "?" }
sub go (;$)  { $_[0] .= "o" }
sub h  ($)   { $_[0] = "set" }
my $t = "a"; g($t);
my ($u, $v) = ("a", "b"); g2($u, $v);
my $y = "a"; &g($y);
my $o = "a"; go($o);
my $hh = "a"; h($hh);
print "$t|$u $v|$y|$o|$hh\n";
}), "a!|a! b?|a!|ao|set\n",
   'a write through $_[N] in a ($) / ($$) / (;$) sub and an &-call reaches the caller');

# ------------------------------------------- 2. half 2: no p-scalar copy

is(run_cl(q{sub g ($) { $_[0] .= "!" }
sub outer ($) { g($_[0]) }
my @a = ("q"); g($a[0]);
my %h = (k => "a"); g($h{k});
my $o = "a"; outer($o);
my $z = "a"; g(my $copy = $z);
my $c; g($c = "b");
my $n = "n"; g($n .= "x");
print "$a[0]|$h{k}|$o|$z $copy|$c|$n\n";
}), "q!|a!|a!|a a!|b!|nx!\n",
   'an element, a chain through $_[0], a scalar assignment and an op-assign alias under ($)');

is(run_cl(q{sub ev (;$$) { my $r = \$_[0]; $$r =~ /x/g; pos($$r) }
my $f = sub { ev($_[0], '') };
sub viaplain { ev($_[0], '') }
my $s = "axbx";
pos($s) = undef; my $p1 = $f->($s);      my $c1 = pos($s) // 'undef';
pos($s) = undef; my $p2 = viaplain($s);  my $c2 = pos($s) // 'undef';
pos($s) = undef; my $p3 = ev($s, '');    my $c3 = pos($s) // 'undef';
my %h = (k => "axbx"); my $p4 = ev($h{k}); my $c4 = pos($h{k}) // 'undef';
print "$p1 $c1|$p2 $c2|$p3 $c3|$p4 $c4\n";
}), "2 2|2 2|2 2|2 2\n",
   'the Text::Balanced shape: a closure / named sub hands $_[0] to a (;$$) sub that sets pos via \$_[0]');

# ------------------------------------------- 3. INVERSE rows

is(run_cl(q{sub cnt ($) { $_[0] }
sub w ($) { $_[0] .= "!" }
sub rd ($) { my $v = $_[0]; defined $v ? 1 : 0 }
my @a = (1, 2, 3);
my %h; rd($h{zz});
my $viv_read = exists $h{zz} ? "yes" : "no";
my %g; w($g{zz});
print cnt(@a), "|", cnt(1+2), "|", cnt("lit"), "|$viv_read|",
      (exists $g{zz} ? "yes:$g{zz}" : "no"), "\n";
}), "3|3|lit|no|yes:!\n",
   'INVERSE: f(@a) under ($) passes the COUNT, an expression / a literal pass their value, a read creates no key (the last field, a WRITE vivifying $g{zz}, is the positive half)');

is(run_cl(q{use feature 'signatures'; no warnings;
sub sg ($x, $y) { $x .= "!"; return "$x$y" }
my $v = "a"; my $r = sg($v, "b");
print "$v|$r\n";
}), "a|a!b\n",
   'INVERSE: a signature binds COPIES -- the caller variable is untouched');

my $ro = transpile(q{sub ro ($) { my $v = shift; return uc $v }
my $z = "keep";
print ro($z), "\n";
});
like($ro, qr/\(p-let \(\(\$z :scalar "keep"\)\)/,
   'INVERSE: a prototyped sub that only READS leaves its argument a RAW slot');

my $rw = transpile(q{sub rw ($) { $_[0] = "x" }
my $z = "keep";
rw($z);
});
like($rw, qr/\(p-let \(\(\$z :box \(make-p-box/,
   'a prototyped sub that WRITES @_ boxes the caller variable it is handed');

my $sig = transpile(q{use feature 'signatures'; no warnings;
sub sg ($x) { return $x . "!" }
my $z = "keep";
print sg($z), "\n";
});
like($sig, qr/\(p-let \(\(\$z :scalar "keep"\)\)/,
   'INVERSE: a signature sub (no @_ in its body) leaves its argument RAW');

my $elem = transpile(q{sub ev (;$$) { my $r = \$_[0]; pos($$r) }
sub cl { ev($_[0], '') }
cl("x");
});
unlike($elem, qr/\(p-scalar \(p-aref-argbox/,
   'an element argument under a $ slot is passed as its argbox, not a p-scalar copy');

# The TAP layer's `is` is a `$`-prototyped sub too (perl-tests/t/test.pl declares
# `sub is ($$@)`), so a MISSING element now reaches it as the lazy defelem argbox;
# cl/pcl-test.lisp's test-to-scalar reads such a cell once, as perl's `$` slot
# does.  Before that read, assignwarn.t's `is($w[0], undef, ...)` printed
# got='' (38 rows).  The forward declaration's "redefining" note is stderr.
my $tap = run_cl(q{use Test::More tests => 3;
sub is ($$;$);
my @w; is($w[0], undef, "missing element is undef");
my %h; is($h{zz}, undef, "missing hash element is undef");
ok(!exists $h{zz}, "and it was not created");
});
$tap =~ s/^warning: redefining .*\n//gm;
is($tap, "1..3\nok 1 - missing element is undef\nok 2 - missing hash element is undef\nok 3 - and it was not created\n",
   'a $-prototyped TAP `is` reads a missing element (its defelem argbox) as undef');

# #4323 (s536f): `scalar(E)` of a SCALAR operand is E itself -- perl's scalar()
# only imposes scalar context and returns the operand's SV -- so in a user-sub,
# method or coderef argument slot @_ aliases the variable / the element (its
# lazy argbox: a written missing key is created, a read one is not); a `$`
# slot passes a scalar deref `$$r` as itself too.  Rows 6 are value controls.
# Expected text probed under perl 5.40.3.  FAILS on c8886b61.
is(run_cl(q{sub app { $_[0] .= "Z" } sub pp ($) { $_[0] .= "P" } sub p2 ($$) { $_[1] .= "2" }
my $x = "a"; app(scalar($x)); my %h = (k => "b"); app(scalar($h{k})); my @a = ("c"); app(scalar($a[0])); our $g = "d"; app(scalar($g)); print "1 $x $h{k} $a[0] $g\n";
my %m; app(scalar($m{zz})); my @e; app(scalar($e[3])); sub rd { my $v = $_[0]; 1 } rd(scalar($m{yy}));
print "2 ", (exists $m{zz} ? "[$m{zz}]" : "missing"), " ", scalar(@e), " ", (exists $m{yy} ? "yy" : "no-yy"), "\n";
my $z = "z"; my $r = \$z; app(scalar($$r)); pp($$r); pp(${$r}); my $v = "v"; app(scalar(($v))); print "3 $z $v\n";
my $w = "w"; my $o = bless {}, "O"; sub O::m { $_[1] .= "M" } $o->m(scalar($w)); my $s = "s"; my $cr = \&app; $cr->(scalar($s)); &$cr(scalar $s); print "4 $w $s\n";
my ($p, $q) = ("p", "q"); sub two { $_[0] .= 1; $_[1] .= 2 } two(scalar($p), scalar $q); pp(scalar($p)); p2(1, scalar($q)); print "5 $p $q\n";
my @b = (1, 2); app(scalar(@b)); my $t = "t"; app(scalar($t . "x")); print "6 @b $t\n";
}), "1 aZ bZ cZ dZ\n2 [Z] 4 no-yy\n3 zZPP vZ\n4 wM sZZ\n5 p1P q22\n6 1 2 t\n",
   'scalar(SCALAR) in an argument slot is the scalar itself: @_ aliases it (#4323)');

# #4685 (s536i): `scalar(SCALAR)` in the OTHER aliasing consumers -- a foreach
# list (block and modifier spelling, sole or one of several), a map / grep list
# and every `\` spelling -- is the scalar itself too (a tied one is FETCHed and
# STOREd once).  An element under scalar() in a foreach / map list is the LAZY
# element (a read creates nothing, a write does); `\scalar($k{z})` creates it,
# as `\$k{z}` does.  All three consumers copied.  Expected text probed under
# perl 5.40.3.  FAILS on 0ac58419.
is(run_cl(q{package T; my $f = 0; my $s = 0;
sub TIESCALAR { my $v = "t"; bless \$v } sub FETCH { $f++; ${$_[0]} } sub STORE { $s++; ${$_[0]} = $_[1] }
package main;
my $x = "x"; for (scalar($x)) { $_ .= "F" } my $u = "u"; my $ref = \scalar($u); $$ref .= "R";
my $m = "m"; map { $_ .= "X" } scalar($m); print "1 $x $u $m\n";
my %h = (k => "h"); for (scalar($h{k})) { $_ .= "H" } my @a = ("a"); my $r2 = \scalar($a[0]); $$r2 .= "A";
my $y = "y"; for (scalar($y), $x) { $_ .= "2" } my $z = "z"; $_ .= "M" for scalar($z); print "2 $h{k} @a $y $x $z\n";
my $q = "q"; my $rq = \$q; for (scalar($$rq)) { $_ .= "D" } my $n = "n"; grep { $_ .= "G" } scalar($n), @a;
my @r = \(scalar($x), $y); ${$r[0]} .= "X"; my $w = "w"; my $rw = \scalar(scalar($w)); $$rw .= "W"; print "3 $q $n @a $x $w\n";
tie my $t, 'T'; for (scalar($t)) { $_ .= "!" } print "4 $f $s\n";
my %e; for (scalar($e{zz})) { } for (scalar($e{yy})) { $_ = 5 } my @b; for (scalar($b[3])) { } for (scalar($b[2])) { $_ = 1 }
my %k; my $rk = \scalar($k{z}); map { 1 } scalar($k{m});
print "5 ", (exists $e{zz} ? "E" : "N"), (exists $e{yy} ? "E$e{yy}" : "N"), " ", scalar(@b), " ", (exists $k{z} ? "E" : "N"), (exists $k{m} ? "E" : "N"), "\n";
my @l = (1, 2); my $c = \scalar(@l); for (scalar(@l)) { $_ .= "" } print "6 $$c @l\n";
}), "1 xF uR mX\n2 hH aA y2 xF2 zM\n3 qD nG aAG xF2X wW\n4 1 1\n5 NE5 3 EN\n6 2 1 2\n",
   'scalar(SCALAR) in a foreach list, a map / grep list and under \\ is the scalar itself (#4685)');

# A ternary ARGUMENT whose arms are places is the chosen place (#6973, s553f): an
# element arm is aliased by @_ lazily, as the plain element is -- a read creates
# nothing; a computing arm leaves the argument a plain read.  Perl-probed.
# FAILS on 59b14244 (every write lost).
is(run_cl(q{no warnings; my (@a, %b); my ($p, $q) = (1, 2);
sub set { $_[0] = "set" } sub rd { $_[0] // 'u' } sub sc ($) { $_[0] .= "s" } our @g = (7, 8);
set(1 ? $b{t} : $a[0]); set(0 ? $b{t} : $a[1]); set(0 ? $p : $b{z}); set(1 ? $p : $q); print "1 $b{t} $a[1] $b{z} $p\n";
print "2 ", rd(1 ? $b{no} : $a[9]), exists $b{no} ? 1 : 0, scalar(@a), rd($b{x} ? $b{x} : 'lit'), "\n";
sc(1 ? $g[0] : $g[1]); sc((0 ? $g[0] : 1 ? $g[1] : $p)); main->can('set')->(1 ? $b{c} : 0); print "3 @g $b{c}\n";
set(0 ? $a[0] : rd($b{t})); sub l { scalar @_ } print "4 $b{t} ", l(1 ? @g : $a[0]), l(0 ? $a[0] : ()), "\n";
}), "1 set set set set\n2 u02lit\n3 7s 8s set\n4 set 20\n", 'a ternary of elements as an argument is aliased (#6973)');

# #6982 (s553f): a `\$` slot passes `\ARG` for EVERY scalar place, not only for
# a plain `$x` -- an element, `$$r`, `${"name"}`, `my $f`, a ternary -- and a
# set `\[$@%]` is ONE slot; the prototype taking the reference also gives a
# `my` scalar its box (a raw slot handed over a copy); `::NAME` in a string eval
# finds main's prototype.  Perl-probed.  FAILS on 59b14244 (dies on line 1).
is(run_cl(q{sub inc (\$) { ${$_[0]}++; $_[0] } sub apnd (\$$) { my ($r, $v) = @_; $$r .= $v }
sub t { my @a = (1, 2); my %h = (a => 1); my $x = 5; my $ar = \@a; my $hr = \%h; my $n = 0;
  for my $i (0 .. 1) { inc($a[$i]); inc $n; apnd $h{s}, $i } print "1 @a $n $h{s}\n";
  inc($h{a}); inc($hr->{a}); inc($$hr{a}); inc($ar->[0]); my $r = \$x; inc($$r); inc(${$r}); print "2 $h{a} $a[0] $x\n";
  my @k = map { inc(my $f) } 1 .. 3; print "3 ", join(',', map { $$_ } @k), "\n"; inc($n ? $a[1] : $x); print "4 $a[1]\n";
  my $o = { l => [1, [2]] }; inc($o->{l}[1][0]); inc($o->{new}{er}[1]); print "5 $o->{l}[1][0] $o->{new}{er}[1]\n" }
t(); our $g = 1; inc(${"main::g"}); &inc(\$g); print "6 $g\n";
sub set (\[$@%];$) { my $r = shift; ref($r) eq 'ARRAY' ? push(@$r, 'z') : ref($r) eq 'HASH' ? ($r->{z} = 1) : ($$r = 'z'); ref $r }
my (@l, %m, $z); print "7 ", join(',', set(@l), set(%m), set($z), set($l[1]), set($m{q}, 1)), " @l $z $m{z} $m{q}\n";
package Foo; my @e = (5); print "8 ", eval('::inc($e[0]); $e[0]'), "\n"; ::inc($e[0]); print "9 @e\n";
}), "1 2 3 2 01\n2 4 3 7\n3 1,1,1\n4 4\n5 3 1\n6 3\n7 ARRAY,HASH,SCALAR,SCALAR,SCALAR z z z 1 z\n8 6\n9 7\n",
   'a `\\$` / `\\[$@%]` slot passes a reference to any scalar place (#6982)');

# #6982 (s553f): a call that is the core BUILTIN obeys the builtin, not the
# prototype of a user sub of the same name -- lib/autodie.pm's `read (*\$$;$)`
# hands CORE::read its buffer.
is(run_cl(q{package A;
sub read (*\$$;$) { my $buf = $_[1]; CORE::read($_[0], $$buf, $_[2]) } sub index (\$$) { die } sub lc (\$) { die }
sub push (\@\@) { die } sub join ($\@) { die } sub chomp (\$) { die }
sub t { my ($b, %h) = (''); my $text = "one two three"; open my $fh, '<', \$text or die;
  my $n = CORE::read($fh, $b, 3); print "1 $n [$b]\n"; $n = CORE::read($fh, $h{x}, 4); print "2 $n [$h{x}]\n"; $n = A::read($fh, $h{y}, 2); print "3 $n [$h{y}]\n";
  my $s = "Hello"; my @a = (1); my @b = (2, 3); print "4 ", index($s, "l"), CORE::lc($s), lc("AB"), "\n"; push(@a, @b); print "5 ", join("-", @a), "\n";
  my $e = "x\n"; chomp($e); print "6 [$e]\n";
} t();
}), "1 3 [one]\n2 4 [ two]\n3 2 [ t]\n4 2helloab\n5 1-2-3\n6 [x]\n",
   'a sub named as a builtin does not lend the builtin its prototype (#6982)');

# #7111 and the `$`-slot half of #2876 (s553f): a ternary of plain `my` SCALARS
# of a sub is aliased in a foreach / map / grep list and as a method, code-ref or
# `$`-prototype argument: each arm needs its box.  An AGGREGATE arm under a `$`
# prototype is still its count.  Perl-probed.  FAILS on 59b14244.
is(run_cl(q{sub wr ($) { $_[0] .= "w" } sub cnt ($) { $_[0] } sub me { $_[1] = "M" }
sub t { my ($x, $y, $c) = (1, 2, 1); my @a = (7, 8, 9); my %h = (k => 1);
  s/^/f/ for ($c ? $x : $y); for my $e (!$c ? $x : ($y)) { $e .= "e" } print "1 $x $y\n";
  my @r = map { $_ .= "m" } ($c ? $x : $y); @r = grep { $_ .= "g" } ($c ? $x : $y), $y; print "2 $x $y\n";
  main->me($c ? $x : $y); (sub { $_[0] = "C" })->($c ? $y : $x); print "3 $x $y\n";
  wr($c ? $x : $y); wr(!$c ? $x : $c ? $h{k} : $y); print "4 $x $h{k} ", cnt(!$c ? $h{k} : @a), cnt($c ? @a : $x), "\n";
} t();
}), "1 f1 2e\n2 f1mg 2eg\n3 M C\n4 Mw 1w 33\n",
   'a ternary of plain scalars is aliased wherever a plain scalar is (#7111)');
