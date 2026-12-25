#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# misc-fixes-01.t - Small targeted fixes: auto-increment, splice scalar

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

plan tests => 151;

# Run transpiled code capturing stdout and stderr SEPARATELY (the normal
# run_cl merges them with 2>&1).  Returns ($stdout, $stderr) with SBCL/PCL
# noise lines filtered from both.
sub run_cl_split {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my ($ef, $err_file) = tempfile(SUFFIX => '.err', UNLINK => 1);
    close $ef;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>$err_file`;
    my $err = do { local $/; open(my $f, '<', $err_file) or return ($out, ''); <$f> };
    for my $s ($out, $err) {
        $s =~ s/^;.*\n//gm;
        $s =~ s/^PCL Runtime loaded\n//gm;
        $s =~ s/^\s*\n//gm;
    }
    return ($out, $err);
}

sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = `$pl2cl $pl_file 2>/dev/null`;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_cl {
    my ($name, $code, $expected) = @_;
    my $got = run_cl($code);
    is($got, $expected, $name);
}

# ── auto.t test 32: ++("99a") → numeric 100 ──────────────────────────────
# Perl string increment only applies to strings matching /^[a-zA-Z]*[0-9]*$/
# "99a" (digits then letter) does NOT match → numeric increment → 100

test_cl('++("99a") gives 100 (numeric, not string)',
    'my $foo; my $r = ++($foo = "99a"); print $r, "\n";',
    "100\n");

test_cl('++("99\\0a") gives 100 (NUL breaks string increment)',
    'my $foo; my $r = ++($foo = "99\0a"); print $r, "\n";',
    "100\n");

# Regression: pure-alpha strings still do string increment
test_cl('++("az") stays string: "ba"',
    'my $foo; my $r = ++($foo = "az"); print $r, "\n";',
    "ba\n");

test_cl('++("zz") stays string: "aaa"',
    'my $foo; my $r = ++($foo = "zz"); print $r, "\n";',
    "aaa\n");

test_cl('++("A99") stays string: "B00"',
    'my $foo; my $r = ++($foo = "A99"); print $r, "\n";',
    "B00\n");

test_cl('++("99") numeric: 100',
    'my $foo; my $r = ++($foo = "99"); print $r, "\n";',
    "100\n");

# ── splice.t test 21: splice in scalar context returns last removed element

test_cl('splice scalar: returns last removed element',
    'my @a = qw(red green blue);
     my $foo = splice @a, 1, 2;
     print $foo, "\n";',
    "blue\n");

test_cl('splice scalar: returns single removed element',
    'my @a = qw(a b c d);
     my $x = splice @a, 1, 1;
     print $x, "\n";',
    "b\n");

test_cl('splice scalar: array modified correctly',
    'my @a = qw(red green blue);
     splice @a, 1, 2;
     print join(",", @a), "\n";',
    "red\n");

test_cl('splice list context: returns all removed elements',
    'my @a = qw(red green blue);
     my @r = splice @a, 1, 2;
     print join(",", @r), "\n";',
    "green,blue\n");

test_cl('splice scalar: remove and replace',
    'my @a = (1,2,3,4,5);
     my $r = splice @a, 1, 2, 10, 20;
     print "$r ", join(",", @a), "\n";',
    "3 1,10,20,4,5\n");

test_cl('splice list: returns removed with replacement',
    'my @a = (1,2,3,4,5);
     my @r = splice @a, 1, 2, 10, 20;
     print join(",", @r), " ", join(",", @a), "\n";',
    "2,3 1,10,20,4,5\n");

# ── *_{ARRAY} typeglob slot access ────────────────────────────────────────
# *_{SLOT} accesses the SLOT of the current _ typeglob. Inside a sub,
# *_{ARRAY} returns a reference to @_.

test_cl('*_{ARRAY} returns array ref',
    'sub foo { *_{ARRAY} }
     my $aref = foo(1,2,3);
     print ref($aref), "\n";',
    "ARRAY\n");

test_cl('*_{ARRAY} contains correct arguments',
    'sub foo { *_{ARRAY} }
     my $aref = foo(10,20,30);
     print join(",", @$aref), "\n";',
    "10,20,30\n");

test_cl('*_{HASH} returns hash ref to %_ typeglob slot',
    '
     %_ = (a => 1, b => 2);
     my $href = *_{HASH};
     print ref($href), "\n";',
    "HASH\n");

# ── %{$ref}{"keys"} KV hash slice via block-deref ───────────────────────
# PPI gives Cast(%) + Block({ref}) + Block({"keys"}) for this form.

test_cl('%{$href}{"keys"} kv hash slice via block-deref',
    'my $h = {c=>3, d=>4, e=>5};
     my @a = %{$h}{"c","d","e"};
     print join(":", @a), "\n";',
    "c:3:d:4:e:5\n");

test_cl('%{$href}{key} single-key kv hash slice via block-deref',
    'my $h = {x => 42};
     my @kv = %{$h}{"x"};
     print "$kv[0]:$kv[1]\n";',
    "x:42\n");

# ── low-precedence prefix `not` as an assignment RHS ────────────────────
# 'not' (prec 3) is the loosest prefix op, so as the RHS of '=' it used to be
# grabbed as a bare token by the higher-prec '=' → "unknown node" parse crash,
# notably inside sub bodies ('my $x = not eval {...}' in Try::Tiny).
test_cl('my $x = not 5 inside a sub (not-as-RHS parse fix)',
    'sub f { my $x = not 5; return $x ? "T" : "F"; }
     print f(), "\n";',
    "F\n");

test_cl('my $x = not 0 yields true',
    'my $x = not 0; print $x ? "T\n" : "F\n";',
    "T\n");

# 'not 5' is the empty string (false), not undef
test_cl('$x = not 5 (no my) gives empty-string false',
    'my $y; $y = not 5; print "[", (defined $y ? $y : "U"), "]\n";',
    "[]\n");

# `not` must still bind looser than `==`: not $a == $b  ==  not ($a == $b)
test_cl('not binds looser than == (semantics preserved)',
    'my $a = 3; my $b = 3; my $r = not $a == $b; print $r ? "T\n" : "F\n";',
    "F\n");

# #3850: `not` in the MIDDLE operand of ?: stops at the ternary's `:` (it used
# to swallow `0 : 5` and the statement dropped) -- YAML::PP t/lib Test.pm:66.
# Outputs probed under perl 5.40.3.
test_cl('not in a ternary middle operand (#3850)',
    'my $v = 1; my $x = $v ? not 0 : 5; my $y = 0 ? not 0 : 5;
     my $z = $v ? not $v ? 1 : 0 : 7; my $w = 0 || not $v ? 3 : 4;
     my @r = grep { $v ? not -f "/etc/passwd$_" : 1 } ("", "x");
     print "[$x][$y][$z][$w][", scalar(@r), "]\n";',
    "[1][5][][][1]\n");

# #6999: ... and `not` starts the ELSE arm (it was left between two reduced
# terms and the statement dropped) -- List::MoreUtils::PP `uniq`.  A comma does
# not end its operand, the arm does.  Outputs probed under perl 5.40.3.
test_cl('not at the start of a ternary arm (#6999)',
    'my (%s, $u, $k); my @r = grep { defined $_ ? not $s{$k = $_}++ : not $u++ } (1, 1, undef, 2, undef);
     my $v = 3; my $a = 0 ? 7 : not $v; my $b = 1 ? $v ? not $v : not 5 : not 0;
     my $c = 0 ? 1 : 0 ? 2 : not $v == 4; my @d = (0 ? 1 : not $v, 2);
     my @e = (1 ? not $v, 5 : 6); my %h = (k => 1 ? not !$v : not $v, l => 2);
     print scalar(@r), "[$a][$b][$c][@d][@e][$h{k}]", exists $h{l} ? 1 : 0, "\n";',
    "3[][][1][][][1]0\n");

# #7260: `not(` is a FUNCTION call (toke.c KEY_not: FUNC1 before a paren), so
# what follows the paren is no part of its operand.  Every one of these was
# not(... whole rest ...): silently wrong.  Outputs probed under perl 5.40.3.
test_cl('not(...) is a call: tighter than what follows it (#7260)',
    'for my $v (0, 3) { my $x = not($v) || 5; my $y = not($v) ? "a" : "b"; my $z = not ($v) . "x";
       my $w = $v || not($v) || 9; print "[$x][$y][$z][$w]", (not($v) && $v) ? "T" : "F", "\n"; }',
    "[1][a][1x][1]F\n[5][b][x][3]F\n");
test_cl('not without a paren takes the whole looser rest (#7260, inverse)',
    'my $v = 0; my $x = not $v || 5; my @a = (not $v, 5); my $y = not [$v]->[0] == 1;
     print "[$x][@a][$y]\n";',
    "[][][1]\n");

# #3858: under strict refs an element read through a plain VARIABLE whose
# value is undef (`my $t = shift; $t->{k}`, no argument passed) reads undef --
# perl vivifies the variable and never dies; a written lexical is a RAW slot
# and the :strict raw-undef arm died "Can't use an undefined value as a HASH
# reference".  A string still dies, and so does a sub's undef RESULT.
# Outputs probed under perl 5.40.3.
test_cl('strict element read through an undef variable lives (#3858)',
    'use strict;
     sub g { my ($s, $t) = @_; my $o = $t->{c}; defined $o ? "d" : "u" }
     sub h { my $t = shift; my $o = $t->[2]; my $q = $$t[1]; defined $o ? "d" : "u" }
     sub k { my $t = shift; my $i = { a => "", o => $t->{column} }; exists $i->{o} ? "e" : "n" }
     sub s1 { my $t = shift; my $o = eval { $t->{c} }; $@ ? "died" : "lived" }
     sub u1 { return undef }
     my $r = eval { u1()->{c} };
     print g(1), h(), k(), " ", s1("str"), " ", ($@ ? "died" : "lived"), "\n";',
    "uue died died\n");

# #3853: an aggregate assignment through a reference reads its RHS list
# BEFORE it empties the target -- `%$r = (%$r, k => v)` kept only `k`, and
# `@$r = (@$r, x)` only `x` (SILENT WRONG).  Outputs probed under perl 5.40.3.
test_cl('%$r = (%$r, ...) and @$r = (@$r, ...) keep the old contents (#3853)',
    'my $r = {a=>1}; %$r = (%$r, b=>2);
     my $ar = [1]; my $ad = \$ar; @$$ad = (@$$ad, 2);
     my $y = [1,2,3]; @$y = (@$y[1,2], @$y);
     print join(",", map {"$_=$r->{$_}"} sort keys %$r), " @$ar @$y\n";',
    "a=1,b=2 1 2 2 3 1 2 3\n");

# #3861: `require Class->method(...)` requires the method call's VALUE -- the
# method call was silently dropped and the statement read as `require Class`.
# Outputs probed under perl 5.40.3.
test_cl('require File::Spec->catfile(...) loads the file it names (#3861)',
    'use File::Spec; my $d = "/tmp"; my $n = "pcl-3861-$$.pl";
     open my $w, ">", "$d/$n" or die; print $w "sub o3861 { \$a cmp \$b } 1;\n"; close $w;
     require File::Spec->catfile($d, $n);
     my $p = File::Spec->catfile($d, $n); unlink $p;
     print join("|", sort o3861 qw(b a c)), " ", (exists $INC{$p} ? "inc" : "noinc"), "\n";',
    "a|b|c inc\n");

# #3862: a PARENTHESISED refgen of an element, `\($a[0])` / `\($_[0])` /
# `(\($_[0]))[0]`, is a ref to the element itself -- it pointed at a COPY, and
# the sub's writes-args fact missed the `\( $_[0] )` spelling, so a raw-slot
# caller passed its variable by value.  Outputs probed under perl 5.40.3.
test_cl('\\(ELEM) is a ref to the element, not a copy (#3862)',
    'my @a = (1,2); my $r = \($a[0]); $$r = 9;
     sub f { my $x = \($_[0]); $$x = 7 } my $v = 1; f($v);
     sub h { my $x = ( \( $_[0] ) )[0]; $$x .= "h" } my $w = "w"; h($w);
     print "@a $v $w\n";',
    "9 2 7 wh\n");

# #3855: an s///e replacement is a BLOCK -- a compound statement in it
# (`if (...) { ... } else { ...; "B" }`, Template::Filters' shape) failed the
# whole transpile.  Outputs probed under perl 5.40.3.
test_cl('s///e replacement with an if/else statement compiles (#3855)',
    'my $t = "aXbXc"; my $n = 0;
     $t =~ s{X}{ if ($n) { "A" } else { $n = 5; "B" } }eg;
     my $u = "aXb"; my $pe = -1;
     $u =~ s{X}{ my $s = $-[0]; my $e = $+[0]; if ($s == $e && $s == $pe) { "" } else { $pe = $e; "R" } }eg;
     print "$t $n $u $pe\n";',
    "aBbAc 5 aRb 2\n");

# #3863: the SUBSCRIPT of a single-element access is SCALAR context -- a
# one-element slice as the key (`$f{@$path[0]}++`, Log::Log4perl::Config's
# filter table) keyed on "ARRAY(0x...)" in an lvalue or a list slot, and a
# wantarray-aware key call ran in LIST context.  Outputs probed under perl 5.40.3.
test_cl('an element subscript is scalar context (#3863)',
    'my @a = ("p","q"); my %g = (q => 5, p => 4); my $path = ["F", "x"];
     my %f; $f{@$path[0]}++; my %h; $h{@a[1]} = 1; $h{@a[0]}++;
     my $r = \%h; $r->{@a[1]} .= "x"; my @l = ($g{@a[0]}, $g{@a[1]});
     sub ctx { wantarray ? "L" : "S" } my %c = (S => "s", L => "l");
     print join(",", keys %f), " ", join(",", sort keys %h), " $h{q} @l ", $c{ctx()}, "\n";',
    "F p,q 1x 4 5 s\n");

# #3945 (s530a): `do sub { ... }` / `do(sub { ... })` / `eval sub { ... }` take the EXPR form (do FILE / eval STRING of the code ref): the sub is never called; do BLOCK unchanged.  Outputs probed under perl 5.40.3.
test_cl('do / eval of an anonymous-sub literal is do / eval EXPR, never a call (#3945)',
        <<'PL', <<'OUT');
{
sub foo { 5 }
my $r = do { 1; 2 }; print "1 $r\n";
my @l = do { (1,2,3) }; print "2 @l\n";
my $x = do { foo() }; print "3 $x\n";
my $y = 1 + do { 3 }; print "4 $y\n";
$! = 0; my $z = do sub { 9 }; print "5 ", (defined $z ? $z : "undef"), " ", ($!+0 ? "err" : "ok"), "\n";
$! = 0; my @m = do sub { (1,2) }; print "6 ", scalar(@m), " ", (defined $m[0] ? $m[0] : "undef"), "\n";
$! = 0; my $w = do(sub { 9 }); print "7 ", (defined $w ? $w : "undef"), "\n";
my $called = 0; $! = 0; my $v = do sub { $called++; 1 }; print "8 called=$called\n";
}
{
my @l = ('$::v = 42;');
my $r = do sub { return 0 unless @l; $_ = shift @l; return 1 };
print "1 r=", (defined $r ? $r : "undef"), " v=", ($::v // "undef"), " n=", scalar(@l), "\n";
my $c = 0; my $e = eval sub { $c++; 5 }; print "2 e=", (defined $e ? $e : "undef"), " c=$c at=", ($@ ? "set" : "empty"), "\n";
my $f = do { sub { 6 } }; print "3 ", ref($f), " ", $f->(), "\n";
}
PL
1 2
2 1 2 3
3 5
4 4
5 undef err
6 1 undef
7 undef
8 called=0
1 r=undef v=undef n=1
2 e=undef c=0 at=set
3 CODE 6
OUT

# #3865 (s530a): a bare ARRAY as a hash key is its COUNT -- read, interpolation, store, ->{}, exists, delete, pos, a multi-key exists; outputs probed under perl 5.40.3.
test_cl('a bare array as a hash KEY keys on its count (#3865)',
        <<'PL', <<'OUT');
{
my @a = (1,2); my %h = (2 => "two", 3 => "three", 0 => "zero"); my @b = (5,6,7); my $r = \@a; my $hr = \%h;
print "1 ", $h{@a}, "|", "$h{@a}", "\n";
print "2 ", $b[@a], "|", "$b[@a]", "\n";
print "3 ", $h{@$r}, "|", $hr->{@a}, "|", $hr->{@$r}, "|", "$hr->{@a}", "\n";
print "4 ", $h{@{$r}}, "|", $b[@$r], "|", $b[$#a], "\n";
$h{@a} = "set"; print "5 $h{2}\n";
my @e; print "6 ", $h{@e}, "\n";
push @a, 9; print "7 ", $h{@a}, "|", exists $h{@a} ? "e" : "ne", "|", delete $h{@a}, "|", (exists $h{3} ? "still" : "gone"), "\n";
my %c; $c{@a}++; $c{@a}++; print "8 ", join(",", %c), "\n";
print "9 ", $h{scalar(@a)} // "u", "|", $h{(@a)} // "u", "\n";
}
{
my @a = (1,2); my %h = (2 => "two"); my %m; $m{1,2} = "mk";
print "1 ", (exists $m{1,2} ? "e" : "ne"), " ", delete($m{1,2}) // "u", " ", scalar(keys %m), "\n";
my $r = \%h; print "4 ", (exists $r->{@a} ? "e" : "ne"), "\n";
my %t; tie my %x, 'Tie::StdHash' if 0; my @k = (5,6,7); $t{@k} = 1; print "5 ", join(",", keys %t), "\n";
my %p; pos($p{@a}) = undef; $p{@a} = "abc"; $p{@a} =~ /b/g; print "6 ", pos($p{@a}) // "u", "\n";
my ($x, $y) = (3, 4); my %j; $j{$x, $y} = "xy"; print "7 ", (exists $j{$x, $y} ? "e" : "ne"), "\n";
}
PL
1 two|two
2 7|7
3 two|two|two|two
4 two|7|6
5 set
6 zero
7 three|e|three|gone
8 3,2
9 u|u
1 e mk 0
4 e
5 3
6 2
7 e
OUT

# #5888 (s545c): `@_` (a Magic token, not a Symbol), `@-` and a bare `%k` as a
# hash KEY are their COUNT too -- read, interpolation, exists, ->{}, local, ++,
# a nested element, delete; and an ARRAY part of a multi-key `$h{@b, 9}`
# spreads as join($;, @b, 9) does.  Outputs probed under perl 5.40.3.
# INVERSE: main bd11b41e answered u / "" / ne / ARRAY(0x..) on every row.
test_cl('`$h{@_}`, `$h{%k}`, `$h{@-}` key on the count; `$h{@b, 9}` spreads (#5888)',
        <<'PL', <<'OUT');
our %h = (2 => "two", 3 => "three", "3\x{1c}1" => "3-1", "1\x{1c}2\x{1c}9" => "1-2-9");
sub f1 { $h{@_} // "u" } sub f2 { "$h{@_}" } sub f3 { exists $h{@_} ? "e" : "ne" } sub f4 { $h{@_, 1} // "u" }
sub f5 { my $hr = \%h; $hr->{@_} // "u" } sub f6 { local $h{@_} = "loc"; $h{2} } sub f7 { my %c; $c{@_}++; $c{@_}++; join ",", %c }
print "1 ", f1(1, 2, 3), "|", f2(1, 2), "|", f3(1, 2, 3), f3(1), "|", f4(3), "|", f5(1, 2), "|", f6(1, 2), " $h{2}|", f7(1, 2), "\n";
my %n = (2 => { k => "deep" }); sub n1 { $n{@_}{k} // "u" } my %k = (a => 1, b => 2); my @b = (1, 2);
"ab" =~ /(a)(b)/; print "2 ", n1(1, 2), "|", $h{%k}, "|", $h{@-}, "|", $h{@b, 9}, "|", (defined $h{@b} ? "d" : "nd"), "\n";
sub d1 { my %c = %h; my $v = delete $c{@_}; ($v // "u") . (exists $c{3} ? "/kept" : "/gone") } print "3 ", d1(1, 2, 3), "\n";
PL
1 three|two|ene|3-1|two|loc two|2,2
2 deep|two|three|1-2-9|d
3 three/gone
OUT

# #5889 (s545c): `use diagnostics` loads (lib/diagnostics.pm, a no-op pragma:
# perl's module compiles a ~1,100-arm sub through eval STRING that SBCL
# cannot fit), sets $^W as perl's import does, keeps enable / disable, takes
# a flag; an eval'd die is untouched.  Output probed under perl 5.40.3.
# INVERSE: main bd11b41e died at the `use` ("couldn't find diagnostic data").
test_cl('`use diagnostics` loads and runs (#5889)',
        <<'PL', <<'OUT');
use strict; use diagnostics; use diagnostics -verbose;
BEGIN { print "w=", ($^W ? 1 : 0), "\n" }
print "ran ", (exists $INC{"diagnostics.pm"} ? "inc" : "noinc"), "\n";
my $r = eval { die "inner\n"; 1 }; print "eval: ", ($r ? "ok" : "died $@");
diagnostics::disable(); diagnostics->enable; no diagnostics;
print "end\n";
PL
w=1
ran inc
eval: died inner
end
OUT

# #3866: `warn` with STDERR CLOSED drops the warning, as perl does -- it died
# with the host's "fd-stream ... is closed" text (Log::Log4perl t/004Config.t).
# Output probed under perl 5.40.3.
test_cl('warn after close STDERR is dropped, not a die (#3866)',
    'my $f = "/tmp/pcl-misc-fixes-01-3866.txt";
     open STDERR, ">$f"; print STDERR "x\n"; close STDERR;
     my $ok = eval { warn "after close\n"; 1 }; unlink $f;
     print "ok=", ($ok ? 1 : 0), " err=[", ($@ // ""), "]\n";',
    "ok=1 err=[]\n");

# #3867: Carp passes a REFERENCE exception through -- `croak { foo => "bar" }`
# dies with the hash itself (Log::Log4perl's logcroak / logconfess); the shim
# stringified it.  Output probed under perl 5.40.3.
test_cl('croak / confess with a reference die with the reference (#3867)',
    'use Carp;
     eval { croak { foo => "bar" } }; my $a = ref($@) . ":" . $@->{foo};
     eval { confess [7] }; my $b = ref($@) . ":" . $@->[0];
     sub f { croak(@_) } eval { f("plain") }; my $c = ref($@) ? "ref" : "str";
     print "$a $b $c\n";',
    "HASH:bar ARRAY:7 str\n");

# ── slurpy (@) prototype tail forces LIST context on those args ──────────
# A sub declared (&;@) runs its trailing @-slurped arguments in list context,
# so a context-sensitive call there sees wantarray true. (Found via Try::Tiny:
# catch croaks 'Useless bare catch()' unless wantarray.)
test_cl('arg in a (&;@) slurpy position runs in list context',
    'sub want { wantarray ? "LIST" : "SCALAR" }
     sub mytry (&;@) { my ($blk, @rest) = @_; return $rest[0]; }
     my $r = mytry { 0 } want();
     print "$r\n";',
    "LIST\n");

# Guard: a ($$) prototype does NOT force list context — its args inherit the
# call context (here scalar), matching Test::More is($$;$) keeping unpack scalar.
test_cl('($$) prototype arg is not forced to list context',
    'sub want { wantarray ? "LIST" : "SCALAR" }
     sub two ($$) { return "$_[0]"; }
     my $r = two(want(), 9);
     print "$r\n";',
    "SCALAR\n");

# Guard: a plain scalar assignment still gives scalar context.
test_cl('scalar assignment gives scalar context',
    'sub inner { return wantarray ? "LIST" : "SCALAR"; }
     my $s = inner();
     print "$s\n";',
    "SCALAR\n");

# ── return inside eval { } exits the eval, not the enclosing sub ──────────
# perldoc -f return: "return can also be used to exit an eval block". The
# eval evaluates to the returned value and the sub keeps running.
test_cl('return inside eval { } exits only the eval block',
    'sub f { my $x = eval { return 1; }; return "after x=$x"; }
     print f(), "\n";',
    "after x=1\n");

test_cl('eval { ...; return V } yields V to the assignment',
    'my $v = eval { 2 + 2; return 7; 99 };
     print "v=$v\n";',
    "v=7\n");

# ── &-prototype block argument is an anon sub (accepts @_) ────────────────
# A sub declared (&;@) receives its block as an anonymous sub, which must
# accept call arguments via @_ (Try::Tiny's catch is called with $error).
test_cl('block arg of a (&;@) sub accepts call arguments via @_',
    'sub mytry (&;@) { my ($blk, @rest) = @_; return $blk->("ARG"); }
     my $r = mytry { "got:$_[0]" };
     print "$r\n";',
    "got:ARG\n");

# ── use Carp imports croak/carp/confess; croak dies catchably ────────────
test_cl('use Carp; croak dies with the message (caught by eval)',
    'use Carp;
     eval { croak "boom" };
     print $@ =~ /^boom/ ? "caught\n" : "no\n";',
    "caught\n");

# ── glob-assign into a multi-segment package preserves case ──────────────
# *Foo::Bar::name = sub {...} must install into package Foo::Bar (case
# preserved), matching how codegen emits the qualified call.
test_cl('glob-assign a sub into a multi-segment package, then call it',
    '*Foo::Bar::greet = sub { "hi" };
     print Foo::Bar::greet(), "\n";',
    "hi\n");

# ── use constant value goes through the full number codegen path ─────────
# The "single literal" fast path used to emit the raw token, which mishandles
# octal (0777 -> CL 777) and crashes compile-file on float literals that
# overflow double range (POSIX::LDBL_MAX 1.18e+4932 — unreadable to SBCL).
test_cl('use constant octal literal is parsed as octal',
    'use constant FOO => 0777;
     my $v = FOO;
     print "$v\n";',
    "511\n");

test_cl('use constant overflowing float literal becomes Inf (not a crash)',
    'use constant BIG => 1.1897314953572317e+4932;
     my $v = BIG;
     print "$v\n";',
    "Inf\n");

# ── import list qw// with non-bracket delimiter ──────────────────────────
# The qw// handler only stripped bracket delimiters ([{< — qw/.../ passed
# through as the literal token "qw/sum/" so nothing imported.
test_cl('use Module qw/.../ (slash delimiter) imports correctly',
    'use List::Util qw/sum/;
     print sum(1..5), "\n";',
    "15\n");

# ── import a %hash variable into a non-main package ──────────────────────
# `use Config qw/%Config/` in package Foo used shadowing-import, which
# orphaned the already-compiled package-local %Config symbol (#:%CONFIG
# unbound). Now the local symbol shares the source value.
test_cl('use Config qw/%Config/ in a non-main package binds %Config',
    'package Foo;
     use Config qw/%Config/;
     sub kind { return ref(\\%Config); }
     package main;
     print Foo::kind(), "\n";',
    "HASH\n");

# ── mro: require mro, get_linear_isa in the class's own order (s555w) ─────
# require mro in expression context used to misparse to (p-require (pl-mro))
# and crash.  The diamond row expected the C3 order until s555w: perl's default
# is depth-first (probed 5.40.3), C3 when asked for.
test_cl('require mro in expression context loads (no crash)',
    'my $ok = (1 && require mro) ? "yes" : "no";
     print "$ok\n";',
    "yes\n");

test_cl('mro::get_linear_isa of a diamond: depth-first, C3 when asked, and after set_mro',
    'package A; our @ISA=();
     package B; our @ISA=("A");
     package C; our @ISA=("A");
     package D; our @ISA=("B","C");
     package main;
     require mro;
     print "@{mro::get_linear_isa(q(D))}\n@{mro::get_linear_isa(q(D), q(c3))}\n";
     mro::set_mro(q(D), q(c3)); print mro::get_mro(q(D)), " @{mro::get_linear_isa(q(D))}\n";',
    "D B A C\nD B C A\nc3 D B C A\n");

test_cl('\\&mro::get_linear_isa is a usable coderef',
    'package P; our @ISA=();
     package Q; our @ISA=("P");
     package main;
     require mro;
     my $code = \\&mro::get_linear_isa;
     print "@{$code->(q(Q))}\n";',
    "Q P\n");

# ── package-qualified hash/array ELEMENT ops ─────────────────────────────
# $Pkg::H{k}/$Pkg::A[i]: the qualified symbol contains "::%"/"::@" which the
# assignment dispatch and the exists/defined/delete sigil-rewrites used to
# mishandle (whole-hash p-hash-= on an element; wrong $-sigil container).
test_cl('qualified hash element: assign/read/exists/defined/delete',
    '$Pk::Q::H{k} = 7;
     my @o;
     push @o, $Pk::Q::H{k};
     push @o, (exists $Pk::Q::H{k} ? 1 : 0);
     push @o, (defined $Pk::Q::H{k} ? 1 : 0);
     push @o, delete $Pk::Q::H{k};
     push @o, (exists $Pk::Q::H{k} ? 1 : 0);
     print "@o\n";',
    "7 1 1 7 0\n");

test_cl('qualified array element: assign/read/exists/delete',
    '$Pk::Q::A[2] = "v";
     my @o;
     push @o, $Pk::Q::A[2];
     push @o, (exists $Pk::Q::A[2] ? 1 : 0);
     push @o, delete $Pk::Q::A[2];
     print "@o\n";',
    "v 1 v\n");

# ── package-qualified hash/array SLICES ──────────────────────────────────
# @Pkg::H{...} -> %Pkg::H and %Pkg::A[...] -> @Pkg::A sigil rewrites must
# handle the "::"-qualified position, not just a leading sigil.
test_cl('qualified hash slice and array slice read',
    '%Pk::Q::H = (a=>1, b=>2, c=>3);
     @Pk::Q::A = (10, 20, 30);
     my @hs = @Pk::Q::H{qw(a c)};
     my @as = @Pk::Q::A[0, 2];
     print "@hs | @as\n";',
    "1 3 | 10 30\n");

test_cl('qualified delete hash slice',
    '%Pk::Q::H = (a=>1, b=>2, c=>3);
     my @d = delete @Pk::Q::H{qw(a b)};
     print "@d | ", join(",", sort keys %Pk::Q::H), "\n";',
    "1 2 | c\n");

# ── CPAN survey bugs (Data::Dump) ─────────────────────────────────────────
# do { } inside an elsif condition used to emit its defun BETWEEN the p-if
# branches, producing a malformed p-if (too many args).  Now inline.
test_cl('do {} block in elsif condition',
    'my $x = 5; my $rval = \$x; my $out;
     if (!defined $$rval)            { $out = "undef"; }
     elsif (do { $$rval + 0 eq $$rval }) { $out = $$rval; }
     else                            { $out = "other"; }
     print "$out\n";',
    "5\n");

# Bare %hash in boolean context: true iff non-empty (was always true).
test_cl('empty %hash is false in boolean context',
    'my %h; print((%h ? "T" : "F"), "\n"); %h=(a=>1); print((%h ? "T":"F"),"\n");',
    "F\nT\n");

# A reference held in a scalar is ALWAYS true, even for an empty referent.
test_cl('empty array/hash refs are true',
    'my $ar = []; my $hr = {}; my @a; my $ar2 = \@a;
     print(($ar ? "T":"F"), ($hr ? "T":"F"), ($ar2 ? "T":"F"), "\n");',
    "TTT\n");

# Deref of an aggregate in boolean context still tests element count.
test_cl('empty deref is false in boolean context',
    'my @a; my $ar = \@a; print((@$ar ? "T" : "F"), "\n");',
    "F\n");

# Bare &foo (no parens) re-uses the caller's @_ (was passing empty list).
test_cl('&foo (no parens) passes current @_',
    'sub inner { return "GOT:$_[0]"; }
     sub outer { my $x = &inner; return $x; }
     print outer("hi"), "\n";',
    "GOT:hi\n");

# local $_ = &quote pattern from Data::Dump str()/quote().
test_cl('&sub via local $_ assignment threads @_',
    'sub q1 { local($_) = $_[0]; return qq("$_"); }
     sub s1 { local $_ = &q1; return $_; }
     print s1("hi"), "\n";',
    "\"hi\"\n");

# Data::Dump end-to-end: string values must survive the str/quote chain.
# The SUBJECT is the real CPAN module, transpiled from @INC -- a fixture, not
# a PCL dependency; the row SKIPS (never silently passes) where it is not
# installed (a stock perl has only PPI and Moo).
SKIP: {
    skip "Data::Dump not installed (the CPAN module is this row's fixture)", 1
        if !eval { require Data::Dump; 1 };
    test_cl('Data::Dump dumps strings and nested structures',
        'use Data::Dump qw(dump);
         print dump({x=>[1,2], y=>"hi"}), "\n";',
        "{ x => [1, 2], y => \"hi\" }\n");
}

# ── do {} loop-control transparency (Perl semantics) ─────────────────────
# do{} is not a loop; an unlabeled last/next/redo inside it must escape to
# the ENCLOSING loop (do{} body is wrapped in progn, not block nil).
test_cl('last inside do{} breaks the enclosing loop',
    'my @o; for my $i (1..5) { push @o, $i; do { last if $i == 3; }; }
     print "@o\n";',
    "1 2 3\n");

test_cl('next inside do{} continues the enclosing loop',
    'my @o; for my $i (1..5) { do { next if $i == 2; }; push @o, $i; }
     print "@o\n";',
    "1 3 4 5\n");

# return inside do{} exits the enclosing sub (not just the do block).
test_cl('return inside do{} exits the enclosing sub',
    'sub f { my $x = do { return "from-do"; 99 }; return "after:$x"; }
     print f(), "\n";',
    "from-do\n");

# A use-constant value tolerates being called with args (every Perl sub
# accepts @_); a bare &CONST re-uses the caller @_ and must not arity-error.
test_cl('&CONSTANT (no parens) does not arity-error',
    'use constant { K => 7 };
     print "direct:", &K, " eval:", eval("&K"), "\n";',
    "direct:7 eval:7\n");

# ── $obj->$coderef and method-arg flattening ─────────────────────────────
# $obj->$coderef(@args) invokes the coderef directly as $coderef->($obj,@args),
# bypassing method-name lookup (Safe::Isa $_isa/$_can idiom, dispatch tables).
test_cl('method call via coderef invokes it with invocant first',
    'package Foo; sub new { bless {}, shift }
     sub greet { my ($self, $n) = @_; "hi $n from " . ref($self) }
     package main;
     my $o = Foo->new; my $m = \&Foo::greet;
     print $o->$m("bob"), "\n";',
    "hi bob from Foo\n");

# $obj->$name(...) where $name is a string still dispatches by method name.
test_cl('method call via string name dispatches by name',
    'package Foo; sub new { bless {}, shift } sub hi { "HI:$_[1]" }
     package main;
     my $o = Foo->new; my $n = "hi";
     print $o->$n("x"), "\n";',
    "HI:x\n");

# s500a (found behind #2533): the method name in `$_` -- a PPI::Token::Magic,
# which the dynamic-method test compared by ref-eq with Symbol -- called a
# method literally named "$_" (core Archive::Tar: `map { $entry->$_() } qw[...]`).
test_cl('method call via $_ (map / for / no-parens) dispatches by name',
    'package Foo; sub new { bless {}, shift } sub a { "A" } sub b { "B" . ($_[1] // "") }
     package main;
     my $o = Foo->new;
     print join(",", map { $o->$_() } qw(a b)), " ", join(",", map { $o->$_ } qw(a b)), "\n";
     for (qw(b)) { print $o->$_(1), "\n" }',
    "A,B A,B\nB1\n");

# Method arguments flatten like any Perl call: $o->isa(@a) spreads @a.
test_cl('method arguments flatten (array arg spread)',
    'my $o = bless {}, "Foo"; my @a = ("Foo");
     print(($o->isa(@a) ? "Y" : "N"), "\n");',
    "Y\n");

test_cl('user method receives flattened array arguments',
    'package C; sub new { bless {}, shift }
     sub take { my ($s, @rest) = @_; join(",", @rest) }
     package main;
     my $o = C->new; my @a = (1,2,3);
     print $o->take(@a, 4), "\n";',
    "1,2,3,4\n");

# --- caller() reports the original-case package of the calling frame ---
# (was always "main"; broke modules like Class::Method::Modifiers / Exporter
# that capture scalar(caller) at import time to find the target package).
test_cl('caller() returns the calling frame package, not always main',
    'package Foo; sub who { return scalar caller } package main;
     print Foo::who(), "\n";',
    "main\n");

test_cl('caller() preserves single-segment package case',
    'package Foo; sub who { scalar caller } package Foo::Bar; sub call_who { Foo::who() }
     package main;
     print Foo::Bar::call_who(), "\n";',
    "Foo::Bar\n");

# --- method dispatch on a scalar holding a class-name string ---
# (a *boxed* string invocant used to dispatch against "main" instead of the
# class the string names; only a literal "Foo"->m worked).
test_cl('method call via class-name string in a scalar dispatches to that class',
    'package Foo; sub greet { "hi from Foo" } package main;
     my $cls = "Foo"; print $cls->greet(), "\n";',
    "hi from Foo\n");

test_cl('can() via class-name in a scalar finds the sub',
    'package Foo; sub greet { "x" } package main;
     my $cls = "Foo"; print((defined($cls->can("greet")) ? "Y" : "N"), "\n");',
    "Y\n");

# --- compound conditional-assignment on hash/array element places ---
# (||=, &&=, //= used to box-set the *read* result, which is undef for an
# absent key, so nothing was stored; nested places were not autovivified).
test_cl('||= autovivifies and stores into an absent hash element',
    'my %h; $h{a} ||= 5; print "$h{a}\n";',
    "5\n");

test_cl('||= on a nested hash element autovivifies the intermediate',
    'my %h; my $into = "Foo"; my $name = "greet";
     my $c = $h{$into}{$name} ||= { around => [] };
     push @{ $c->{around} }, "x";
     print ref($c), ":", scalar(@{$h{$into}{$name}{around}}), "\n";',
    "HASH:1\n");

test_cl('//= stores into an absent hash element when undef',
    'my %h; $h{k} //= 7; $h{k} //= 99; print "$h{k}\n";',
    "7\n");

test_cl('&&= updates an existing element only when true',
    'my %h = (a => 1, b => 0); $h{a} &&= 10; $h{b} &&= 20;
     print "$h{a},$h{b}\n";',
    "10,0\n");

test_cl('||= on an absent array element stores the value',
    'my @a; $a[2] ||= "z"; print "$a[2]\n";',
    "z\n");

# --- can()/isa() honour runtime @ISA without crashing on an unfinalized class ---
# (p-can read the CLOS class-precedence-list directly; a class whose @ISA was set
#  at runtime was never finalized -> UNBOUND-SLOT %CLASS-PRECEDENCE-LIST crash.
#  Now both walk @ISA, like the method-call path already does.)
test_cl('can() finds an inherited method via runtime @ISA',
    'package Foo; sub greet { "hi" } package Bar; our @ISA = ("Foo");
     package main; print((Bar->can("greet") ? "Y" : "N"), "\n");',
    "Y\n");

test_cl('isa() honours runtime @ISA',
    'package Foo; sub new { bless {}, shift } package Bar; our @ISA = ("Foo");
     package main; my $o = Bar->new;
     print(($o->isa("Foo") ? "Y" : "N"), ($o->isa("Nope") ? "Y" : "N"), "\n");',
    "YN\n");

test_cl('can()/isa() walk a diamond @ISA hierarchy',
    'package A; sub new { bless {}, shift } sub am { "A::am" }
     package B; our @ISA=("A"); package C; our @ISA=("A"); sub cm { "c" }
     package D; our @ISA=("B","C");
     package main; my $o = D->new;
     print(($o->isa("A")?"Y":"N"), ($o->can("cm")?"Y":"N"),
           ($o->can("nope")?"Y":"N"), " ", $o->am(), "\n");',
    "YYN A::am\n");

# --- bareword constant as an ARRAY subscript is evaluated, not autoquoted ---
# (Perl autoquotes only HASH {bareword}; [bareword] is a numeric expression, so a
#  use-constant index like $self->[P_FOO] must call the constant. Was quoted to
#  "P_FOO" -> non-integer index crash. JSON::PP's array-backed objects need this.)
test_cl('use-constant as array index is evaluated',
    'use constant P_FOO => 7; my @a; $a[P_FOO] = "hi"; print "$a[P_FOO]\n";',
    "hi\n");

test_cl('use-constant as arrayref index is evaluated',
    'use constant P_FOO => 7; my $r = []; $r->[P_FOO] = "yo"; print "$r->[P_FOO]\n";',
    "yo\n");

# Forward reference: the constant is used (in a sub) BEFORE its `use constant`.
# The two-pass parse_file collects the prototype in pass 1, so the subscript in
# pass 2 still knows P_FOO is a constant (not an autoquoted string).
test_cl('forward-referenced constant array index resolves (two-pass)',
    'sub set { my @a; $a[P_FOO] = "hi"; return $a[P_FOO]; }
     use constant P_FOO => 3;
     print set(), "\n";',
    "hi\n");

# An UNKNOWN bareword array index is the string "bar" (no strict subs) -> index 0,
# so the element is defined; it must NOT be evaluated as an undefined sub call.
test_cl('unknown bareword array index is a string (not an undefined sub call)',
    'my @a = (10,20,30); my $x = $a[bar]; print defined($x) ? "ok" : "undef", "\n";',
    "ok\n");

# Hash subscripts still autoquote a bareword (must NOT be treated as a sub call).
test_cl('hash bareword subscript still autoquotes (constant name not called)',
    'use constant FOO => "xyz"; my %h = (FOO => 1); my $r = { FOO => 9 };
     print "$h{FOO},$r->{FOO}\n";',
    "1,9\n");

# overload::import / overload::unimport install/remove for the caller package
# (JSON::PP::Boolean drives these directly).
test_cl('overload::import installs stringify for the caller package',
    'package MyB; use overload ();
     overload::import("overload", q("") => sub { ${$_[0]} ? "T" : "F" });
     sub new { my $v = $_[1]; bless \$v, $_[0] }
     package main; my $t = MyB->new(1); print "$t\n";',
    "T\n");

# --- per-iteration closure capture in map/grep/sort blocks ---
# A `my` declared in the block and captured by a nested anon sub must be a fresh
# lexical per element (the block is a lambda called once per element), not one
# shared file-level global. Was "ccc"; Perl is "abc".
test_cl('map { my $x=$_; sub {$x} } captures per-iteration',
    'my @s = map { my $x = $_; sub { $x } } qw(a b c);
     print $s[0]->(), $s[1]->(), $s[2]->(), "\n";',
    "abc\n");

# The captured var used only via string interpolation must also be detected
# (it is not a PPI::Token::Symbol; it lives inside the quote token).
test_cl('map closure captures a var used only in string interpolation',
    'my @s = map { my $x = $_; sub { "v=$x" } } qw(a b);
     print $s[0]->(), $s[1]->(), "\n";',
    "v=av=b\n");

test_cl('map closure captures multiple per-iteration vars',
    'my @s = map { my $k=$_; my $v=$_*10; sub { "$k:$v" } } (1,2);
     print $s[0]->(), " ", $s[1]->(), "\n";',
    "1:10 2:20\n");

# A plain map block (no closure) is unaffected, and sort still sees $a/$b.
test_cl('plain map/sort blocks unaffected by closure-capture handling',
    'my @a = map { $_ + 1 } (1,2,3);
     my @b = sort { $b <=> $a } (3,1,2);
     print join(",", @a), " ", join(",", @b), "\n";',
    "2,3,4 3,2,1\n");

# --- builtin:: namespace (core pragma, Perl 5.36+) ---
# Always available without `use` (a generated builtin::NAME(...) call must
# resolve). PCL provides the flag-free functions faithfully.
test_cl('builtin::true/false/ceil/floor/trim',
    'no warnings;
     printf "%s %s %d %d [%s]\n",
       (builtin::true() ? "T":"F"), (builtin::false() ? "T":"F"),
       builtin::ceil(2.1), builtin::floor(2.9), builtin::trim("  hi  ");',
    "T F 3 2 [hi]\n");

test_cl('builtin::blessed/reftype on a blessed ref vs a plain string',
    'no warnings; my $o = bless {}, "Foo";
     print builtin::blessed($o)//"u", " ", builtin::reftype($o)//"u", " ",
           builtin::blessed("x")//"u", "\n";',
    "Foo HASH u\n");

# created_as_number/created_as_string use the box value type as a proxy for the
# SV IOK/NOK/POK flags PCL cannot see.
test_cl('builtin::created_as_number/created_as_string proxy via value type',
    'no warnings;
     print((builtin::created_as_number(42) ? "N":"-"),
           (builtin::created_as_string("hi") ? "S":"-"),
           (builtin::created_as_number("hi") ? "N":"-"), "\n");',
    "NS-\n");

# --- ${ EXPR } block dereference in string interpolation (Sub::Quote) ---
# ${$ref} derefs as a scalar; ${\ EXPR} is the "interpolate an expression"
# idiom; ${N} is the numbered capture var $N. Were emitting SCALAR(0x..)/
# REF(0x..)/literal N respectively.
test_cl('${$ref} scalar-deref in interpolation',
    'my $r = \"hello"; print "v=${$r}\n";',
    "v=hello\n");

test_cl('${\ EXPR} expression-interpolation idiom',
    'my @a = (10,20); print "j=${\ join(q{,},@a)} s=${\ (1+2)}\n";',
    "j=10,20 s=3\n");

test_cl('${N} numbered capture var in interpolation',
    'my $s = "abc"; $s =~ /(b)(c)/; print "c=${1}${2}\n";',
    "c=bc\n");

# --- print STDERR routes to *error-output*, not stdout ---
# Generated code runs in a user package whose STDERR symbol is NOT the :pcl
# STDERR registered in *p-filehandles* (an `eq` miss).  p-get-filehandle-stream
# now falls back to a by-name lookup so `print STDERR ...` reaches *error-output*
# rather than silently going to stdout (which broke Carp/warn diagnostics for
# CPAN modules).  Without reopening STDERR, the only observable difference is
# which stream the bytes land on — so capture them separately.
{
    my ($out, $err) = run_cl_split(
        'print STDOUT "OUTMARK"; print STDERR "ERRMARK";');
    like($out, qr/OUTMARK/, 'print STDOUT reaches stdout');
    like($err, qr/ERRMARK/,
        'print STDERR reaches stderr (foreign-package STDERR symbol)');
}

# --- our $var inside a sub in a multi-segment package ---
# `_process_our_declaration` emitted the inner defvar with a raw package prefix
# (Foo::Bar::$thing), which the CL reader rejects as too many colons.  Must
# pipe-quote multi-segment names (|Foo::Bar|::$thing).  Hit via Moo::sification.
test_cl('our $var inside a sub in a multi-segment package',
    'package Foo::Bar; sub setit { our $thing = 42; return $thing; }'
    . ' package main; print Foo::Bar::setit(), "\n";',
    "42\n");

# --- glob-ref install/inspect: *{\*glob} = code and *{\*glob}{CODE} ---
# Moo's _install_coderef does _getglob = \*{$name}, then `if (*{$glob}{CODE})`
# and `*{$glob} = $code`.  p-glob-assign-dynamic / p-dynamic-typeglob
# stringified the glob ref (→ GLOB(0x..)) instead of recognizing the
# p-typeglob it wraps, so the install was lost and the slot read returned
# nothing.  Also *{EXPR}{SLOT} (dynamic glob-slot) used to be a parse error.
test_cl('*{$globref} = sub installs a callable sub',
    'no strict "refs"; my $gr = \*{"main::zap"};'
    . ' *{$gr} = sub { return "zapped" }; print zap(), "\n";',
    "zapped\n");

test_cl('*{$globref}{CODE} reflects an installed sub',
    'no strict "refs"; *{"main::has_code"} = sub { 1 };'
    . ' my $gr = \*{"main::has_code"};'
    . ' print( (*{$gr}{CODE} ? "yes" : "no"), "\n");',
    "yes\n");

test_cl('*{$globref}{CODE} is false for an empty glob',
    'no strict "refs"; my $gr = \*{"main::no_code"};'
    . ' print( (*{$gr}{CODE} ? "yes" : "no"), "\n");',
    "no\n");

# --- scalar ref placed directly in a %hash = (...) literal/copy ---
# `%h = (k => \$x)` and `%c = %$href` lost the scalar-ref-ness: %p-make-hash-entry
# unboxed the ref one level and p-gethash then stripped it to a plain scalar, so
# ref()='' and ${$h{k}} read empty. Sub::Quote builds captures as {'$x'=>\$v} and
# copies them via `my %captures = %$captures`, so this blocked Sub::Quote entirely.
test_cl('scalar ref as direct value in %h = (k => \\$x) literal',
    'my $v = "AAA"; my %h = (k => \$v);'
    . ' print ref($h{k}), ":", ${$h{k}}, "\n";',
    "SCALAR:AAA\n");

test_cl('scalar ref survives %copy = %$href',
    'my $v = "BBB"; my $href = { s => \$v }; my %c = %$href;'
    . ' print ref($c{s}), ":", ${$c{s}}, "\n";',
    "SCALAR:BBB\n");

# writing through the copied ref reaches the original scalar
test_cl('writeback through a hash-copied scalar ref reaches the original',
    'my $v = "old"; my %h = (r => \$v); ${$h{r}} = "new"; print $v, "\n";',
    "new\n");

# --- return of a scalar ref must not strip it ---
# p-return-value preserved hash/array/code refs (inner is hash/vector/function)
# but a scalar ref's inner is a p-box, so `return \$x` (and `return $_[0]` when
# $_[0] is a directly-passed \$x) unboxed it to a plain scalar. Keyed the fix on
# the is-ref flag. Needed by Sub::Quote's unquote_sub.
test_cl('return \\$x preserves the scalar ref',
    'my $x = "V"; sub r { return \$x } my $s = r();'
    . ' print ref($s), ":", ${$s}, "\n";',
    "SCALAR:V\n");

test_cl('return $_[0] preserves a directly-passed scalar ref',
    'my $x = "V"; sub a { return $_[0] } my $s = a(\$x);'
    . ' print ref($s), ":", ${$s}, "\n";',
    "SCALAR:V\n");

# --- top-level my ($x) = LIST is a LIST assignment (first element) ---
# my ($x) is parenthesized → list context → $x gets the FIRST element. The
# top-level my handler dropped the parens and emitted a scalar box-set, so
# my ($x)=(a,b) gave the last element and my ($x)=@a gave the element count.
test_cl('my ($x) = (a, b) takes the first element',
    'my ($x) = ("A", "B"); print $x, "\n";',
    "A\n");

test_cl('my ($x) = @array takes the first element (not the count)',
    'my @a = ("P","Q","R"); my ($x) = @a; print $x, "\n";',
    "P\n");

# --- dereference slices (prefix and postfix) ---
# @$ar[i,j] (array-ref slice, square brackets) wrongly routed to p-hslice (hash
# slice) → p-gethash on a vector → crash; the bracket type must pick the slice
# kind. And the postfix forms $ref->@[...], ->@{...}, ->%{...}, ->%[...] were
# parse errors. keys/values $ref->%* parsed as (keys $ref)->%*.
test_cl('prefix array-ref slice @$ar[0,2]',
    'my $ar=[10,20,30]; my @s=@$ar[0,2]; print "@s\n";',
    "10 30\n");

test_cl('postfix array-ref slice $ar->@[0,2]',
    'my $ar=[10,20,30]; my @s=$ar->@[0,2]; print "@s\n";',
    "10 30\n");

test_cl('postfix hash-ref slice $hr->@{...}',
    'my $hr={a=>1,b=>2,c=>3}; my @s=$hr->@{qw(a c)}; print "@s\n";',
    "1 3\n");

test_cl('postfix kv hash-ref slice $hr->%{...}',
    'my $hr={a=>1,c=>3}; my @s=$hr->%{qw(a c)}; print "@s\n";',
    "a 1 c 3\n");

test_cl('keys on a postfix hash deref: keys $hr->%*',
    'my $hr={a=>1,b=>2,c=>3}; print join(",",sort keys $hr->%*), "\n";',
    "a,b,c\n");

# nested exists on a missing intermediate must not crash (returns false)
test_cl('exists $h{a}{b} on empty hash does not crash',
    'my %h; print((exists $h{a}{b}) ? "T":"F", "\n");',
    "F\n");

# --- scalar-argument named-unary ops impose SCALAR context on their arg ---
# In list context (e.g. a print arg), ucfirst/lc/length/... must still run their
# argument in scalar context, so a context-sensitive callee like reverse reverses
# the STRING, not the list. Was inheriting the caller's list context -> ARRAY(0x..).
test_cl('ucfirst(reverse $s) in list context reverses the string',
    'my $s="abc"; print "x", ucfirst(reverse($s)), "y", "\n";',
    "xCbay\n");

test_cl('length(reverse $s) counts characters in list context',
    'my $s="abcd"; print "n=", length(reverse($s)), "\n";',
    "n=4\n");

# --- package ($our) vars as indices in a nested subscript chain ---
# $a[$i]{$k} : the $->@ / $->% container-sigil rewrite (ExprToCL gen_array/hash
# _access) used an unanchored s/(^|::)\$/.../ that hit the inner package-qualified
# INDEX var (Sig::$i) too, corrupting $a[$i]{...} into (p-aref @a Sig::%i ...).
# Lexical (my) indices escaped (no '::' before the '$'); only package vars hit it.
test_cl('our var as array index before a hash subscript keeps its $ sigil',
    'package Sig; our $i=1; our $k="x"; my @a=(undef, {x=>42});'
    . ' print "A=", $a[$i]{$k}, "\n";',
    "A=42\n");

# --- our (LIST) = (...) inside a { package X; ... } BLOCK ---
# The whole block is ONE top-level CL form, so the inline (in-package :X) does NOT
# change how the reader interns names within it: bare $x in the declaration/
# assignment became MAIN::$x while references read X::$x -> the assignment never
# reached the referenced box (read as undef). Now the our targets are qualified.
test_cl('our (LIST)=(...) assignment reaches references inside a package block',
    '{ package Blk; our ($x,$y)=(3,4); print "B=", $x+$y, "\n"; }',
    "B=7\n");

test_cl('our indices drive a nested subscript chain inside a package block',
    '{ package Mlt; our ($i,$k)=(1,"x"); my @a=(undef, {x=>9});'
    . ' print "M=", $a[$i]{$k}, "\n"; }',
    "M=9\n");

# --- autovivification: $a[N]{k}=v on an empty array ---
# p-setf had no dispatch arm for (p-gethash (p-aref ...) key), so $a[N]{k}=v fell
# through to (setf (p-gethash :UNDEF ...) v) (p-aref on an empty array = :UNDEF)
# and crashed. Added the arm -> p-autoviv-set (expand-autoviv already vivifies a
# p-aref slot to a hash). Separately, the p-autoviv-*-aref helpers + p-array-set
# did raw (truncate idx), which type-errored on a BOXED index ($i): now they
# (truncate (to-number idx)). The latter also fixed pre-existing $a[$i][$j]=v.
test_cl('autoviv $a[N]{k}=v on empty array (literal index/key)',
    'my @a; $a[1]{"x"}=42; print "A=", $a[1]{"x"}, ":", scalar(@a), "\n";',
    "A=42:2\n");

test_cl('autoviv $a[$i]{$k}=v with boxed index and key',
    'my $i=1; my $k="x"; my @a; $a[$i]{$k}=42; print "A=", $a[$i]{$k}, "\n";',
    "A=42\n");

test_cl('autoviv $a[$i][$j]=v with boxed indices (array-in-array)',
    'my $i=0; my $j=2; my @a; $a[$i][$j]=7; print "A=", $a[$i][$j], "\n";',
    "A=7\n");

# --- symbolic code-ref existence: defined/exists &{"Pkg::sub"} ---
# p-coderef-defined-p/-exists-p only handled a real function object; a symbolic
# NAME string (the no-strict-refs form Class::Inspector / Sub::Override use) fell
# through to false. Now they resolve the name via %p-resolve-sub-symbol. A
# forward-declared sub installs an fboundp :stub, so "defined" must check status
# :defined, not mere fboundp.
test_cl('defined &{"Pkg::sub"} (symbolic): defined vs forward-decl vs missing',
    'sub foo { 1 } sub fwd;'
    . ' print join("", map { defined(&{"main::$_"}) ? "y":"n" } qw(foo fwd none)), "\n";',
    "ynn\n");

test_cl('exists &{"Pkg::sub"} (symbolic): present vs missing',
    'sub foo { 1 }'
    . ' my $a = exists &{"main::foo"} ? "y":"n";'
    . ' my $b = exists &{"main::none"} ? "y":"n";'
    . ' print "$a$b\n";',
    "yn\n");

# --- symbolic stash deref: keys %{"Pkg::"} returns the package's sub names ---
# %{"Pkg::"} (a string ending in ::) now routes through p-cast-% to p-stash; was
# left as a bare string -> keys yielded nothing.
test_cl('keys %{"Pkg::"} lists the package subs (symbolic stash)',
    'package P; sub aa {1} sub bb {2} package main;'
    . ' print join(",", sort keys %{"P::"}), "\n";',
    "aa,bb\n");

# --- multi-segment symbolic ref: @{"Foo::Bar::ISA"} ---
# %p-symref-array/-box upcased the package (FOO::BAR) instead of preserving case
# for a multi-seg package (|Foo::Bar|), so it made a fresh empty package and the
# deref came back empty. Now via perl-pkg-to-cl-pkg-name.
test_cl('multi-segment symbolic array deref @{"Foo::Bar::ISA"}',
    'package Foo::Bar; our @ISA=("Base"); package main;'
    . ' print "[", join(",", @{"Foo::Bar::ISA"}), "]\n";',
    "[Base]\n");

# --- dynamic typeglob CODE-slot read without parens (Sub::Override) ---
# `defined *{$g}{CODE}` and `*$g{CODE}` (Cast '*' + Block/Symbol + glob-slot) were
# parse errors / mis-parsed as hash access. A pre-pass now collapses the glob-slot
# before handle_subcalls so a preceding named unary grabs it whole; the slot
# bareword is recognised even after a hash Subscript autoquotes it ({"CODE"}).
test_cl('defined *{$g}{CODE} (no parens) + *$g{CODE} read',
    'package F; sub x { 42 } package main; my $g = "F::x";'
    . ' my $d = defined *{$g}{CODE} ? "y" : "n";'
    . ' my $c = *$g{CODE};'
    . ' print "$d ", ($c ? $c->() : "-"), "\n";',
    "y 42\n");

# --- blessed-hash class no longer leaks into keys/values/each/count ---
# A blessed hashref stores its class in the internal :__class__ key; that key
# leaked into keys/values/each and the scalar key-count (broke Sub::Override's
# `keys %$self`). Now hidden everywhere a user iterates/counts the hash.
test_cl('keys/scalar on a blessed hash exclude the internal class key',
    'my $o = bless { a=>1, b=>2 }, "X";'
    . ' print join(",", sort keys %$o), ":", scalar(keys %$o), ":", scalar(%$o), "\n";',
    "a,b:2:2\n");

test_cl('values/each on a blessed hash exclude the internal class key',
    'my $o = bless { x=>10 }, "Y"; my @v = values %$o;'
    . ' my @pairs; while (my ($k,$val)=each %$o) { push @pairs, "$k=$val" }'
    . ' print "v=@v pairs=@pairs\n";',
    "v=10 pairs=x=10\n");

test_cl('flattening a blessed hash to a list excludes the class key',
    'my $o = bless { k=>"v" }, "Z"; my @list = %$o;'
    . ' print scalar(@list), ":@list\n";',
    "2:k v\n");

# --- keys %{"Pkg::"} reports child namespaces (Class::Inspector->subclasses) ---
# p-stash now adds a "<child>::" key for each registered package one segment
# deeper than Pkg, using the orig-case name map (so single-seg packages keep
# their case). Lets the package-tree walk in Class::Inspector->subclasses work.
test_cl('keys %{"Pkg::"} includes child namespaces (orig-case)',
    'package P; sub aa { 1 } package P::Kid; sub cc { 1 } package main;'
    . ' print join(",", sort keys %{"P::"}), "\n";',
    "Kid::,aa\n");

# --- UNIVERSAL::isa reftype special case ---
# UNIVERSAL::isa(REF, TYPE) is true when TYPE names a builtin reftype and
# reftype(REF) matches — blessed or not — on top of the normal @ISA check. Was
# only doing the @ISA check (p-isa), so unblessed refs and blessed-vs-reftype
# came back false. Fix is in UNIVERSAL::pl-isa, so the method form $obj->isa
# (which dispatches there) gets it too.
# (A TODO s497b..s536e: this row had PASSED ON A BUG -- `my $a` did not
# survive the top-level `package D; … package main;` switch, PCL read the
# package $a (#2401 = #4547), and ref() of that undef global answered ARRAY
# (`(listp nil)`, the p-ref arm #2341 fixed).  s536e's #4547 closed it: the
# assertion is unchanged and passes for the right reason.)
test_cl('UNIVERSAL::isa reftype special case (function + @ISA + non-ref)',
    'my $a=[1]; package D; sub new { bless {}, shift } package main;'
    . ' my $d=D->new;'
    . ' print join("", map { $_ ? 1 : 0 }'
    . '   UNIVERSAL::isa($a,"ARRAY"), UNIVERSAL::isa($a,"HASH"),'
    . '   UNIVERSAL::isa($d,"HASH"),  UNIVERSAL::isa($d,"D"),'
    . '   UNIVERSAL::isa("x","ARRAY")), "\n";',
    "10110\n");
# The same isa row with a lexical name that DOES survive the switch — the
# reftype special case itself, kept beside it (written while #2401 was open).
test_cl('UNIVERSAL::isa reftype special case (lexical not named $a)',
    'my $ar=[1]; package D; sub new { bless {}, shift } package main;'
    . ' my $d=D->new;'
    . ' print join("", map { $_ ? 1 : 0 }'
    . '   UNIVERSAL::isa($ar,"ARRAY"), UNIVERSAL::isa($ar,"HASH"),'
    . '   UNIVERSAL::isa($d,"HASH"),  UNIVERSAL::isa($d,"D"),'
    . '   UNIVERSAL::isa("x","ARRAY")), "\n";',
    "10110\n");

# Transitive subclass walk over @ISA (single-seg packages, case preserved).
test_cl('symbolic-stash subclass walk finds @ISA descendants with correct case',
    'package Animal; package Dog; our @ISA=("Animal");'
    . ' package Puppy; our @ISA=("Dog"); package main;'
    . ' my %seen; for my $ns (keys %{"::"}) {'
    . '   (my $c = $ns) =~ s/::$//; next unless @{"${c}::ISA"};'
    . '   $seen{$c} = 1 if $c->isa("Animal"); }'
    . ' print join(",", sort keys %seen), "\n";',
    "Dog,Puppy\n");

# --- lexical pragmas as no-op import methods ---
# A module's import calling strict->import / warnings->import / feature->import
# (Role::Tiny, Moo do) used to load the core strict.pm, whose import does
# $^H |= bits -> STRICT::$^H unbound. These manipulate compile-time hint bitmasks
# PCL doesn't model, so they're runtime no-op methods now.
test_cl('strict/warnings/feature ->import are no-op methods (no $^H crash)',
    'package R; sub import { my $c = shift;'
    . ' strict->import; warnings->import; feature->import(":5.10");'
    . ' strict->unimport; 1 }'
    . ' package main; R->import; print "ok\n";',
    "ok\n");

# --- dynamic typeglob slot with a VARIABLE slot name: *{$glob}{$var} ---
# Moo's _Utils glob-copy loop does `*{$old}{$type}` with $type holding
# SCALAR/HASH/ARRAY/IO at runtime. The glob-slot parser only accepted literal
# barewords ({CODE}/{SCALAR}); a variable slot was a PARSE ERROR. Now the slot
# can be a scalar var, evaluated at runtime (p-glob-slot stringifies it).
# *F::x has both a SCALAR ($x=5) and CODE (sub x) slot; ARRAY/HASH/IO are empty.
test_cl('*{$glob}{$var} dynamic typeglob slot with variable slot name',
    'package F; our $x=5; sub x {1} package main; my $g=\*F::x;'
    . ' print join("", map { defined(*{$g}{$_})?1:0 } qw(SCALAR ARRAY HASH CODE IO)), "\n";',
    "10010\n");

# The slot may be a full expression (not just a bareword/scalar): Perl evaluates
# it, except a lone bareword which autoquotes. Exercise concat + a function call
# on both the *{$g}{...} and static *F::x{...} forms. CODE exists (sub x); ARRAY
# does not (and, unlike SCALAR, is not autovivified by either Perl or PCL).
test_cl('*{$glob}{EXPR} typeglob slot with a computed expression',
    'package F; sub x {1} package main; my $g=\*F::x; my $s="DE";'
    . ' print( (defined(*{$g}{"CO".$s})?1:0), (defined(*{$g}{uc("code")})?1:0),'
    . '        (defined(*F::x{"AR"."RAY"})?1:0), "\n");',
    "110\n");

# --- caller(N) in list context returns the full frame, including [3] subname ---
# p-caller returned (values-list ...) whose extra CL values got truncated to one
# by the calling form, so `my @c = caller(N)` had 1 element and (caller(N))[3]
# was undef (broke Exporter::as_heavy). Now it returns a list-vector, and [3]
# (the subroutine name) comes from a dedicated stack since SBCL can't name our
# subs. (PCL upcases sub names, so compare case-insensitively.)
test_cl('caller(N) list context: full frame + [3] subroutine name',
    'package Foo; sub inner { my @c=caller(1);'
    . ' print( (scalar(@c)>=4 && $c[0] eq "main" && uc($c[3]) eq "FOO::OUTER")'
    . '        ? "ok" : "no:@c", "\n"); }'
    . ' sub outer { inner() } package main; Foo::outer();',
    "ok\n");

# --- symbolic HASH/ARRAY dereference of a (multi-segment) package name ---
# \%{"Pkg::Name"} must resolve to the package %hash. p-cast-% had no symbolic-ref
# case (only the "Pkg::" stash form), so a plain string fell through and \%{...}
# backslashed the *string* -> ref SCALAR, not HASH. This is exactly what
# Exporter::Heavy uses to export a %hash (*{...} = \%{"$pkg\::$name"}), so e.g.
# `use Config` left %Config empty. p-cast-@ already had the array case.
test_cl('symbolic \%{"Pkg::Name"} / \@{...} deref resolves the package variable',
    'package Src::S; our %H=(a=>1,b=>2); our @A=(10,20); package main;'
    . ' no strict "refs"; my $hr=\%{"Src::S::H"}; my $ar=\@{"Src::S::A"};'
    . ' print ref($hr), ":", join(",",map {"$_=$hr->{$_}"} sort keys %$hr),'
    . '       " ", ref($ar), ":", join(",", @$ar), "\n";',
    "HASH:a=1,b=2 ARRAY:10,20\n");

# --- a bare `package NAME;` statement inside a BEGIN block is block-scoped ---
# Perl reverts the package when the BEGIN block ends. PCL leaked the package
# switch past the block, so a later sub's unqualified calls resolved against the
# inner package (e.g. Moo's Method::Generate::Accessor uses
# `BEGIN { package ...::_Generated; ... }` then calls imported subs after).
test_cl('package NAME; inside BEGIN block is scoped to the block',
    'package Outer; sub helper { "HELP:".$_[0] }'
    . ' BEGIN { package Outer::Inner; our $x = 1; }'
    . ' sub run { helper("hi") } package main; print Outer::run(), "\n";',
    "HELP:hi\n");

# --- $obj->${ EXPR }(args): method name/coderef is a scalar deref ---------
# Moo::Object dispatches via $self->${\(...generate_method...)}(@_), where the
# deref yields either a method-name string or a coderef. PCL emitted a PARSE
# ERROR ("unknown node ... Cast") for the ${...} method position. Both the
# name and coderef forms must dispatch.
test_cl('$obj->${\ $name }(args) dispatches by computed method name',
    'package Foo; sub new { bless {}, shift } sub greet { shift; "hi @_" }'
    . ' sub run { my $s=shift; my $n="greet"; $s->${\ $n }("world") }'
    . ' package main; print Foo->new->run, "\n";',
    "hi world\n");

test_cl('$obj->${\ $code }(args) dispatches by computed coderef',
    'package Foo; sub new { bless {}, shift }'
    . ' sub run { my $s=shift; my $c=sub { shift; "C:@_" }; $s->${\ $c }("a","b") }'
    . ' package main; print Foo->new->run, "\n";',
    "C:a b\n");

# --- nested ternary in the TRUE branch without parens: A ? B ? C : D : E -----
# Right-assoc selects the rightmost `?` as hi_ix; its false-branch scan must stop
# at the enclosing `:` (same precedence 15), else it swallowed `D : E` and the
# whole `my $x = ...` failed to parse. Found via Moo's generated constructor
# (`scalar @_==1 ? ref $_[0] eq 'HASH' ? {...} : die : @_%2 ? die : {@_}`).
# Our perl-tests/cond.t never exercised the ternary operator at all.
test_cl('nested ternary in true branch (no parens) parses and evaluates',
    'sub a { my ($x,$y)=@_; return $x ? $y ? "TY" : "TN" : "F"; }'
    . ' print join(",", a(1,1), a(1,0), a(0,1)), "\n";',
    "TY,TN,F\n");

test_cl('nested ternary returns a hashref from the deep else branch',
    'sub mk { my $args = scalar @_ == 1 ? ref $_[0] eq "HASH" ? "h" : "s"'
    . '                                 : @_ % 2 ? "odd" : { @_ }; return $args; }'
    . ' my $r = mk(p=>1, q=>2); print ref($r), ":", join(",", map {"$_=$r->{$_}"} sort keys %$r), "\n";',
    "HASH:p=1,q=2\n");

# --- CORE::<builtin> behaves exactly like the builtin --------------------------
# CORE::foo names Perl's builtin (bypassing overrides). PCL must give it the
# builtin's param spec: CORE::shift()/CORE::shift default to @_, and CORE::ref
# (no parens) is a named unary, not a bareword string. Moo's quote_sub'd code
# uses CORE::shift()/CORE::ref/CORE::join throughout.
test_cl('CORE::shift() and CORE::shift default to @_',
    'sub f { my $a = CORE::shift(); my $b = CORE::shift; return "$a|$b"; }'
    . ' print f("x","y"), "\n";',
    "x|y\n");

test_cl('CORE::ref without parens is a named unary',
    'my $h = {}; my $r = CORE::ref $h eq "HASH" ? "yes" : "no"; print $r, "\n";',
    "yes\n");

# NB: bug #4 this session — caller() inside an imported module's import()
# reporting the use-site package in ORIGINAL case for a single-segment package
# (Point not POINT) — is validated through the real `use` path (needs a module
# on disk, which this single-file harness can't set up) and by Moo loading. The
# orig-case name is now registered in the package preamble (before `use` runs).
