#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# list-scalar-context-01.t — array/list/slice behaviour in scalar context,
# and slice interpolation in strings.
#
# Covers (session 215):
#  - array variable in scalar context  -> element COUNT      (return @a, my $s=@a)
#  - slice in scalar context           -> LAST element       (return @a[..], my $s=@a[..])
#  - map/grep in scalar context        -> COUNT
#  - `return do { @a }` inherits the caller's context (scalar -> count, list -> elems)
#  - array/hash slice interpolated in a string joins with $" (was: ARRAY(0x..))
#  - split nested in join: pattern arg stays scalar (was: =~ returned a list)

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

plan tests => 48;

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
    is(run_cl($code), $expected, $name);
}

# ── array variable in scalar context = count ─────────────────────────────────
test_cl('return @a in scalar context = count',
    'our @a=(7,8,9); sub g { return @a } my $s=g(); print "$s\n";',
    "3\n");

test_cl('my $s = @a is count',
    'our @a=(7,8,9); my $s = @a; print "$s\n";',
    "3\n");

test_cl('return map in scalar context = count',
    'our @a=(7,8,9); sub g { return map {$_} @a } my $s=g(); print "$s\n";',
    "3\n");

# ── slice in scalar context = LAST element ───────────────────────────────────
test_cl('return @a[..] in scalar context = last element',
    'our @a=(5,3,1,9); sub g { return @a[0,1,2] } my $s=g(); print "$s\n";',
    "1\n");

test_cl('my $s = @a[..] is last element',
    'our @a=(5,3,1,9); my $s = @a[0,1,2]; print "$s\n";',
    "1\n");

test_cl('my $s = @h{..} is last value',
    'my %h=(x=>10,y=>20,z=>30); my $s = @h{qw(x y z)}; print "$s\n";',
    "30\n");

# ── nested parenthesised list flattens list-valued elements (ranges, arrays,
#    list-returning calls) in list context — was nesting them as one element ───
test_cl('range inside nested () flattens',
    'print join(",", (1..3, 5..7)), "\n";',
    "1,2,3,5,6,7\n");
test_cl('range mixed with scalar inside nested () flattens',
    'print join(",", (1..3, 9)), "\n";',
    "1,2,3,9\n");
test_cl('array inside nested () flattens',
    'my @b=(1,2); print join(",", (0, @b, 3)), "\n";',
    "0,1,2,3\n");
test_cl('list-returning call inside nested () flattens',
    'print join(",", (reverse(1,2,3), 9)), "\n";',
    "3,2,1,9\n");
test_cl('nested () of nested () flattens',
    'print join("-", (("a","b"), "c")), "\n";',
    "a-b-c\n");

# ── slices stay full lists in list context ───────────────────────────────────
test_cl('@a[..] in list assignment keeps all elements',
    'our @a=(5,3,1,9); my @b = @a[0,1,2]; print "@b\n";',
    "5 3 1\n");

# ── return do { @a } inherits caller context ─────────────────────────────────
test_cl('return do { @a } scalar context = count',
    'our @a=(7); my $x = sub { do { return do { @a } }; 2 }->(); print "$x\n";',
    "1\n");

test_cl('return do { @a } list context = elements',
    'our @a=(7,8); my @x = sub { do { return do { @a } }; 2 }->(); print "@x\n";',
    "7 8\n");

# ── array/hash slice interpolation joins with $" ─────────────────────────────
test_cl('array slice interpolates joined (not ARRAY(0x..))',
    'our @a=(5,3,1,9); print "@a[0,2]\n";',
    "5 1\n");

test_cl('hash slice interpolates joined',
    'my %h=(x=>10,y=>20,z=>30); print "@h{qw(x z)}\n";',
    "10 30\n");

test_cl('single element interpolation still works',
    'our @a=(5,3,1,9); print "$a[2]\n";',
    "1\n");

# ── split nested in join: pattern arg evaluated in scalar context ────────────
# `'abc' =~ /b/` is split's scalar pattern (-> 1, matches the "1" chars); the
# enclosing join must not impose list context (which made =~ return a list).
test_cl('split pattern arg stays scalar inside join',
    q{my $r = join ':', split('abc' =~ /b/, 'p1q1r1s'); print "$r\n";},
    "p:q:r:s\n");

# ── (LIST) x $n as a return element inherits caller context ──────────────────
# `return (@a, (@b) x $n)` in list context must list-repeat (@b), not scalar-
# repeat scalar(@b).  At codegen the `x` node has INHERIT_CTX, so we emit a
# runtime *wantarray* check: p-list-x in list context, p-str-x in scalar.
test_cl('(LIST) x $n in return list = list repeat in list context',
    q{my @a=(11,12); my @b=(21,22,23);
      my $c = sub { my ($n)=@_; return (@a, (@b) x $n) };
      my @x = $c->(1); print "@x\n";},
    "11 12 21 22 23\n");

test_cl('(LIST) x $n in return list = string repeat in scalar context',
    q{my @a=(11,12); my @b=(21,22,23);
      my $c = sub { my ($n)=@_; return (@a, (@b) x $n) };
      my $s = $c->(2); print "$s\n";},
    "33\n");

# ── \(LIST) refgen distributes \ over the list (cross-cutting bug #5) ─────────
# In scalar context `\(LIST)` yields a ref to the LAST element (comma-operator
# semantics): a SCALAR ref, not an ARRAY ref.  `bless \(map ...), "C"` was a
# blessed ARRAY ref before this fix.
test_cl('\(map ...) in scalar context is a SCALAR ref to last element',
    q{my $c = \(map "$_", "p", "q"); print ref($c), " ", $$c, "\n";},
    "SCALAR q\n");

test_cl('bless \(map ...) is a blessed SCALAR ref',
    q{my $b = bless \(map "$_", "test"), "C"; print ref($b), " ", $$b, "\n";},
    "C test\n");

# In list context \(LIST) keeps one ref per element.
test_cl('\(map ...) in list context = one ref per element',
    q{my @r = \(map "$_", "a", "b"); print scalar(@r), " ", ref($r[0]), " ", ${$r[1]}, "\n";},
    "2 SCALAR b\n");

# ── wantarray-leak family: a wantarray-sensitive builtin in a scalar position
#    (my $x = …) must NOT inherit the enclosing sub's list context. These all
#    failed before %WANTARRAY_SENSITIVE / _wrap_wantarray_ctx covered them. ────
test_cl('scalar each inside list-context sub = key',
    q{sub f { my %h=(a=>1); my $e = each %h; return "$e"; } my @r=(f()); print "$r[0]\n";},
    "a\n");

test_cl('scalar splice inside list-context sub = last removed elem',
    q{sub f { my @a=(10,20,30,40); my $s = splice(@a,1,2); return "$s"; } my @r=(f()); print "$r[0]\n";},
    "30\n");

test_cl('scalar readline inside list-context sub reads ONE line',
    q{open my $w,'>','/tmp/pcl_wal.dat'; print $w "L1\nL2\nL3\n"; close $w;
      sub f { open my $fh,'<','/tmp/pcl_wal.dat'; my $a=<$fh>; my $b=<$fh>; close $fh; return "$a$b"; }
      my @r=(f()); print $r[0]; unlink '/tmp/pcl_wal.dat';},
    "L1\nL2\n");

# #1419 (closed s543c; fixed by an unknown earlier change, verified on
# 64353611): the FUNCTION spellings in an ARGUMENT slot -- `scalar
# readline($fh)` / `scalar glob($p)` ran in list context and answered the
# COUNT (`[1]`).  Expected text probed against perl 5.40.3.
test_cl('#1419: scalar readline($fh) / scalar glob($p) as an argument is the value, not the count',
    q{open my $w,'>','/tmp/pcl_1419_s543c.dat'; print $w "L1\nL2\nL3\n"; close $w;
      sub id { my $v = shift; defined $v ? "[$v]" : "undef" }
      open(my $c, "<", '/tmp/pcl_1419_s543c.dat') or die;
      print id(scalar readline($c)), "|", id(scalar glob('/tmp/pcl_1419_s543c.dat')), "\n";
      my @l = (scalar readline($c)); print scalar(@l), " $l[0]";
      close $c; unlink '/tmp/pcl_1419_s543c.dat';},
    "[L1\n]|[/tmp/pcl_1419_s543c.dat]\n1 L2\n");

test_cl('scalar reverse inside list-context sub = reversed string',
    q{sub f { my $s = reverse("abc"); return "$s"; } my @r=(f()); print "$r[0]\n";},
    "cba\n");

# ── #790: a SCALAR in a returned list contributes exactly ONE element, even
#    when it holds undef.  `eval {}` and a bare `return` both hand a scalar
#    context the runtime's raw-nil "empty list" marker; p-return-value unboxed
#    it straight back out, %p-flatten-list dropped it, and every later element
#    shifted LEFT (silent wrong: the caller's FIRST target got "w").  Every row
#    below was probed against perl 5.40.3. ─────────────────────────────────────
test_cl('#790 died-eval scalar keeps its slot in a returned list',
    q{sub t { my $ok = eval { die "z\n" }; return ($ok, "w") }
      my ($m, $n) = t();
      print((defined $m ? $m : "undef"), "|", (defined $n ? $n : "undef"), "\n");},
    "undef|w\n");

test_cl('#790 a scalar holding a bare-return result keeps its slot',
    q{sub g { return } sub t { my $ok = g(); return ($ok, "w") }
      my ($m, $n) = t();
      print((defined $m ? $m : "undef"), "|", (defined $n ? $n : "undef"), "\n");},
    "undef|w\n");

# The inverse: an EMPTY LIST really is zero elements.  These shapes reach
# p-return-value's non-box arm (or the bare-return branch) and must keep
# contributing nothing — the raw-nil marker is still the empty list there.
test_cl('#790 inverse: empty array / bare return / () still contribute 0',
    q{sub a { my @e; return @e } sub b { return } sub c { return () }
      sub d { my $x; return $x }
      print scalar(my @p = a()), scalar(my @q = b()), scalar(my @r = c()),
            scalar(my @s = d()), "\n";},
    "0001\n");

test_cl('#5125 a comma list as a valued tail: its LAST element in the caller\'s context',
    q{sub g { wantarray ? "L" : defined(wantarray) ? "S" : "V" }
      sub f { 1, g() } sub r { 1, reverse("ab", "cd") }
      open my $h, "<", \"l1\nl2\nl3\n"; my $l = do { 1, <$h> }; my $n = () = <$h>;
      my @l = f(); my $s = f(); my $rs = r(); my $x = eval { 1, g() };
      print "$s @l $rs $x ", ($l =~ s/\n//r), " $n\n";},
    "S 1 L dcba S l1 2\n");

test_cl('#5230 a low-precedence and / or whose right operand is a comma list: the list in the operator\'s context',
    q{my $x = (1 and 2, 0); my $y = (0 or 3, 4); my @r = ((1 and 2, 0) or (3, 4));
      $_ = "x"; my @q = (1 and /x/, 0 or /x/, not /y/); sub g { wantarray ? "L" : "S" } my $w = (0 || 5, g());
      print "$x $y @r|@q|$w\n";},
    "0 4 3 4|1 1|S\n");

test_cl('#5230 review: a low-precedence and / or with a comma list as a sub TAIL reads the CALLER\'s context',
    q{sub t { $_[0] and 3, 4 } sub u { $_[0] or 3, 4 } sub v { my $z = 1; $_[0] and 3, 4 }
      my $t = t(1); my $u = u(0); my $v = v(1); my @l = t(1); print "$t $u $v @l\n";},
    "4 4 4 3 4\n");

# #5757 (s546a): the LEFT operand of || // && or and is ONE scalar (perlop): when
# it decides, its SCALAR value is the operator's value -- an aggregate's count,
# a list builtin's count -- also where that value is read as a LIST.  Base: the
# whole list passed through ([a b] [1 2] [8 9] ... and [p 8]).
test_cl('#5757 || // or with an aggregate / keys / values / grep / map left operand in LIST context: the count',
    q{my @a = (7, 8, 9); my %h = (a => 1, b => 2);
      my @r = (keys %h || 9); my @s = (values %h // 9); my @g = ((grep { $_ > 7 } @a) || 0);
      my @m = ((map { ($_, $_) } @a) or 0); my @c = (@a || 9); my @n = (%h || 9);
      my @q = ('p'); push @q, (@a[0, 1] || 0), ((grep { $_ > 9 } @a) // 5);
      print "[@r] [@s] [@g] [@m] [@c] [@n] [@q]\n";},
    "[2] [2] [2] [6] [3] [2] [p 8 0]\n");

# ... a FALSE left side of && / and is handed on as ONE value (an empty
# aggregate's 0, a sub returning () in scalar context: undef, which keeps its
# slot in a hash list); a sub TAIL reads it in the caller's context; `times` in
# scalar context is the user time (the closed-set cells keyed #5757).  Base:
# [] [] [2 end] / [7 8 9] [3] [ARRAY(0x1) 4].
test_cl('#5757 && / and hand on ONE false scalar; a valued tail; times in scalar context',
    q{my @e = (); my %e = (); sub none { return }
      my @r = (@e && 9); my @k = (keys %e and 9);
      my %z = (k => (none() && 9), end => 1);
      print "[@r] [@k] [", scalar(keys %z), " ", (defined $z{k} ? $z{k} : "u"), "]\n";
      sub tl { my @a = (7, 8, 9); @a || 9 } my @x = tl(); my $s = tl();
      my $t = times; my @T = times;
      print "[@x] [$s] [", ($t =~ /^[0-9.e+-]+$/ ? "num" : $t), " ", scalar(@T), "]\n";},
    "[0] [0] [2 u]\n[3] [3] [num 4]\n");

test_cl('#790 (&;@) block form: ($ok, $@) from a died eval',
    q{sub tryit (&;@) { my ($cb, @rest) = @_; my $ok = eval { $cb->() }; return ($ok, $@) }
      my ($ok, $err) = tryit { die "boom\n" };
      print((defined $ok ? $ok : "undef"), "|", ($err =~ /boom/ ? "boom" : "?"), "\n");},
    "undef|boom\n");

# ── #6785 (s553c): `keys` / `values` in a slot whose context is SCALAR reads
#    the stored count (p-keys-count) and builds no list; every LIST slot keeps
#    the list builder.  The first row is the EMISSION (its inverse: the base
#    has no p-keys-count), the second the ANSWERS, perl's own (5.40.3): the
#    scalar positions, the each() iterator reset by the count, a TIED hash
#    (walked by FIRSTKEY / NEXTKEY, SCALAR never called; an array: FETCHSIZE),
#    %ENV / %INC / a stash, a sub's caller context, and the list neighbours.
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh 'my %h = (a => 1); my @a = (1); my $n = keys %h; if (keys %h) { $n += values %h } print 1 if !keys(%h) || keys(@a) > 3; my @l = keys %h; for (sort keys %h) { print } print keys %h; sub k { return keys %h }';
    close $fh;
    my $cl = `$pl2cl $pl_file 2>/dev/null`;
    my @count = $cl =~ /\(p-keys-count [%\@]\w\)/g;
    my @list  = $cl =~ /\(p-(?:keys|values) %h\)/g;
    my @tail  = $cl =~ /\(p-keys-tail %h\)/g;   # #6951: asks the caller's context
    is(scalar(@count) . ' counted, ' . scalar(@list) . ' lists, ' . scalar(@tail) . ' tail', '5 counted, 3 lists, 1 tail',
       '#6785: keys / values in the five scalar positions are counts, the three list ones are lists, the sub\'s value asks its caller');
}
test_cl('#6785: the count of keys / values, its iterator reset, tied / special hashes, and the list neighbours',
    q{package TH; our %C; sub TIEHASH { bless {}, shift } sub FIRSTKEY { $C{FK}++; $_[0]{i} = 2; "a" } sub NEXTKEY { $C{NK}++; $_[0]{i}-- > 0 ? "k$_[0]{i}" : undef } sub FETCH { $C{F}++; 1 } sub SCALAR { $C{SC}++; 77 }
      package TA; our $FS = 0; sub TIEARRAY { bless [], shift } sub FETCHSIZE { $FS++; 4 } sub FETCH { 1 }
      package main; my %h = (a => 1, b => 2, c => 3); my @a = (5, 6); my %e; my $r = \%h; my @o;
      my $n = keys %h; push @o, $n, scalar(keys %$r), scalar(values %h), keys(@a) + 0, (keys %e ? "T" : "F"), (!keys %h ? "T" : "F"), keys(%h) > 2, "x" . keys %h; print "@o\n";
      my $k1 = each %h; my $k2 = each %h; $n = keys %h; my $k3 = each %h; print $k1 eq $k3 ? "reset" : "not reset", "\n"; keys(%h) = 100; print scalar(keys %h), "\n";
      tie my %t, "TH"; $n = keys %t; print "$n ", join(",", map { "$_=$TH::C{$_}" } sort keys %TH::C), "\n"; tie my @t, "TA"; $TA::FS = 0; $n = keys @t; print "$n $TA::FS\n";
      my @x = keys %ENV; $n = keys %ENV; print $n == @x ? "env " : "ENV WRONG "; @x = keys %INC; $n = keys %INC; print $n == @x ? "inc " : "INC WRONG "; @x = keys %main::; $n = keys %main::; print $n == @x ? "stash\n" : "STASH WRONG\n";
      sub k { keys %h } $n = k(); my @l = k(); print "$n ", join(",", sort @l), "\n"; $n = \keys %h; print ref($n), "\n"; my @d = (1) x keys %h; my %inv = map { $_ => 1 } keys %h; print scalar(@d), scalar(%inv), "\n"; my $w = 0; while (keys %h) { delete $h{(sort keys %h)[0]}; $w++ } print "$w\n";},
    "3 3 3 2 F F 1 x3\nreset\n3\n3 FK=1,NK=3\n4 1\nenv inc stash\n3 a,b,c\nSCALAR\n33\n3\n");

# ── #8114 (s555v): A LIST NOBODY READS IS NOT BUILT.  `map { $s .= $_ } @l;'
#    kept a copy of $s per element (20,000 elements: the heap ran out).  The
#    node's context names the form: VOID -> -void, one scalar -> -count, a
#    sub's value -> -tail (the CALLER's context, asked once at run time), every
#    LIST slot -> the builder.
#    The first row is the EMISSION (the base has none of the heads), the second
#    the ANSWERS: effects in order, $_ aliased, the block's own context, the
#    sub's value in each context, and the void statements whose list IS read
#    (a slice's subscript, the arguments of a call, a second list argument).
{
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh 'my @l = (1); my %h = (a => 1); my $s = ""; my $c = 1; map { $s .= $_ } @l; grep { $s .= $_ } @l; map $s .= $_, @l; '
            . '$c and map { $s .= $_ } @l; map { $s .= $_ } @l if $c; $c ? map({ 1 } @l) : grep { 1 } @l; for my $i (@l) { map { 1 } @l } sort { $a <=> $b } @l; keys %h; '
            . 'sub t { map { $_ } @l } sub u { return grep { $_ } @l } sub k { keys %h } sub v { return values %h } '
            . 'my @r = map { $_ } @l; print map { $_ } @l; delete @h{map { $_ } @l}; push @r, map { $_ } @l; $s = join ",", grep { $_ } @l; map { 1 } @l, map { 2 } @l; my $n = grep { 1 } @l; $n++ if map { 1 } @l;';
    close $fh;
    my $cl = `$pl2cl $pl_file 2>/dev/null`;
    my %n;
    $n{$1}++ while $cl =~ /\((p-(?:map|grep|sort|keys|values)(?:-\w+)?)(?= )/g;
    delete $n{'p-sort-cmp'};
    is(join(' ', map { "$_=$n{$_}" } sort keys %n),
       'p-grep=1 p-grep-count=1 p-grep-tail=1 p-grep-void=2 p-keys-count=1 p-keys-tail=1 p-map=5 p-map-count=1 p-map-tail=1 p-map-void=7 p-sort-void=1 p-values-tail=1',
       '#8114: a discarded map / grep / sort / keys builds no list, a sub\'s value asks its caller, every list slot keeps the builder');
}
test_cl('#8114: the effects, the order, the block\'s context and the sub\'s value of a map / grep whose list is not built',
    q{my @l = (1, 2, 3); my ($s, @o, %h) = (""); sub w { push @o, wantarray ? "L" : defined(wantarray) ? "S" : "V"; 1 }
      map { $s .= $_ } @l; grep { $s .= $_ } @l; map { $_ *= 2 } @l; print "$s @l\n"; map { w() } 1; grep { w() } 1; map w(), 1; grep w(), 1; map { w(); 1 } 1; print "@o\n"; @o = ();
      sub t { map { push @o, $_; $_ + 1 } @l } sub g { return grep { push @o, $_; $_ > 2 } @l } t(); g(); my @t = t(); my $t = t(); my @g = g(); my $g = g(); my $z = "@{[t()]}"; print "@t $t @g $g $z ", scalar(@o), "\n"; @o = ();
      sub r { map { return "got$_" if $_ == 4; push @o, $_ } @l; 1 } r(); print r(), " @o\n"; @o = (); sub e { my @x = eval { map { $_ } @l }; my $n = do { map { $_ } @l }; "@x $n" } e(); print e(), "\n"; my @f = eval { grep { $_ > 2 } @l }; print "@f\n";
      %h = map { $_ => $_ } 1 .. 6; my %d = (6 => 1); delete @h{map { $_ } 1, 2}; delete @h{keys %d}; sub d { delete @h{grep { $_ > 4 } keys %h} } d(); print join(",", sort keys %h), "\n";
      map { push @o, $_ } 1, map { $_ } 2, 3; map { push @o, $_ } @{[7]}, w(); my $n = map { 1 } 1, @l, w(); print "@o $n\n"; @o = (); sort { push @o, "cmp"; $a <=> $b } @l; print scalar(@o), "\n";
      each %h; keys %h; $n = 0; while (my ($k) = each %h) { $n++ } sub k { keys %h } each %h; k(); while (my ($k) = each %h) { $n++ } my @k = sort(k()); print "$n @k ", scalar(k()), "\n";},
    "123123 2 4 6\nL S L S V\n3 5 7 3 4 6 2 3 5 7 21\ngot4 2 2\n2 4 6 3\n4 6\n3,4\n1 2 3 L 7 1 L 5\n0\n4 3 4 2\n");

test_cl('#8114: map / grep in scalar context ARE a count, also where the consumer does not count (an s///e, a hash key)',
    q{my @l = (1, 2, 3); (my $s = "abc") =~ s/b/map { $_ } @l/e; my %h; $h{map { ($_, 1) } @l}++; print "$s @{[keys %h]}\n"; my %e = (a => 1); print scalar(map { %e } @l), scalar(map { () } @l), scalar(map { @l } @l), scalar(map { [@l] } @l), scalar(map { (@l, 1) } @l), scalar(map { ($_) x 2 } @l), scalar(grep { $_ & 1 } @l, 5), "\n";},
    "a3c 6\n60931263\n");

# The program's FIRST run is from text, where a top-level call of a FUNCTION
# never meets its compiler macro (#8235): the heads are macros, so $_ aliases
# the element there too.  With functions $h{k} stays 1.
test_cl('#8114 #8235: $_ of a map / grep whose list is not built aliases an element and a slice at FILE level, from text',
    q{our %h = (k => 1, j => 2); our @a = (1, 2, 3); map { $_++ } $h{k}; map { $_++ } @h{qw(k j)}; grep { $_ .= "g" } @a[0, 1]; our $n = map { $_++ } $a[2], $h{n}; $n += grep { $_++ } $h{j}; print join(",", map { "$_$h{$_}" } sort keys %h), " @a $n\n";},
    "j4,k3,n1 1g 2g 4 3\n");

# An eval BLOCK is a frame with a context of its OWN (#5750 at file level, #5798
# inside a sub): `wantarray`, a `return` and a valued tail inside it read the
# context the eval's value is used in, never the enclosing sub's.  Base: the
# `return` took the SUB's context, so a list came back as its count.
test_cl('#5798 #5750: wantarray, return and a tail inside an eval block take the EVAL\'s context',
    q{sub w { $_[0] ? "L" : defined($_[0]) ? "S" : "V" } our @l = (1, 2, 3); my $c = 1; our @o;
      sub f { my @q = eval { return map { $_ } @l }; my $q = eval { return map { $_ } @l }; my @a = eval { return @l }; my @i = eval { if ($c) { keys %{ { k => 1 } } } else { 1 } };
        my @w = eval { w(wantarray) }; my $w = eval { w(wantarray) }; eval { push @o, w(wantarray) }; my @n = (eval { return }, 1); "@q $q @a @i @w$w@o " . @n . w(wantarray) }
      my $x = f(); @o = (); my @x = f(); print "$x\n@x\n"; my @r = eval { w(wantarray) }; $x = eval { w(wantarray) }; my @m = eval { return map { $_ } @l }; print "@r $x @m\n";},
    "1 2 3 3 1 2 3 k LSV 1S\n1 2 3 3 1 2 3 k LSV 1L\nL S 1 2 3\n");

# `sort` in scalar context is undef and calls no comparator (pp_sort).  Base: an
# array object, ARRAY(0x1), after a full sort (#5706, its scalar face).
test_cl('#5706: sort in scalar context evaluates its list, compares nothing and is undef',
    q{our $n = 0; sub l { $n += 10; (3, 1, 2) } my $r = sort { $n++; $a <=> $b } l(); print defined $r ? "def" : "undef", " $n ", (sort { $a <=> $b } l())[0], " ", scalar(my @x = sort { $a <=> $b } l()), "\n";},
    "undef 10 1 3\n");

# Unary `+` has no effect whatsoever (perlop), its context included.  Base: a
# scalar operator, whose paren list was a scalar comma -- f() in VOID.
test_cl('unary + hands its own context on: map +(f($_), 1), LIST and return +(f(), f())',
    q{sub c { my $w = wantarray; push our @t, $w ? "L" : defined $w ? "S" : "V"; $w ? (7, 8) : 9 } my @r = map +(c(), 1), 1, 2; my %m = map +($_ => c()), 1; sub r { return +(c(), c()) } my @l = r(); my $s = +(c(), c()); my $n = 1 + +c();
      print "@r|", scalar(keys %m), "|@l|$s $n|@t\n"; my $k = map +(c(), 1), 1, 2; print join("-", +(@l, 1)), " $k ", scalar(@{[+(@l, 2)]}), "\n";},
    "7 8 1 7 8 1|2|7 8 7 8|9 10|L L L L L V S S\n7-8-7-8-1 6 5\n");

test_cl('#8114: the value of a sub that ends in a map / grep is a count wherever the call is scalar: a FETCH, an s///e, a hash key',
    q{my @l = (1, 2, 3); sub m1 { map { ($_, 1) } @l } sub g1 { return grep { $_ > 1 } @l } package TS; sub TIESCALAR { bless [] } sub FETCH { map { $_ } @l } package main;
      tie my $ts, "TS"; my $v = $ts; print "$v $ts"; (my $t = "abc") =~ s/b/g1()/e; my %h; $h{m1()}++; my $r = \(scalar m1()); print " $t @{[keys %h]} $$r\n";},
    "3 3 a2c 6 6\n");

# TIMED and the memory: 40,000 elements end the program on the base (heap).
{
    my $gen = 'use Time::HiRes qw(time); my @l = ("x") x 40000; my $s = ""; my $t0 = time; '
            . 'map { $s .= $_ } @l; sub t { map { $s .= $_ } @l } t(); grep { $s .= $_ } @l; '
            . 'printf "%d %.3f\n", length $s, time - $t0;';
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $gen;
    close $fh;
    my ($perl_n, $perl_t) = split ' ', `perl $pl_file 2>&1`;
    my ($pcl_n, $pcl_t)   = split ' ', run_cl($gen);
    my $bound = 8 * $perl_t + 0.5;
    ok(defined $pcl_n && $pcl_n eq $perl_n && defined $pcl_t && $pcl_t =~ /^[\d.]+$/ && $pcl_t <= $bound,
       sprintf('#8114 timed: a void map that appends, 40,000 elements, within 8x perl + 0.5 s = %.2f s (took %s s, perl %.3f s)',
               $bound, $pcl_t // 'NEVER', $perl_t));
}
