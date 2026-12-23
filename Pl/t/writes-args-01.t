#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# writes-args-01.t — task #189: a sub that writes through @_ writes its
# CALLER's variables, and the element targets of s/// and tr/// are the
# element itself.  Both halves were SILENT wrongs.
#
#   sub setit { $_[0] = "changed" }        # perl: the caller's $x changes
#   my $x = "orig"; setit($x);             # PCL: $x stayed "orig"
#
# perl's @_ elements are ALIASES.  PCL can only honour that when the caller
# passed a BOX, and boxing every argument is off the table, so the callee's
# body is scanned once (Parser2::_sub_writes_args), the fact rides sub_info
# as `writes_args`, and VarAnnotator turns it into an `arg-to-writer` boxing
# event at the call sites — the same mechanism `chomp $x` already uses.
#
# The scan is CONSERVATIVE (fable-answers-s323.md §1.1): every @_ / $_[N]
# occurrence must be a proven read, and the aliasing escapes (\$_[N], \@_,
# `&callee;`, `goto &sub`, handing @_ onward) count as writes.  A false
# positive costs one boxed argument; a false negative is a silent wrong.
#
# The INVERSE rows matter as much as the positive ones: a read-only sub's
# arguments must stay RAW, or the fact would be a blanket boxing rule with
# extra steps.
#
# NOT covered (still broken, task #209): substr as an lvalue and 4-arg substr
# on an element — `substr($_[0],0,1) = "Z"` and `substr($_[0],0,1,"Q")` reach
# the callee correctly boxed, but the callee lowers substr's target as a
# VALUE, so the write is lost.  Same missing mechanism this file fixes for
# s///, one table further along (%lvalue_funcs in ExprToCL).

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

plan tests => 19;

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

# ---------------------------------------------- 1. the write shapes

is(run_cl(q{sub setit  { $_[0] = "I" }
sub incit  { $_[1]++ }
sub chompit{ chomp $_[0] }
my $a = "orig"; setit($a);
my $n = 5;      incit(0, $n);
my $c = "line
";              chompit($c);
print "$a|$n|[$c]\n";
}), "I|6|[line]\n", 'assignment, ++ and chomp through @_ reach the caller');

is(run_cl(q{sub inner { $_[0] = "I" }
sub esc    { my $r = \$_[0]; $$r = "E" }
sub outer  { &inner; }
sub jump   { goto &inner; }
sub pass   { inner(@_); }
sub loop   { for my $e (@_) { $e = uc $e } }
my $a = "abc"; esc($a);
my $b = "abc"; outer($b);
my $c = "abc"; jump($c);
my $d = "abc"; pass($d);
my $e = "abc"; loop($e);
print "$a|$b|$c|$d|$e\n";
}), "E|I|I|I|ABC\n",
   'the aliasing ESCAPES count as writes: \$_[0], &callee;, goto &sub, @_ onward, foreach alias');

# INVERSE: a read-only callee must leave its caller's variable RAW.  Checked on
# the EMISSION, because the runtime answer is identical either way — the whole
# point is that the fact must not become a blanket boxing rule.
my $ro = transpile(q{sub ro { my ($v) = @_; return uc $v }
my $z = "keep";
print ro($z), "\n";
});
like($ro, qr/\(p-let \(\(\$z :scalar "keep"\)\)/,
   'INVERSE: a read-only sub leaves its argument a RAW slot (no make-p-box)');

my $rw = transpile(q{sub rw { $_[0] = "x" }
my $z = "keep";
rw($z);
});
like($rw, qr/\(p-let \(\(\$z :box \(make-p-box/,
   'a writing sub DOES box the caller variable it is handed');

# INVERSE, second shape: the read-only uses of @_ that a naive scan would
# flag — a list-assignment copy, a value-consuming builtin, $#_ arithmetic.
my $ro2 = transpile(q{sub r1 { my ($a,$b) = @_; return "$a$b" }
sub r2 { return join(",", @_) }
sub r3 { return scalar(@_) + $#_ }
sub r4 { my $s = ""; $s .= $_ for @_; return $s }
my $p = "p";
print r1($p,"q"), r2($p,"q"), r3($p,"q"), r4($p,"q"), "\n";
});
like($ro2, qr/\(p-let \(\(\$p :scalar "p"\)\)/,
   'INVERSE: `my (…) = @_`, join(@_), scalar/$#_ and a read-only foreach stay reads');

# The IMPLICIT-$_ writers (probe-found s332, all four were silent wrongs):
# a bare `s///` has no '$_' Symbol token, so a Symbol scan alone misses
# `s/b/X/ for @_` and `for (@_) { s/b/X/ }`; map/grep alias $_ to their list
# elements exactly like foreach, so their blocks writing $_ write the caller;
# and the statement-modifier `$_ = uc $_ for @_` was missed because plain
# tokens have no ->find.
is(run_cl(q{sub fmap  { map  { $_ = uc $_ } @_; return }
sub fgrep { grep { $_ = "G" } @_; return }
sub fmod  { s/b/X/ for @_; return }
sub fblk  { for (@_) { tr/a-z/A-Z/ } return }
sub fexpl { $_ = lc $_ for @_; return }
sub fchmp { for (@_) { chomp } return }
my $a = "abc"; fmap($a);
my $b = "x";   fgrep($b);
my $c = "abc"; fmod($c);
my $d = "abc"; fblk($d);
my $e = "ABC"; fexpl($e);
my $f = "line\n"; fchmp($f);
print "$a|$b|$c|$d|$e|[$f]\n";
}), "ABC|G|aXc|ABC|abc|[line]\n",
   'implicit-$_ writers reach the caller: map/grep blocks, s/// for @_, tr in for(@_), bare chomp');

# INVERSE: read-only map/grep/foreach over @_ must stay reads.
my $ro3 = transpile(q{sub m1 { return join "", map { uc $_ } @_ }
sub g1 { return scalar grep { $_ eq "x" } @_ }
sub m2 { return join "", map { $_ . "y" } @_ }
my $p = "p";
print m1($p), g1($p), m2($p), "\n";
});
like($ro3, qr/\(p-let \(\(\$p :scalar "p"\)\)/,
   'INVERSE: read-only map/grep over @_ leave the caller a RAW slot');

# ------------------------------------- 2. s/// and tr/// on an ELEMENT

is(run_cl(q{my @a = ("aXb", "cXd");
for my $i (0..$#a) { $a[$i] =~ s/X/-/ }
my %h = (k => "aXb");
$h{k} =~ s/X/-/;
my %g = (k => "aXb");
$g{k} =~ tr/X/-/;
print "$a[0]|$a[1]|$h{k}|$g{k}\n";
}), "a-b|c-d|a-b|a-b\n",
   's/// and tr/// bound to an array or hash ELEMENT modify the element');

is(run_cl(q{my @a = ("aXb");
my $hit = ($a[0] =~ /X/) ? "y" : "n";
print "$hit|$a[0]\n";
}), "y|aXb\n",
   'INVERSE: a plain MATCH on an element does not write it');

# Taking the element as an lvalue CREATES it, so which ops take it matters:
# perl vivifies for s/// and a modifying tr///, and does NOT for a counting
# `tr/N/N/`, for /r, or for a match.  Getting this wrong cost perl-tests/tr.t
# two passing rows ("doesn't extend the array") — caught by #204's LOST bucket.
is(run_cl(q{my @a; eval '$a[2] =~ s/x/y/';   my $s  = scalar @a;
my @b; eval '$b[2] =~ tr/N/N/';               my $tc = scalar @b;
my @c; eval '$c[2] =~ tr/x/y/';               my $tm = scalar @c;
my @d; eval '$d[2] =~ /x/';                   my $m  = scalar @d;
my @e; eval '$e[2] =~ tr/x/y/r';              my $r  = scalar @e;
print "$s|$tc|$tm|$m|$r\n";
}), "3|0|3|0|0\n",
   'element vivification follows perl exactly: s/// and modifying tr/// create it, count-only tr, /r and m// do not');

is(run_cl(q{sub strip { $_[0] =~ s{/+$}{} }
my $p = "/a/b/";
strip($p);
print "$p\n";
}), "/a/b\n", 's/// through @_ — the two halves together (core File::Basename shape)');

# ------------------------------------- 3. the shim this deletes

is(run_cl(q{use File::Basename;
printf "%s|%s|%s\n", dirname("/a/b/c"), dirname("/a/b/c/"), basename("/a/b/c.txt", ".txt");
}), "/a/b|/a/b|c\n",
   'core File::Basename (no PCL shim) answers dirname correctly');

is(run_cl(q{use File::Basename;
my ($n,$p,$s) = fileparse("/a/b/c.txt", qr/\.[^.]*/);
print "$n|$p|$s\n";
}), "c|/a/b/|.txt\n", 'core File::Basename fileparse');

# ------------------------------------- 4. the fact does not leak

is(run_cl(q{sub w { $_[0] = "W" }
sub r { return "R" . $_[0] }
my $a = "a"; my $b = "b";
w($a);
my $out = r($b);
print "$a|$b|$out\n";
}), "W|b|Rb\n",
   'two subs in one file: only the writer aliases; the reader leaves its arg alone');

is(run_cl(q{sub w { $_[0] = "W" }
my @a = ("x");
w($a[0]);
print "$a[0]\n";
}), "W\n", 'an ELEMENT handed to a writing sub is aliased too (defelem, task #131)');

# ------------------------------------- 5. a VIVIFYING dereference is a write
#
# #7090 (s553g): `push @{ $_[0] }, 7`, `$_[0]{x} = 7`, a rvalue `$_[0]{k}` even,
# create the container IN the caller's undefined variable or element.  The scan
# took a dereference of $_[N] for a read, so the caller's variable stayed undef.
# Expected text probed under perl 5.40.3.  Rows 1-3 FAIL on 8d388332.
is(run_cl(q{sub i { push @{ $_[0] }, 7 } sub j { $_[0]{x} = 7 } sub k { $_[0][1] = 8 }
sub r { my $t = $_[0]{q} } sub l { $_ ->{m} = 1 for @_ } sub n { $_[0]{a}[1]{b}++ } sub h { @{ $_[0] }{qw(a b)} = (1, 2) }
my ($a, $b, $c, $d, $e, $f, $g); i($a); j($b); k($c); r($d); l($e, $f); n($g); my $z; h($z);
print join(",", map { ref } $a, $b, $c, $d, $e, $f, $g, $z), " @$a $b->{x} $c->[1] $f->{m} $g->{a}[1]{b} $z->{b}\n";
}), "ARRAY,HASH,ARRAY,HASH,HASH,HASH,HASH,HASH 7 7 8 1 1 2\n",
   '#7090 a vivifying dereference of $_[N] vivifies the caller\'s variable');

is(run_cl(q{sub i { push @{ $_[0] }, 7 } sub j { $_[0]{x} = 7 } sub nop { my $v = $_[0]; 1 }
my (%h, @a, %n); i($h{a}); i($h{a}); j($a[1]); nop($h{zz}); nop($n{q}); our $g; i($g); our %k; j($k{y});
print "@{$h{a}} $a[1]{x} ", scalar(@a), " ", join("+", sort keys %h), " ", scalar(keys %n), " @$g $k{y}{x}\n";
sub s1 { $_[0] = [1, 2] } my %m; s1($m{r}); print ref($m{r}), " $m{r}[1]\n";
}), "7 7 7 2 a 0 7 7\nARRAY 2\n",
   '#7090 ... and the caller\'s ELEMENT (a sub that only reads creates none); a reference stored through one stays a reference');

is(run_cl(q{sub j { $_[0]{k} = 1 } sub amp { &j } sub gox { goto &j } sub hand { j(@_) } sub O::m { $_[1]{k} = 1 }
my ($a, $b, $c, $d, $e, $f, $g); my $c1 = sub { $_[0]{k} = 1 }; my $o = bless [], "O"; my %h;
$c1->($a); &$c1($b); amp($c); gox($d); hand($e); $o->m($f); &j($g); $c1->($h{x}); amp($h{y}); $o->m($h{z});
print join(",", map { ref } $a, $b, $c, $d, $e, $f, $g, @h{qw(x y z)}), "\n";
}), join(",", ("HASH") x 10) . "\n",
   '#7090 ... through every call form: coderef, &$c, &name;, goto &sub, @_ handed on, method');

# The inverse: a dereference that cannot create the CALLER's container (a copy
# first, a method call, a call of the code) boxes nothing.
unlike(transpile('sub g { my ($h) = @_; $h->{x} = 1; } sub c { $_[0]->m; $_[0]->(1) } my $v = 1; my $w = $v + 1; g($v); c($w); print $v, $w;'),
       qr/make-p-box \d|\(p-my \$v/, '#7090 inverse: a copied argument, a method call and a code call stay raw');
