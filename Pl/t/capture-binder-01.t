#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# capture-binder-01.t -- the CAPTURE GATE and the PROMOTER ask the BINDER
# (s533d, parser program step 1c port 2; docs/binder-dual-run-s525.md §6
# item 2).
#
# A named sub is hoisted out of the `let`s that bind the file's lexicals, so
# the compiler must know which file lexicals a sub READS: those it promotes to
# a package cell (`_promote_captured`), and a capture it cannot promote
# refuses the file (`_check_sub_captures`, `_hoist_nested_sub`).  The question
# "does this sub read that lexical?" was a private scope walk with per-canon
# TEXT patterns (`_block_captures_name_0`); it is now
# `Pl::Binder::captures_name`, perl's pad model -- positional, so a `my`
# nested in a call's argument list shadows (#3802) and a `my` declared AFTER
# the sub is not visible in it (#3806, and the plain-sub twin of it) -- plus
# the STRING-EVAL fact: a literal text naming a lexical that some string eval
# can see counts as a read (`eval '$x'`, `my $c = '$q'; eval $c`, the text in
# one sub and the eval in another).  Rows 1 and 3-5 FAIL on the base 0f2db817
# (inverse-verified: the unneeded cell, or the refusal), and so does row 5b
# (#4462, the empty interpolation); row 2 passes there too (#3802 never
# changed a value, only the cell); rows 6-10 are the
# string-eval shapes the old text scan got right and the binder must keep;
# row 11 is the promoter's eval-pair test, which must keep the base's answer
# too; row 12 is rule 12.  Every expected text is perl 5.40.3's own output.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use lib "$RealBin/../..";
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;
plan tests => 20;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (a DROPPED statement fails the row, via PCLCore) and run.
sub run_cl {
    my ($code) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl " . write_pl($code));
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# ── 1-2. #3802: a `my $c` nested in a call's ARGUMENT LIST (`print(my $c =
#    ...)`, `ok(my $csv = ...)`, `open(my $l, ...)`) is the sub's own lexical
#    from the next statement on (op.c newSTATEOP -> intro_my), so the sub does
#    NOT capture the file's `$c`: no cell is minted for it and the sub carries
#    no :captures.  The base promoted it ($c__file__0, `:captures`).
my $c1 = <<'PL';
my $c = "outer";
sub p { my $f = shift; print(my $c = "inner$f"); print "\n"; for (1) { $c .= "+" } $c }
print p(1), "\n", $c, "\n";
my $r = p(2); print "$r $c\n";
PL
my $c1_cl = PCLCore::transpile("$pl2cl " . write_pl($c1));
ok($c1_cl !~ /\$c__file__/ && $c1_cl !~ /:captures/,
   '#3802: a `my` in a call\'s argument list shadows -- no cell, no :captures');
is(run_cl($c1), "inner1\ninner1+\nouter\ninner2\ninner2+ outer\n",
   '#3802: ... and the program answers as perl does');

# ── 3. #3806: a signature sub whose body names `@x` while the file's `my @x`
#    is declared AFTER the sub -- perl reads the GLOBAL @main::x.  The base
#    refused the file ("file lexical 'x' captured by sub g").
is(run_cl(<<'PL'), "g(1)[]\n", '#3806: a different-sigil `my` declared AFTER the sub is the global in it');
use feature "signatures";
sub g ($x) { "g($x)[@x]" }
my @x = (7, 8);
print g(1), "\n";
PL

# ── 4-5. #3806's plain-sub twin: no signature, a scalar, the global written
#    before the `my` -- the sub reads the global, never the later lexical, and
#    the lexical's `let` does not shadow the global for the sub.
is(run_cl(<<'PL'), "g:u\nx=5\n", 'a sub BEFORE the file `my $x` reads the global $x (undef)');
sub g { print "g:", (defined $x ? $x : 'u'), "\n" }
my $x = 5; g();
print "x=$x\n";
PL
is(run_cl(<<'PL'), "pre=3\ng:3\nx=5\n", '... and the global it reads keeps its value under the later lexical');
$x = 3;
sub g { print "g:", (defined $x ? $x : 'u'), "\n" }
print "pre=$x\n";
my $x = 5; g();
print "x=$x\n";
PL

# ── 5b. #4462: a file lexical interpolated in a sub's REGEX as `${x}[...]` /
#    `$x[...]` where perl reads the SCALAR and a character class (toke.c
#    intuit_more, Pl::InterpScan) IS a capture.  The old scan's own text
#    pattern took it for an element of @x, the cell was not promoted and the
#    interpolation was EMPTY (core Pod::Simple::RTF, File::Spec::Win32).
is(run_cl(<<'PL'), "see <foo\@bar> and x\n20\n", '#4462: a file lexical as `${x}[...]` / `$x[...]` in a sub\'s regex is captured');
my $id_re = qr/[a-z]+/;
sub m1 { my $s = shift; $s =~ s/(${id_re}[\$\@:]\S+)/<$1>/g; $s }
print m1("see foo\@bar and x"), "\n";
my $d = '[a-zA-Z]:';
sub abs1 { my $f = shift; $f =~ m{^$d[\\/]} ? 2 : 0 }
print abs1('C:\\x'), abs1('zz'), "\n";
PL

# ── 5c. #7641: the RENAME of such a lexical reaches the name inside the
#    pattern too (TokenUtils::interp_uses: the scanner says what `$D[` reads).  In
#    a module the promoted cell is `$D__file__N`; the fixer took `$D[\\/]` for
#    an element of @D and left the old name, so the pattern interpolated EMPTY
#    (File::Spec::Win32's rel2abs answered `\<cwd>\q\a`).  Both rows fail on
#    the base d77a1f3d6.
my $moddir = tempdir(CLEANUP => 1);
{
    open my $m, '>', "$moddir/PclClassy.pm" or die $!;
    print $m <<'PM';
package PclClassy; use strict;
my $D = '[A-Za-z]:'; my @D = (7, 8); my %D = (k => 'kk');
sub t {
  my $o = '';
  for my $s ('C:\\q', 'C:/q', 'C:xq', 'C::') {
    $o .= join('', map { $_ ? 1 : 0 } !!($s =~ m{^$D[\\/]}), !!($s =~ m{^$D[/]}), !!($s =~ m{^$D[\\]}),
                 !!($s =~ m{^$D[a-z]}), !!($s =~ m{^$D{2}}), !!($s =~ m{^${D}[\\/]})) . ' ';
  }
  (my $z = 'C:/q') =~ s{^$D[\\/]}{<$D[1]$D{k}>};
  (my $e = 'Q') =~ s{Q}{ 'C:/' =~ m!^$D[\\/]! ? "y$D[0]" : 'n' }e;
  my $q = qr/^$D[0]$/;
  return "$o$z $e @{[ 'C:/' =~ m!^$D[\\/]! ? 'in' : 'out' ]} " . ('7' =~ $q ? 1 : 0) . "\n";
}
1;
PM
    close $m;
}
is(run_cl("use lib '$moddir'; require PclClassy; print PclClassy::t();\n" . <<'PL'),
require File::Spec::Win32;
print File::Spec::Win32->rel2abs('a', 'C:\\q'), "\n";
PL
   "101001 110001 000100 000010 <8kk>q y7 in 1\nC:\\q\\a\n",
   '#7641: a module\'s file lexical before a character class or a quantifier is interpolated');
is(run_cl(<<'PL'), "110\n", '#7641: ... and in a package block beside a package array of its name');
{ package Foo; our @D = (1, 2); my $D = '[a-z]'; my $E = '[a-z]:';
  sub t { ('cx' =~ /$D[xy]/ ? 1 : 0) . ('c:/' =~ m{^$E[\\/]} ? 1 : 0) . ('c:q' =~ m{^$E[\\/]} ? 1 : 0) } }
print Foo::t(), "\n";
PL

# ── 6-10. THE STRING-EVAL FACT: a lexical that a string eval can see is read
#    by any literal text naming it, wherever the text sits.
is(run_cl(<<'PL'), "n=5\ng=6\n", "eval '\$n = \$o' / return eval '...' in a named sub");
my $o = 5; my $n;
sub f { eval '$n = $o' } f(); print "n=$n\n";
my $y = 3;
sub g { return eval '$y * 2' } print "g=", g(), "\n";
PL
is(run_cl(<<'PL'), "k=12\n", 'the text in a variable, the eval of the variable');
my $q = 4;
sub k { my $code = '$q * 3'; eval $code } print "k=", k(), "\n";
PL
is(run_cl(<<'PL'), "run=3\n", 'the text in one sub, the string eval in another');
my $w = 2;
sub src { '$w + 1' } sub run { eval $_[0] } print "run=", run(src()), "\n";
PL
is(run_cl(<<'PL'), "h=8\n", 'a string eval in an anon sub inside a named sub');
my $z = 7;
sub h { my $c = sub { eval '$z+1' }; $c->() } print "h=", h(), "\n";
PL
is(run_cl(<<'PL'), "2\n", 'closure.t:548: an anon sub returned by a named sub evals an outer lexical');
{
    $x = 1;
    my $x = 2;
    sub tmp { sub { eval '$x' } }
    my $a = tmp();
    undef &tmp;
    print $a->(), "\n";
}
PL

# ── 11. a block cell under a same-name FILE `my` declared AFTER the block
#    takes the per-site pair, so the global name after the block is untouched
#    (eval.t:151's shape; since #4461 every BLOCK-extent cell takes the pair,
#    row 14).
is(run_cl(<<'PL'), "in=ok 3 ev=ok 3\nbetween=u\nafter=file ev=file show=file\n", 'a block cell under a LATER same-name file `my` keeps out of the global name');
{
    my $got;
    sub rec { my $l = shift; if ($l < 3) { eval 'rec($l + 1)'; } else { $got = "ok $l" } }
    rec(0);
    print "in=$got ev=", eval('$got'), "\n";
}
print "between=", (defined $got ? $got : 'u'), "\n";
my $got = "file";
sub show { eval '$got' }
print "after=$got ev=", eval('$got'), " show=", show(), "\n";
PL

# ── 12. RULE 12: a block holding a token the binder has no record of (here:
#    one inserted after the build) DIES naming the question -- never a silent
#    "not captured".  Built in-process from a real binder.
{
    require Pl::VendorPPI;
    require Pl::Parser2;
    require Pl::Binder;
    my $src = "my \$q = 1; sub r { \$z = 1; }\n";
    my $doc = PPI::Document->new(\$src);
    my $b = Pl::Binder->new($doc)->bind;
    my $parser = bless { _binder => $b }, 'Pl::Parser2';
    my ($blk) = @{ $doc->find('PPI::Structure::Block') };
    my ($st) = $blk->schildren;
    $st->first_element->insert_before(PPI::Token::Symbol->new('$q'));
    my $err = eval { $parser->_block_captures_name($blk, 'q', undef); 1 } ? '' : $@;
    like($err, qr/^PCL internal: the binder holds no record of the block at line 1 \(no-record\) -- the capture question about 'q'/,
         'rule 12: the capture question dies on a block the binder does not fully hold');
}

# ── 14. #4461 (s537b): a promoted BLOCK lexical captured by a named sub, with a
#    string eval in the block, takes the per-site pair -- the alias wrote the
#    cell into the original-name global, where it outlived the block
#    (`between` printed the cell).  An eval that WRITES it, a nested block, a
#    recursion through the eval; the package variable after the block is
#    perl's undef.
is(run_cl(<<'PL'), "in=ok 3\nbetween=u\n5 6 6\nh=2 n=4\nu u\n", '#4461: a block cell with a later string eval stays out of the global name');
{
    my $got;
    sub rec { my $l = shift; if ($l < 3) { eval 'rec($l + 1)'; } else { $got = "ok $l" } }
    rec(0);
    print "in=$got\n";
}
print "between=", (defined $got ? $got : 'u'), "\n";
{ my $c = 5; sub f { eval '$c' } print f(), " "; eval '$c = 6'; print "$c ", f(), "\n"; }
{ my $x = 1; sub h { $x } { { eval '$x = 2' } } print "h=", h(), " "; }
{ my $n = 0; sub rr { my $l = shift; $n++; eval 'rr($l - 1)' if $l > 0; $n } print "n=", rr(3), "\n"; }
print defined($c) ? "def" : "u", " ", defined($n) ? "def" : "u", "\n";
PL

# ── 15. #4461 (s537b, s540): the same rule for a MULTI-name declaration --
#    `my ($r, $c);` lowered through _lower_decl_list's multi branch, which
#    emitted the global alias unconditionally until _eval_reach_promoted
#    became the one decision for both branches (predicted vs actual found it:
#    t/op/eval.t:419 was predicted and did not move).
is(run_cl(<<'PL'), "in=X\nwrote=1/7\nafter=pa/pc u\n", '#4461: a block cell of a multi-name my stays out of the global name');
our ($a1, $c) = ("pa", "pc");
{
    my ($r, $c);
    sub ctx { $c = 'X' }
    ctx();
    print "in=", eval('$c'), "\n";
}
{
    my ($a1, $k) = (1, 2);
    sub both { "$a1/$k" }
    eval '$k = 7';
    print "wrote=", both(), "\n";
}
print "after=$a1/$c ", (defined $k ? "def" : "u"), "\n";
PL

# ── s556h, #8622: a `use` / `no` line is a BEGIN block, so its arguments
#    capture as that block's body does.  BASE-FAIL.
is(run_cl(<<'PL'), "12 12\na,1\n4\n", '#8622: a file `my` captured in a `use` line\'s arguments is the file\'s variable');
BEGIN { package CapM; $INC{'CapM.pm'} = 1; our %c; sub import { $c{$_[1]} = $_[2] } sub go { $c{$_[0]}->() } }
my $d = 10; use CapM x => sub { $d++ }; CapM::go("x"); CapM::go("x"); print "$d ", eval('$d'), "\n";
my %h; use constant H => \%h; $h{a} = 1; print join(",", %{ +H }), "\n";
sub f { my $d = 3; use CapM y => sub { $d++ }; CapM::go("y"); print "$d\n" } f();
PL

# ── s556h, #8660: the same file refused whole ("file lexical 'seen' captured
#    by sub p"): the container is promoted and each string eval reads the one
#    its pad sees.  BASE-FAIL, both.
is(run_cl(<<'PL'), "12\n1\n1\n", '#8660: a file container declared again in another sub, with an `eval EXPR` in the file');
package Mf;
my %seen = (); sub p { ++$seen{$_[0]} } my $m = eval $Mf::V; sub w { my %seen; print ++$seen{a}, "\n" }
package main; print Mf::p("a"), Mf::p("a"), "\n"; Mf::w(); Mf::w();
PL
is(run_cl(<<'PL'), "a,7 8\nz,1\n1 2 3 4 3 1|1 2 3 4\n9\n", '#8660: ... the eval reads and writes the variable it sees, a hash and an array');
my %seen = (a => 5); sub p { ++$seen{$_[0]} } my $c = '$seen{a}++; join ",", %seen'; p("a"); print eval($c), " ", p("a"), "\n";
sub w { my %seen = (z => 1); my $c = 'join ",", %seen'; print eval($c), "\n" } w();
my @l = (1, 2); sub q1 { push @l, 3 } $c = 'push @l, 4; "@l $#l $l[0]"'; q1(); print eval($c), "|@l\n";
sub v { my @l = (9); my $c = '"@l"'; print eval($c), "\n" } v();
PL
