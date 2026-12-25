#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Transpile tests part 11 -- s543c, the verification batch (2026-11-21).
# Every row is the OWN REPRODUCER of a task the batch closed because it now
# agrees with perl, and that had no Pl/t row of its own: the fix came from an
# earlier change (named in each task's s543c block), so these rows are the
# guard that keeps it.  Rows are grouped by area, one program (= one SBCL
# launch) per group, and every row compares PCL against perl run on the same
# file at test time (no 5.40-only syntax: CI's perl is 5.38).
# NEW TESTS GO HERE -- the next transpile-test file after -10.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 40;

my $DIR = tempdir(CLEANUP => 1);

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(DIR => $DIR, SUFFIX => '.pl');
    binmode $fh;
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (PCLCore::transpile FAILS the row on a dropped statement) and run,
# from $DIR so the programs' relative files land there.
sub run_cl {
    my ($pl_file) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl $pl_file");
    my ($cl_fh, $cl_file) = tempfile(DIR => $DIR, SUFFIX => '.lisp');
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `cd $DIR && sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub both_agree {
    my ($code, $desc) = @_;
    my $pl_file = write_pl($code);
    my $perl = `cd $DIR && perl $pl_file 2>&1`;
    $perl =~ s/^\s*\n//gm;
    my $pcl = run_cl($pl_file);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- handles: #1425 print {$$fh}; #2780 a handle `my` embedded in an
#      expression survives a package block --------------------------------------
both_agree(<<'PL', '#1425 print {$$fh} / printf {$$fh} write; #2780 open my $fa survives { package O; }');
my $F = "t11-1425.out";
open(my $fh, ">", $F) or die; my $r = print {$$fh} "x\n"; close $fh;
open my $in, '<', $F or die; my $c = <$in>; close $in; unlink $F;
print "1 r=", (defined $r ? $r : "undef"), " file=[", ($c // ''), "]";
open(my $g, ">", $F) or die; my $r2 = printf {$$g} "%s\n", "y"; close $g;
open $in, '<', $F or die; $c = <$in>; close $in; unlink $F;
print "2 r=", ($r2 // 'undef'), " file=[", ($c // ''), "]";
open my $fa, "<", $0 or die;
{ package O; }
my $cc = 1;
print "3 [", (ref(\$fa) eq 'REF' || ref($fa) eq 'GLOB' ? "handle" : "lost"), "] ", (defined(scalar <$fa>) ? "reads" : "empty"), "\n";
PL

# ---- tie and local: #1483 a tied $_ fires FETCH / STORE for chop, a bare
#      filetest and a plain assignment; #2112 a `local` embedded in an
#      expression statement is restored at the end of its scope ----------------
both_agree(<<'PL', '#1483 tied $_ under chop / -x / assignment; #2112 an embedded local is restored');
package UnderScore;
sub TIESCALAR { bless \my $self, shift }
sub FETCH { die "read  \$_ forbidden\n" }
sub STORE { die "write \$_ forbidden\n" }
package main;
tie $_, 'UnderScore';
for my $t (['Reading', sub { print }], ['Matching', sub { my $x = /badness/ }], ['Concat', sub { $_ .= "a" }],
           ['Chop', sub { chop }], ['Filetest', sub { -x }], ['Assignment', sub { $_ = "Bad" }]) {
  eval { $t->[1]->() };
  printf "%-12s died=%d\n", $t->[0], ($@ ? 1 : 0);
}
untie $_;
our $r = "o"; sub rr { $r } my @s; (local $r = $_), push(@s, rr()) for 1..2; print "@s $r\n";
our $t = "o"; sub tt { $t } my @u; for (1..2) { (local $t = $_), push(@u, tt()); } print "@u $t\n";
PL

# ---- name resolution: #2195 an embedded `my` in a sub beside a later file
#      `my`; #2781 a file `my` masks an earlier `our` inside a named sub;
#      #3490 an embedded `my` is not visible later in its own statement;
#      #3610 "${e}[1]" in a sub is the scalar $e ---------------------------------
both_agree(<<'PL', '#2195 embedded my in a sub; #2781 our/my masking; #3490 own-statement my; #3610 "${e}[1]"');
sub op { open(my $h, "<", $0) or die; $h }
my $h = 5; print "1 ok $h\n";
sub cond { if ((my $g = 1) > 0) { return $g } } my $g = 7; print "2 g=$g ", cond(), "\n";
sub id { $_[0] } sub argm { id(my $k = 2); $k } my $k = 9; print "3 k=$k ", argm(), "\n";
our $x = "G";
my $x = "X";
sub f2 { "$x-" . $x }
print "4 ", f2(), "\n";
sub X::n { shift; $_ = "y" for @_; 1 }
for my $kk (1..2) { print "5 f ", X->n(my $t), " $kk ", ($t // ''), "\n" }
my $xx = 1; for (1..2) { my $l = (my $xx = $xx + 1); print "6 $l $xx\n" }
my $e = 1;
sub rf { return "${e}[1]" }
sub rh { return "${e}{k}" }
print "7 ", rf(), " ", rh(), " ${e}[1]\n";
PL

# ---- eval, construction, references: #1943 a string eval's last expression
#      takes the eval's context; #2540 `[ { g(@l) } ]` is ONE anon hash;
#      #3827 a ref-to-ref chain `$$$a` unwraps to the right level (the task
#      itself stays OPEN, narrowed to Data::Dumper's Purity rows, which still
#      differ; this row guards the half that agrees) -------------------------
both_agree(<<'PL', '#1943 scalar eval "%h{...}"; #2540 [ { g(@l) } ]; #3827 $$$a of a ref chain');
my %h = map { $_ => uc $_ } 'a'..'z';
print "1 ", scalar(eval "%h{'c','d','e'}"), " ", scalar(eval "\@h{'c','d','e'}"), "\n";
my $s = eval "(4,5,6)"; my @l = eval "(4,5,6)"; print "2 $s ", scalar(@l), "\n";
sub g { map { $_ => 1 } @_ }   my @gl = qw(a b);
print "3 ", scalar(@{ [ { g(@gl) } ] }), " ", ref([ { g(@gl) } ]->[0]), "\n";
use Scalar::Util qw(refaddr);
my $a = \\\\\'foo'; my $b = $$$a;
my @lv = ($a, $$a, $$$a, $$$$a);
print "4 ", join(" ", map { refaddr($lv[$_]) == refaddr($b) ? "L$_=b" : "L$_" } 0..3), "\n";
PL

# ---- #4302 a CR inside a string literal is a character of the program
#      (PPI's tokenizer used to rewrite CR LF / CR to LF): string-eval text
#      and a raw-CR source file ----------------------------------------------------
both_agree(<<'PL', '#4302 CR LF / CR inside quotes survive a string eval');
my $s = eval "'a\r\nb'";   my $t = eval "\"a\r\nb\""; my $v = eval "q{a\r\r\nb}"; my $w = eval "'c\rd'";
print join(" ", length($s), length($t), length($v), length($w), ($w =~ /\r/ ? "cr" : "nocr")), "\n";
PL
both_agree("my \$x = q{a\r\nb}; my \$y = \"c\rd\";\nprint length(\$x), \" \", length(\$y), \" \", (\$y =~ /\\r/ ? \"cr\" : \"nocr\"), \"\\n\";\n"
         . "my \@d = <DATA>; print scalar(\@d), \" \", (\$d[0] =~ /\\r\\n\\z/ ? \"crlf\" : \"lf\"), \"\\n\";\n__DATA__\nd1\r\nd2\n",
           '#4302 a raw CR in the SOURCE: q{} / "" literals and __DATA__ keep it');

# ---- modules: #1617 core File::Copy loads and copies; #2012 File::Temp's
#      tempdir(CLEANUP => 1) without a template ----------------------------------
both_agree(<<'PL', '#1617 core File::Copy: copy / move / cp');
require File::Copy;
print "loaded\n";
open my $o, '>', "t11-1617.src" or die; print $o "data\n"; close $o;
print "copy=", (File::Copy::copy("t11-1617.src", "t11-1617.dst") ? 1 : 0), "\n";
open my $i, '<', "t11-1617.dst" or die; print "dst=", scalar <$i>; close $i;
print "move=", (File::Copy::move("t11-1617.dst", "t11-1617.mv") ? 1 : 0), " exists=", (-e "t11-1617.mv" ? 1 : 0), "\n";
print "cp=", (File::Copy::cp("t11-1617.src", "t11-1617.cp") ? 1 : 0), "\n";
unlink "t11-1617.src", "t11-1617.mv", "t11-1617.cp";
PL
both_agree(<<'PL', '#2012 File::Temp tempdir(CLEANUP => 1) with no template');
use File::Temp qw(tempdir tempfile);
my $d = tempdir(CLEANUP => 1);
print "dir=", (-d $d ? "ok" : "FAIL"), " abs=", ($d =~ m{^/} ? 1 : 0), "\n";
my ($fh, $fn) = tempfile(DIR => $d); print "file=", (-f $fn ? "ok" : "FAIL"), "\n";
PL

# ==== s543e (2026-11-21): seven live silent wrongs, one guard group each ====

# ---- #1030 the %ENV value layer: an undef store keeps the element UNDEF
#      (defined 0, exists 1) while the child sees an empty variable; the
#      element CELL makes undef / s/// / chop / ++ / substr / \$ENV{K} /
#      foreach / @_ aliasing write the environment; a reference or a number
#      is stringified on store; #5105 grep over %ENV sees its pairs ----------
both_agree(<<'PL', '#1030 $ENV{K} = undef stays undef; lvalue uses of $ENV{K} write; #5105 grep %ENV');
no warnings;
sub st { my ($k, $t) = @_; my $v = $ENV{$k}; my $c = `printenv $k; echo "rc=\$?"`; $c =~ s/\n/|/g;
  print "$t d=", (defined $v ? 1 : 0), " e=", (exists $ENV{$k} ? 1 : 0), " v=[", ($v // 'U'), "] c=[$c]\n" }
$ENV{T11A} = undef; st('T11A', 1);
$ENV{T11B} = "x"; undef $ENV{T11B}; st('T11B', 2);
$ENV{T11C} = "o"; { local $ENV{T11C}; st('T11C', '3in') } st('T11C', '3out');
{ local $ENV{T11D} = undef; st('T11D', '4in') } st('T11D', '4out');
$ENV{T11E} = undef; delete $ENV{T11E}; st('T11E', 5);
$ENV{T11F} = 0; st('T11F', '6a'); $ENV{T11F} = ""; st('T11F', '6b'); $ENV{T11F} = 3.5; st('T11F', '6c');
my $ar = [1]; $ENV{T11G} = $ar; my $r = ($ENV{T11G} = $ar);
print "6d ref=[", ref($ENV{T11G}), "] same=", ($ENV{T11G} eq "$ar" ? 1 : 0), " aval-ref=[", ref($r), "]\n";
$ENV{T11H} = undef; my %c = %ENV; print "7 copy e=", (exists $c{T11H} ? 1 : 0), " d=", (defined $c{T11H} ? 1 : 0), "\n";
@ENV{qw(T11I T11J)} = (undef, 1); st('T11I', '8a'); st('T11J', '8b');
my $nu = grep { !defined } values %ENV; my $ne = 0; while (my ($k, $v) = each %ENV) { $ne++ if !defined $v }
print "9 undef values=$nu each=$ne\n";
my @k1 = keys %ENV; $ENV{T11J} = undef; my @k2 = keys %ENV; print "10 order kept=", ("@k1" eq "@k2" ? 1 : 0), "\n";
%ENV = (%ENV, T11K => undef); st('T11K', 11);
$ENV{T11L} = "abc"; $ENV{T11L} =~ s/b/B/; chop $ENV{T11L}; st('T11L', 12);
$ENV{T11M} = 5; $ENV{T11M}++; $ENV{T11M} += 2; st('T11M', 13);
$ENV{T11N} = "hello"; substr($ENV{T11N}, 0, 1) = "J"; st('T11N', 14);
my $q = \$ENV{T11O}; $$q = "viaref"; st('T11O', 15);
for my $e ($ENV{T11P}) { $e = "alias" } st('T11P', 16);
sub w { $_[0] = "arg" } w($ENV{T11Q}); st('T11Q', 17);
for (@ENV{qw(T11R)}) { $_ = "slice" } st('T11R', 18);
$ENV{T11S} = undef; $ENV{T11S} //= "dflt"; st('T11S', 19);
print "20 grep=", scalar(grep { $_ eq 'T11S' } %ENV), "\n";
undef %ENV; print "21 undef %ENV keys=", scalar(keys %ENV), " T11S=[", ($ENV{T11S} // 'U'), "]\n";
PL

# ---- #1039 an @array / %hash VALUE reaching a STRING operator is its COUNT
#      (string context is scalar context: %p-str-operand) -- a reference, a
#      blessed one, an overloaded one, an element holding one, "@a", join and
#      print @a are untouched ------------------------------------------------------
both_agree(<<'PL', '#1039 "count: " . @a is 3; lc / length / eq / x / .= of an array; refs still ARRAY(0x...)');
no warnings;
my @a = (7,8,9); our @p = (4,5); my $r = \@a; my %h = (a => 1, b => 2, c => 3); my $hr = {x => 1};
sub isref { $_[0] =~ /^(?:\w+=)?(ARRAY|HASH)\(0x[0-9a-f]+\)$/ ? "R$1" : "[$_[0]]" }
sub f { @a } sub g { return @a } sub h { my $x = 1; @a } sub t { $_[0] ? @a : @p } sub d { do { @a } }
print "1 ", @a . "", " ", "count: " . @a, " ", "n=" . @p, " ", "d=" . @$r, " ", "x=" . @{[1,2,3,4]}, " ", "r=" . $r->@*, "\n";
print "2 ", f() . "", " ", g() . "", " ", h() . "", " ", t(1) . "", " ", t(0) . "", " ", d() . "", "\n";
print "3 ", lc(f()), " ", length(f()), " ", (f() eq '3' ? "EQ" : "NE"), " ", length(@a), " ", uc @p, " ", quotemeta(@a), " ", ord(@a), " ", index(@a, "3"), " ", substr(@a, 0), "\n";
print "4 ", (@a eq '3' ? "EQ" : "NE"), " ", (@a lt '4' ? "LT" : "GE"), " ", (@a cmp '3'), " ", ('3' cmp @a), " ", (@a . @p), "\n";
my $s = "s"; $s .= @a; my @e = ("x"); $e[0] .= @a; my %k = (k => "y"); $k{k} .= @a; my $er = ["z"]; $er->[0] .= @a;
my $buf = ""; for (1..3) { $buf .= @a; $buf .= "-" } print "5 $s $e[0] $k{k} $er->[0] $buf ", @a x 2, " ", "-" x @a, "\n";
print "6 ", %h . "", " ", "h=" . %h, " ", "k=" . keys(%h), " ", "g=" . grep({ $_ > 7 } @a), " ", "m=" . map({ $_ } @a), " ", "x" . (1 ? @a : 0), "\n";
my @emp; print "7 [", @emp . "", "] ", (@a == 3 ? "num" : "bad"), " ", @a + 0, "\n";
my $o = bless [5,6], 'Obj'; { package OvS; use overload '""' => sub { "S" . scalar(@{$_[0]}) }, fallback => 1; } my $ov = bless [1,2,3], 'OvS';
my @aa = ([1,2], [3]); { package TA; sub TIEARRAY { bless [], shift } sub FETCHSIZE { 5 } sub FETCH { 1 } } tie my @t, 'TA';
print "8 ", isref("$r"), " ", isref($r . ""), " ", isref($r x 1), " ", isref($hr . ""), " ", isref($o . ""), " ", $ov . "", " ", lc($ov), " ", isref($aa[0] . ""), " ", @t . "", "\n";
print "9 ", @a, " ", "@a", " ", "$#a", " ", join("-", @a), " ", ($r eq $r ? "EQ" : "NE"), "\n";
PL

# ---- #3100 a ONE-index list slice of an EMPTY list is the empty list in list
#      context (one value for a non-empty one, undef past its end); #2766 a
#      list slice as a sub's tail / `return` value is its LAST element in
#      scalar context, never its count (one lowering: the slice context rule) --
both_agree(<<'PL', '#3100 my @x = (stat $missing)[7] is empty; #2766 sub g { (@_)[0,1] } in scalar context is 8');
no warnings;
my @e; my $f = "/nonexistent/t11-3100"; my @a = (5,6,7); sub empty { () } sub three { (1,2,3) } sub n { scalar @_ }
my @x = (@e)[-1]; my @y = (@e)[0]; my @z = ()[0]; my @w = (empty())[0]; my @v = (stat $f)[7];
my ($size) = (stat $f)[7]; my @o = (1)[1]; my @o2 = (1,2)[5]; my @m = (@e)[0,1];
print "1 ", join(" ", map { scalar @$_ } \@x, \@y, \@z, \@w, \@v, \@o, \@o2, \@m), " ", (defined $size ? "def" : "undef"), " ", ((stat $f)[7] ? "T" : "F"), "\n";
my %h = (a => (@e)[0], b => 2); my @p; push @p, (@e)[0]; push @p, (@a)[1]; push @p, (@a)[0, 2]; my @l = ((@e)[0], 1, (@a)[0]);
my $cnt = () = (@e)[0]; my $c = scalar((@e)[0]);
print "2 ", join(",", map { "$_=" . ($h{$_} // 'U') } sort keys %h), " [@p] [@l] $cnt ", (defined $c ? "def" : "undef"), " ", n((empty())[0]), " [", (@e)[0], "]\n";
sub r { return (@e)[0] } sub t { (@e)[0] } my @rl = r(); my $rs = r(); my @tl = t(); my $tsv = t();
for ((@a)[1]) { $_ .= "!" } my @mm = map { (@e)[0] } 1..3; my @tr = (three())[1]; my @sl = (@a)[1..2];
{ package TA; sub TIEARRAY { bless [], shift } sub FETCHSIZE { 0 } sub FETCH { "f" } } tie my @ta, 'TA'; my @tt = (@ta)[0];
print "3 ", scalar(@rl), " ", (defined $rs ? "def" : "undef"), " ", scalar(@tl), " ", (defined $tsv ? "def" : "undef"), " [@a] ", scalar(@mm), " [@tr] [@sl] ", scalar(@tt), "\n";
sub g  { (@_)[0, 1] }            my $s1 = g(7, 8, 9);  my @l1 = g(7, 8, 9);
sub h2 { return (@_)[1, 2] }     my $s2 = h2(7, 8, 9);
sub st { return (localtime(0))[5, 4] } my $s3 = st(); my @l3 = st();
sub f3 { (7, 8, 9) } sub fs { return (f3())[1, 0] } my $s7 = fs();
sub d1 { do { (@_)[0, 1] } } my $s8 = d1(4, 5, 6); sub i1 { if ($_[0]) { (@_)[1, 2] } else { () } } my $s9 = i1(1, 5, 6);
sub tn { return $_[0] ? (@_)[0, 1] : () } my $s10 = tn(3, 4, 5); sub ml { my $x = shift; (@_)[0, 1] } my $s11 = ml(0, 4, 5);
sub ar { my @q = @_; return @q[0, 1] } my $s5 = ar(7, 8, 9); my %hh = (a => 1, b => 2); sub hs { return @hh{qw(a b)} } my $s6 = hs();
print "4 $s1 [@l1] $s2 $s3 [@l3] $s7 $s8 $s9 $s10 $s11 $s5 $s6 ", scalar(g(1, 2, 3)), " ", g(1, 2, 3) + 0, " ", (g(0, 0) ? "T" : "F"), " ", g(4, 5, 6), "\n";
sub ee { (@_)[0, 1] } my $s12 = ee(); my @l12 = ee(); sub oo { (@_)[3] } my $s13 = oo(1); my @l13 = oo(1);
print "5 ", (defined $s12 ? "def" : "undef"), " ", scalar(@l12), " ", (defined $s13 ? "def" : "undef"), " ", scalar(@l13), "\n";
PL

# ---- #1955 a foreach list whose value is ONE reference -- a sub / method /
#      code-ref call, scalar(...), a do block, a ternary arm -- runs ONCE with
#      the reference (a BOX is one element); bare arrays, lists, explicit
#      derefs and several values are unchanged -----------------------------------
both_agree(<<'PL', '#1955 for (mk()) with sub mk { [1,2] } runs once with $_ the ARRAY ref');
no warnings;
sub mk { return [1,2] } sub mk2 { [3,4] } sub hr { {a=>1} } sub cr { sub { 1 } } sub lst { (1,2,3) } sub none { () }
sub wa { wantarray ? (5,6) : [7] } sub many { return ([1],[2]) } sub arr { my @q = (1,2); return @q }
{ package Obj; sub new { bless { items => [1,2,3] }, shift } sub items { @{$_[0]{items}} } sub list { $_[0]{items} } }
my $o = Obj->new; my $c = \&mk; my @a = (8,9); my $ar = [1,2,3]; my %h = (k => [1,2]);
my @r; sub out { print "$_[0] @r\n"; @r = () }
for (mk()) { push @r, ref($_) } out(1); for (mk(), mk()) { push @r, ref($_) } out(2); for (mk(), 1) { push @r, ref($_) || $_ } out(3);
for my $x (mk()) { push @r, ref($x) } out(4); for (@{ mk() }) { push @r, $_ } out(5); for ($o->items) { push @r, $_ } out(6);
for ($o->list) { push @r, ref($_) } out(7); for (Obj->new->list) { push @r, ref($_) } out(8); for (lst()) { push @r, $_ } out(9);
for (none()) { push @r, "x" } out(10); for (hr()) { push @r, ref($_) } out(11); for (cr()) { push @r, ref($_) } out(12);
for (wa()) { push @r, ref($_) || $_ } out(13); for (&$c()) { push @r, ref($_) } out(14); for ($c->()) { push @r, ref($_) } out(15);
for (\@a) { push @r, ref($_) } out(16); for (scalar(mk())) { push @r, ref($_) } out(17); push @r, ref($_) for mk(); out(18);
for (@a) { push @r, $_ } for (@a, @a) { push @r, $_ } out(19); for ($ar) { push @r, ref($_) } out(20);
for (many()) { push @r, ref($_) } for (arr()) { push @r, $_ } out(21); for (do { [5,6] }) { push @r, ref($_) } out(22);
for (1 ? mk() : ()) { push @r, ref($_) } out(23); for ($h{k}) { push @r, ref($_) } out(24);
print "25 ", join(",", map { ref($_) } mk()), " ", scalar(grep { ref } mk()), "\n";
PL

# ---- #750 a DEREFERENCED array / hash on a list-assignment LHS is GREEDY
#      (`@$r`, `@{EXPR}`, `$r->@*`, `%$h`, `%{EXPR}`, `$h->%*`): it absorbs
#      the rest and starves what follows; a scalar deref / an element stays one
#      slot; the odd trailing key of `%$h = LIST` is undef ----------------------
both_agree(<<'PL', '#750 ($x, @$r) = (1,2,3) fills @$r; deref hashes, starving, vivify, tie, list value');
no warnings;
sub hs { my $h = shift; join(",", map { "$_=" . ($h->{$_} // 'U') } sort keys %$h) }
my $r = []; my $x; my $hr = {}; my $y; my $z;
($x, @$r) = (1,2,3); print "1 x=$x r=[@$r] n=", scalar(@$r), "\n";
($y, %$hr) = (9, a=>1, b=>2); my @l = ((@{[]}) = (1,2)); print "2 y=$y h=[", hs($hr), "] ", scalar(@l), "\n";
$r = []; ($x, @$r, $z) = (1,2,3); print "3 x=$x r=[@$r] z=", ($z // 'U'), "\n";
$r = []; ($x, $r->@*) = (4,5,6); $hr = {}; ($y, $hr->%*) = (8, c => 3); print "4 [@$r] [", hs($hr), "]\n";
$r = [7]; (@$r) = (); my $s = [1]; my $q = [2]; (@$q, @$s) = (1,2); print "5 n=", scalar(@$r), " q=[@$q] s=[@$s]\n";
$hr = {}; (%$hr) = (a=>1, b=>2, 'c'); my $h2 = {}; %$h2 = (d => 1, 'e'); print "6 [", hs($hr), "] [", hs($h2), "]\n";
my $o = {}; sub f { (5,6,7) } ($x, @{$o->{list}}) = f(); $r = []; (undef, @$r) = (1,2,3); print "7 x=$x list=[@{$o->{list}}] [@$r]\n";
$r = [1,2,3]; my $n = (($x, @$r) = (4,5)); $q = []; my @v = (($x, @$q) = (4,5,6)); print "8 n=$n r=[@$r] v=[@v]\n";
my $u; ($x, @$u) = (1,2); my $uh; ($x, %$uh) = (1, k => 'v'); print "9 ", ref($u), " [@$u] ", ref($uh), " [", hs($uh), "]\n";
$r = [1,2,3]; ($x, @$r) = @$r; my $sc = \my $t; ($x, $$sc) = (1,2,3); my $e = [0]; ($x, $e->[0]) = (1,2,3); print "10 x=$x r=[@$r] t=$t [@$e]\n";
{ package TA; sub TIEARRAY { bless { a => [] }, shift } sub FETCHSIZE { scalar @{$_[0]{a}} } sub FETCH { $_[0]{a}[$_[1]] }
  sub STORE { push @main::log, "S$_[1]"; $_[0]{a}[$_[1]] = $_[2] } sub CLEAR { push @main::log, "C"; @{$_[0]{a}} = () } sub EXTEND { push @main::log, "E$_[1]" }
  sub STORESIZE { push @main::log, "Z$_[1]" } }
our @log; tie my @ta, 'TA'; my $tr = \@ta; ($x, @$tr) = (1, 2, 3); print "11 [@ta] log=@log\n";
$r = []; for (($x, @$r) = (7,8)) { $_ .= "!" } my $cnt = () = (($x, @$q) = (1,2,3)); $r = [9]; $hr = {q => 1}; (@$r, %$hr) = (1,2);
print "12 $x $cnt [@$r] [", hs($hr), "]\n";
PL

# ==== s543j (2026-11-22) ====

# ---- #5210 `local %ENV` keeps the environment's magic: a child process
#      started inside the scope sees the localized environment (a bare
#      `local %ENV` an empty one), the old one comes back at the exit -- also
#      by die, and with the #1030 undef marks; `local $ENV{K}` unchanged ----
both_agree(<<'PL', '#5210 local %ENV reaches a child process and is restored at the scope exit');
no warnings;
$ENV{T11A} = "outer"; $ENV{T11U} = undef; my $c = 1;
sub sh { my $o = `/bin/sh -c 'echo "[\$T11A][\$T11B]"'`; chomp $o; $o }
{ local %ENV = (T11B => "inner"); print "1 ", sh(), " ", ($ENV{T11A} // 'U'), "\n"; }
{ local %ENV = (%ENV, T11B => "b"); delete $ENV{T11A}; print "2 ", sh(), "\n"; }
{ local %ENV; $ENV{T11B} = "x"; print "3 ", sh(), " ", scalar(keys %ENV), "\n"; }
sub f { local %ENV = (T11B => $_[0]); sh() } print "4 ", f("p"), f("q"), "\n";
eval { local %ENV = (T11B => "d"); die "x\n" }; print "5 ", sh(), "\n";
{ local %ENV = (T11B => "m") if $c; print "6 ", sh(), "\n"; }
{ local $ENV{T11A} = "e"; print "7 ", sh(), "\n"; }
print "8 ", sh(), " ", (defined $ENV{T11U} ? "D" : "U"), (exists $ENV{T11U} ? "E" : "N"), "\n";
PL

# ==== s550c (2026-12-12): files that do not transpile (#6154) ====

# ---- #6154 face 1: a constant data table past the 64k run-form cap (2,400
#      pairs, nested [..] / {..} values) was refused at transpile; it is DATA
#      now -- (p-const-tree (quote SPEC)) -- built fresh, the same values ------
{
  my $tbl = "use strict;\nmy %t = (\n"
    . join('', map { "  k$_ => " . ($_ % 50 ? "'value number $_'" : "[$_, 'x', { n => $_ }]") . ",\n" } 1 .. 2400)
    . ");\nmy \@k = sort keys %t; print scalar(\@k), \" \$t{k7} \$t{k2350}[2]{n} \", ref(\$t{k50}), \"\\n\";\n"
    . "\$t{k50}[0]++; my %u = (k50 => [50, 'x']); print \"\$t{k50}[0] \$u{k50}[0]\\n\";\n";
  both_agree($tbl, '#6154 face 1: a 2,400-pair constant table past the 64k cap runs (DATA)');
}

# ---- #6154 face 3: 64 `eval { LIST = f() }` in ONE file-level lexical scope
#      (a 5k-char file) exhausted the 1 GB compiler heap -- the non-local exits
#      are what bound the compile; past $NLX_MAX the scope's `my` is promoted --
{
  my $ev = "use strict;\nsub f { return (1 .. 8) }\nmy (\$v1, \$v2, \$v3, \$v4, \$v5, \$v6, \$v7, \$v8);\nmy \$ok = 0;\n"
    . join('', map { "eval { (\$v1, \$v2, \$v3, \$v4, \$v5, \$v6, \$v7, \$v8) = f() };\n\$ok++ if \$v8 == 8;\n" } 1 .. 64)
    . "eval { die \"x\\n\" }; print \"ok \$ok \$\@\";\n";
  both_agree($ev, '#6154 face 3: 64 evals in one file-level scope compile and run');
}

# ---- #6154 face 2: ONE sub body of 180 unrolled rounds (151k chars emitted)
#      exhausted the heap at the default policy; it compiles at the cheap
#      policy now.  Run under `ulimit -v` (the floor: never a heap abort), and
#      TIMED relative to the same pipeline on 60 rounds in this run (the
#      transpile is linear: 3x expected, 4.5x + 2 s allowed) ------------------
{
  my $gen = sub {
    my ($n) = @_;
    my @v = map { "\$$_" } qw(a b c d e f g h);
    my $rot = sub { my ($x, $k) = @_; "((($x >> $k) | ($x << " . (32 - $k) . ")) & 0xffffffff)" };
    my $sig = sub { my ($x, @k) = @_; "(" . join(" ^ ", map { $rot->($x, $_) } @k) . ")" };
    my $s = "sub mix {\n  my (\$a, \$b, \$c, \$d, \$e, \$f, \$g, \$h) = (1 .. 8);\n  my (\$t, \$i) = (0, 0);\n";
    for my $i (0 .. $n - 1) {
      my @r = map { $v[($_ - $i) % 8] } 0 .. 7;
      $s .= "  \$t = ($r[7] + " . $sig->($r[4], 6, 11, 25) . " + (($r[4] & $r[5]) ^ ((~$r[4]) & $r[6] & 0xffffffff)) + \$i++) & 0xffffffff; "
          . "$r[7] = (\$t + " . $sig->($r[0], 2, 13, 22) . " + (($r[0] & $r[1]) | ($r[2] & ($r[0] | $r[1])))) & 0xffffffff; $r[3] = ($r[3] + \$t) & 0xffffffff;\n";
    }
    return $s . "  return (\$a ^ \$e) & 0xffff;\n}\nprint mix(), \"\\n\";\n";
  };
  my $timed = sub {
    my ($n) = @_;
    my $pl = write_pl($gen->($n));
    my $perl = `perl $pl 2>&1`;
    my $t0 = time;
    my $cl = PCLCore::transpile("$pl2cl $pl");
    my ($fh, $clf) = tempfile(DIR => $DIR, SUFFIX => '.lisp');
    print $fh $cl; close $fh;
    my $out = `sh -c 'ulimit -v 3000000; cd $DIR && sbcl @sbcl_rt --load $clf' 2>&1`;
    my $dt = time - $t0;
    $out =~ s/^;.*\n//gm; $out =~ s/^PCL Runtime loaded\n//gm; $out =~ s/^\s*\n//gm;
    return ($out, $perl, $dt);
  };
  require Time::HiRes; Time::HiRes->import('time');
  my (undef, undef, $t_small) = $timed->(60);
  my ($out, $perl, $t_big) = $timed->(180);
  ok($out eq $perl && $t_big <= 4.5 * $t_small + 2,
     sprintf('#6154 face 2: a 180-round sub body compiles under ulimit -v and runs as perl (%s); %.1f s vs %.1f s for 60 rounds',
             $perl =~ s/\n//r, $t_big, $t_small))
    or diag("pcl: $out");
}

# ---- #6153: 100 nested autovivifying stores through ONE `my` scalar in one
#      sub exhausted the compiler heap (863 MB, then the abort; 80 stores were
#      599 MB): %p-viv-root's raw-slot arm was inline at every store, and
#      SBCL's constraint propagation over its tests and assignments is
#      quadratic.  The cold half is out of line now (%p-viv-root-slow) --
#      the warm read path of #1241 unchanged ----------------------------------
{
  my @c = qw(Brazil Canada USA);
  my $viv = "sub init_data {\n    my \$data;\n"
    . join('', map { sprintf "    \$data->{%s}{K%03d} = [%d => \"N%d\"];\n", $c[$_ % 3], $_, $_ % 2, $_ } 1 .. 100)
    . "    \$data;\n}\nmy \$d = init_data();\n"
    . "print join(',', map { scalar keys %{\$d->{\$_}} } sort keys %\$d), \" \$d->{USA}{K002}[1]\\n\";\n";
  both_agree($viv, '#6153: 100 nested autovivifying stores through one my scalar compile and run');
}

# ---- #6154 face 1b: a `{ package X; ... }` block whose nested bare block
#      holds two 70-row operator tables of anonymous subs (Text-Template-
#      Compact's shape) lowered to ONE 74.6k-char form and the unit was
#      refused.  The gate's refusal now makes a second attempt that splits the
#      bare block -- its `my`s promoted, each statement a form of its own ----
{
  my $rows = join '', map {
    $_ % 9 == 0 ? "      [],\n"
    : "      ['Lm', 'op$_', 2, sub { my (\$x, \$y) = \@_; return \$dataset->{v}{\$x} + $_ * (\$y // 0) }, 'end$_'],\n"
  } 1 .. 70;
  my $ttc = "use strict;\nuse warnings;\n{\n  package Calc::Parser;\n  our \@Ops;\n  our %Ops;\n"
    . "  our \$dataset = { v => { a => 3 } };\n  our \$re;\n  {\n    my \$prio = 0;\n"
    . "    for (\n$rows    ) {\n      if (!\@\$_) { \$prio++; next }\n"
    . "      my (\$type, \$key, \$argc, \$code, \$close) = \@\$_;\n"
    . "      my \$op = { type => \$type, key => \$key, prio => \$prio, code => \$code, close => \$close };\n"
    . "      push \@Ops, \$op;\n      \$Ops{\$key} = \$op;\n    }\n"
    . "    for (\n$rows    ) {\n      if (!\@\$_) { next }\n"
    . "      \$Ops{\"u\$_->[1]\"} = { key => \"u\$_->[1]\", prio => \$prio + 1, code => \$_->[3] };\n    }\n"
    . "    my %c;\n    for (map { \$_->{key} } \@Ops) { \$c{\$_} = 1 }\n"
    . "    sub to_re { my (\$m) = \@_; my \$s = join '|', map { quotemeta } sort keys %\$m; return \$s }\n"
    . "    my \$a = to_re(\\%c);\n    \$re = qr/\$a/;\n  }\n  sub count { return scalar \@Ops }\n}\n"
    . "my \$op = \$Calc::Parser::Ops{op10};\n"
    . "print Calc::Parser::count(), \" \$op->{prio} \", \$op->{code}->('a', 2), ' ', \$Calc::Parser::Ops{uop11}{prio}, ' ', ('op5' =~ \$Calc::Parser::re ? 1 : 0), \"\\n\";\n";
  both_agree($ttc, '#6154 face 1b: an oversized bare block in a package block is split on the second attempt');
}

# ---- #6642 (s555k): ONE string-eval'd constructor of 30 checked attributes,
#      each a `local`, an `eval {}` and a `local @_` inside two comma-tailed
#      `do` blocks (what an accessor generator writes), exhausted the heap: the
#      comma tails were emitted twice per level (#6883), and each eval / local
#      put its non-local exits into the one big sub.  Now each operand is
#      emitted once and the two bodies are local functions a runtime frame
#      calls: 45 attributes compile in 48 MB of live heap, where 20 took 500 --
{
  my $n = 30;
  my $ctor = join ",\n", map { my $a = "a$_"; <<"ATTR" } 1 .. $n;
(exists \$args->{"$a"} and (\$new->{"$a"} = scalar do { my \$value = \$args->{"$a"};
  (do {
    local \$Gen::Cur = { name => "$a" };
    (my \$err), (my \$old = \$\@);
    (eval { (\$\@ = \$old), (do { local \@_ = (\$value); BEGIN { \$^H = 2018 }
         defined \$_[0] and ref(\$_[0]) eq 'ARRAY' and die "\$Gen::Cur->{name} is a list\\n" }), 1 }
     or \$err = "check failed: " . \$\@);
    (\$\@ = \$old), (defined \$err and die \$err);
  }), \$value }))
ATTR
  both_agree("use strict;\neval <<'EOT' or die \$\@;\n{ package Gen; our \$Cur = 'none';\n"
    . "sub new { my \$class = shift; my \$args = {\@_}; my \$new = bless {}, \$class;\n$ctor;\n  return \$new }\n}\n1;\nEOT\n"
    . "my \$o = Gen->new(map { (\"a\$_\" => \$_ * 2) } 1 .. $n); print scalar(keys %\$o), \" \$o->{a1} \$o->{a$n}\\n\";\n"
    . "print eval { Gen->new(a$n => []); 1 } ? 'lived' : \$\@, \"\$Gen::Cur\\n\";\n",
    "#6642: a string-eval'd constructor of $n checked attributes compiles and runs");
  # the ANONYMOUS twin (what a sub generator hands out): refused by the
  # run-form cap while the comma tails stood twice
  both_agree("use strict;\nour \$Cur = 'none'; my \$new = eval <<'EOT' or die \$\@;\npackage Gen; our \$Cur = 'none';\n"
    . "sub { my \$class = shift; my \$args = {\@_}; my \$new = bless {}, \$class;\n$ctor;\n  return \$new }\nEOT\n"
    . "my \$o = \$new->('Gen', map { (\"a\$_\" => \$_ * 2) } 1 .. $n); print ref \$o, ' ', scalar(keys %\$o), \" \$o->{a1} \$o->{a$n}\\n\";\n"
    . "print eval { \$new->('Gen', a$n => []); 1 } ? 'lived' : \$\@, \"\$Gen::Cur\\n\";\n",
    "#6642: ... and as an anonymous sub");
}

# ---- #6642: a file's top level of 20 eval blocks under one `my`, a loop exit,
#      a closure and a `local` among them: the lifted RUN form --------------------
both_agree("use strict; our \$G = 'g'; my \$n = 0; my \@c;\n"
  . join('', map { "for my \$i ($_ .. $_ + 2) { local \$G = \"l\$i\"; eval { \$n += \$i; next if \$i % 3 == 0; push \@c, sub { \$n . \$G . \$i }; die \"odd \$i\\n\" if \$i % 2; 1 } or print \"\$G: \$\@\"; }\n" } 1 .. 20)
  . "print \"\$n \$G \", scalar(\@c), ' ', \$c[3]->(), \"\\n\";\n",
  '#6642: 40 eval / local scopes at file level under one `my`, out of line, as perl');

# ---- #6642 / #6883: what the two rewrites must keep -- every operand of a
#      comma tail once, in order, in each context; every exit of an eval or
#      local body that is a function now: return, next / last out of it, a die
#      through both, a write to an outer raw counter, a closure made inside --
both_agree(<<'PL', '#6642 #6883: comma tails by context, and every exit out of an eval / local body');
no warnings; our ($g, @log) = ('G'); my @arr = (7, 8, 9);
sub n { push @log, $_[0] . (wantarray ? 'L' : defined wantarray ? 'S' : 'V'); $_[0] }
sub two { n(1), n(2) } sub nest { do { n(1), do { n(2), do { n(3), n(4) } } } } sub arr { n(1), @arr }
sub side { my $i = 1; $i, $i++, $i } sub ev { eval { n(5), n(6) } } sub evdie { n(0), eval { n(5), die "x\n" } } sub al { $g, $arr[0] }
for my $n (qw(two nest arr side ev evdie)) { my $f = \&$n; @log = (); my @l = $f->(); my $a = "@log"; @log = (); my $s = $f->(); my $b = "@log"; @log = (); $f->(); print "$n: @l / ", $s // 'undef', " <$a> <$b> <@log>\n" }
$_ .= '!' for al(); print "$g $arr[0]\n";
sub show { $g } my ($cnt, $sum, @c) = (0, 0);
for my $i (1 .. 8) { local $g = "l$i"; next if $i == 2; eval { $cnt++; $sum += $i; next if $i == 4; last if $i == 7; push @c, sub { "$i:$g:" . $sum++ }; die "d$i\n" if $i == 5; 1 } or print "caught $@" } continue { print show(), ' ' }
print "| $g $cnt $sum ", join(' ', map { $_->() } @c), "\n";
sub ret { local $g = 'r'; return (show(), 1, 2) if $_[0]; my @r = eval { return (3, 4); 5 }; (show(), @r) } print join(',', ret(1), ret(0), scalar(ret(1))), " $g\n";
sub thru { local $g = 'inner'; eval { local $g = 'deep'; die { at => show() } }; ($@->{at}, show()) } print join(',', thru()), " $g\n";
OUT: for my $x (1 .. 3) { for my $y (1 .. 3) { eval { local $g = "$x$y"; next OUT if $y == 2 }; print show(), "$x$y " } } print "$g\n";
eval { local $g = 'gone'; undef *g if 0; die "end\n" }; print "$g $@"; sub rec { my $n = shift; local $g = $n; $n ? eval { rec($n - 1) + 1 } : 0 } print rec(300), " $g\n";
PL

# ==== s551d (2026-12-13): the file of 88 small statements (#5799) ====

# ---- #5799: a file-level `my @r;` then 88 one-line statements
#      `@a = ...; @r = eval { (EXPR) }; print "NN ", join("|", ...), "\n";`
#      (the s543ag review probe's shape, ~15k chars) printed NOTHING and died
#      `Heap exhausted during garbage collection` (1 GB): all 88 eval blocks
#      and print-map lambdas were ONE `p-let` form.  It is #6154 face 3's
#      mechanism (environment TNs, quadratic in the non-local exits); s550c's
#      promotion past 40 eval blocks reaches it (measured s551d: the same file
#      with the promotion switched off exhausts the heap, 0 rows; with it,
#      88 rows at 95 MB peak).  The row's file is generated from that probe's
#      own expressions (the environment-free ones, cycled to 88); TIMED
#      relative to the same pipeline on 44 rows in this run (linear: 2x
#      expected, 3x + perl's time allowed) -------------------------------------
{
  my @e = ('length $s > 2', 'length $s . "de"', 'length $s x 2', 'length $s || 0',
    'length $s == 3 ? "three" : "no"', 'uc $s . "y"', 'lc $t cmp lc $s',
    'lc $t eq lc "abcde" ? "same" : "diff"', 'ucfirst lc $t . "FG"', 'ref $r eq "ARRAY"',
    'ref $r || "none"', 'ref \$x eq "SCALAR", ref []', 'defined $u && $x', 'defined $u // 5',
    'defined $x ? "def" : "undef"', '!defined $u, not defined $x',
    'exists $h{a} ? 1 : 0, exists $h{zz} || "no"', 'delete $h{b} || 5', 'int $x / 2',
    'abs $y - 5', 'sqrt $y * 8', 'hex "ff" + 1', 'oct "10" . "0"', 'oct "0x1f" & 15',
    'ord $s + 1', 'chr ord "a" + 1', 'chr 65 . ""', 'shift @a || "def"',
    'shift(@a) + shift @a', 'pop @a // 9, scalar @a', 'scalar @a + 1',
    'scalar reverse "abc", "def"', 'two(), two(1), two(0, undef)', 'first_lc("QQ") . uc "z"',
    'cnt(lc "A", uc "b"), cnt(map lc, "A", "B")', 'join ",", map lc, "A", "B"',
    'join ",", map { uc } "a", "b"', 'join ",", grep defined, 1, undef, 2',
    'join ",", map chr, 65, 66', 'join ",", sort { length $a <=> length $b } "ccc", "a", "bb"',
    'join "-", 1, 2 . 3', 'sprintf "%s/%s", lc "A", uc "b" . "c"', '"a" x length "abc", "z"',
    'quotemeta "a.b" . "c"');
  my $gen = sub {
    my ($n) = @_;
    my $src = "no warnings; no strict;\n"
      . "our (\$s, \$t, \$x, \$y, \$u, \@a, %h, \$r) = (\"abc\", \"ABCDE\", 7, 2, undef);\n"
      . "\@a = (5, 0, 3); %h = (a => 1, b => 0); \$r = [1, 2];\n"
      . "sub two { (shift || 3) + (shift // 4) }\nsub first_lc { lc shift }\nsub cnt { scalar \@_ }\nmy \@r;\n";
    for my $i (1 .. $n) {
      $src .= sprintf "\@a = (5, 0, 3); %%h = (a => 1, b => 0); \$s = \"abc\"; \@r = eval { (%s) }; "
        . "print \"%02d \", (\$@ ? \"DIED\" : join(\"|\", map { defined \$_ ? \$_ : \"undef\" } \@r)), \"\\n\";\n",
        $e[($i - 1) % @e], $i;
    }
    return $src;
  };
  require Time::HiRes;
  my $timed = sub {
    my ($n) = @_;
    my $pl = write_pl($gen->($n));
    my $p0 = Time::HiRes::time();
    my $perl = `cd $DIR && perl $pl 2>&1`;
    my $pdt = Time::HiRes::time() - $p0;
    my $t0 = Time::HiRes::time();
    my $out = run_cl($pl);
    return ($out, $perl, Time::HiRes::time() - $t0, $pdt);
  };
  my (undef, undef, $t44) = $timed->(44);
  my ($out, $perl, $t88, $p88) = $timed->(88);
  my $rows = () = $out =~ /^\d\d /mg;
  ok($out eq $perl && $rows == 88 && $t88 <= 8 * $p88 + 3 * $t44 + 0.5,
     sprintf('#5799: 88 `@r = eval { (EXPR) }; print ...` statements after a file-level my run as perl (%d rows); %.1f s vs %.1f s for 44 rows',
             $rows, $t88, $t44))
    or diag("pcl: " . substr($out, 0, 600));
}

# ---- s555t (the task sweep, 2026-12-25): the own reproducers of tasks that
#      agree with perl now and had no row (#286 #476 #147 #5705 #5741 #5800
#      #5811 #830 #6307) ------------------------------------------------------
both_agree(<<'PL', '#286 f {$k, $v} / f {%h} pass one hash; #476 -NAME of a BEGIN-installed sub calls it; #147 [] // 0 in a $ slot keeps the reference');
sub f { print scalar(@_), ":", join(",", map { ref($_) || $_ } @_), "\n" }
my ($k, $v) = ("a", 1); my %h = (b => 2);
f {$k, $v}; f {%h}; f {a => 5}; f {};
my @o; for my $r ({5, 6}, {7, 8}) { push @o, ref($r) } print "@o\n";
BEGIN { no strict 'refs'; *{"main::baz"} = sub { 6 } }
sub foo {8} sub foo5 {5}
print "neg ", -baz, " ", -foo, " ", "a" x 2 . -foo5, " ", length("zz")-foo, " ", -nosuch, "\n";
sub proto3 ($$@) { print ref($_[0]) || $_[0], " ", scalar(@_), "\n" }
sub plain3 { print ref($_[0]) || $_[0], " ", scalar(@_), "\n" }
my $n;
proto3([] // 0, "x", "y"); proto3({} // 0, "x", "y"); plain3([] // 0, "x", "y");
proto3($n // "dflt", "x"); proto3(1 + 2, "x"); proto3 [] // 0, "x";
proto3([] || 0, "x"); proto3(sub {1} // 0, 2);
PL
both_agree(<<'PL', '#5705 a map body whose value is a parenthesised list of calls counts 4; #5741 foreach over ($a || $b) aliases the chosen variable; #5800 local $a[0] of a reference restores it; #5811 chomp / chop of a hash');
sub two { (1, 2) }
my $n = map { 0 ? 1 : (two(), two()) } 1; print "$n\n";
$n = map { (two(), two()) } 1; print "$n\n";
$n = () = map { 0 ? 1 : (two(), two()) } 1; print "$n\n";
my ($c, $d) = (0, 2);
for ($c || $d) { $_ = 9 } print "$c $d\n";
($c, $d) = (undef, 2); for ($c // $d) { $_ = 9 } print "$d\n";
($c, $d) = (1, 2); for ($c && $d) { $_ = 9 } print "$c $d\n";
($c, $d) = (1, 2); for ($c || $d) { $_ = 9 } print "$c $d\n";
our (@ga, $x); $x = 1;
sub t1 { local @ga = (\$x); { local $ga[0] = "tmp"; } ref $ga[0] }
sub t4 { local @ga = ([1]); my $k = $ga[0]; { local $ga[0] = "tmp"; } ref $ga[0] }
sub t3 { @ga = (\$x); my $k = $ga[0]; { local $ga[0] = "tmp"; } ref $ga[0] }
print join("|", t1(), t4(), t3()), "\n";
my %h = (k => "v\n", j => "w\n"); my $r = chomp(%h); print "$r [$h{k}][$h{j}]\n";
my %g = (k => "v\n", j => "w\n"); $r = chomp %g; print "$r [$g{k}][$g{j}]\n";
my %e = (a => "xy"); chop %e; print "$e{a}\n";
PL
both_agree(<<'PL', '#830 glob: a backslash quotes the next metacharacter, an all-quoted pattern is a literal; #6307 weaken($h{k} = REF-TO-CONSTANT) marks the element');
mkdir "t11gd" or die; chdir "t11gd" or die;
for my $n ('gx*wild.dat', 'gx?q.dat', 'gx[a]b.dat', 'gx\back.dat') { open my $f, ">", $n or die; close $f }
print join("|", glob($_)), "\n"
  for "gx\\?q.dat", "gx\\*wild.dat", "gx\\[a\\]b.dat", "gx\\\\*", "no\\?such.dat";
unlink glob("gx*"); chdir ".."; rmdir "t11gd";
use Scalar::Util qw(weaken isweak);
sub mk_ref { \ 'yay' }
my $s = {}; my $r = {};
weaken($s->{a} = $r); weaken($s->{b} = mk_ref()); my $v = mk_ref(); weaken($s->{c} = $v);
print join(",", map { isweak($s->{$_}) ? 1 : 0 } qw(a b c)), "\n";
PL

# s555b: what a builtin answers when it fails or is given nothing (the table
# tools/closed-set/builtins-returns.tsv).
both_agree(<<'PL', 'a refused or empty operand: log <= 0 dies (#7907), srand / study / chop (#7908), gmtime out of range is () (#7905), bless REF, @list (#7910)');
$SIG{__WARN__} = sub { };
sub t { my ($l, $c) = @_; my $v = eval { $c->() }; my $x = $@; $x =~ s/ at .*//s; my @r = eval { $c->() }; print "$l ", $x || (defined $v ? "[$v]" : "undef"), " ", scalar(@r), "\n" }
for my $n (0, -1, -1.5, "-inf", 1) { t("log $n", sub { log $n }); t("sqrt $n", sub { sqrt $n }) }
for my $n (0, undef, "", "abc", 5, -1, 1.5, "1e3", 1e3, 1e30, ".5") { t("srand " . ($_ // "U"), sub { srand $n }) }
srand 1; print int(rand 1000), "\n"; my (@e, %e, $u); my ($s, $num, $w) = ("abc", 5, "a\x{100}");
print join("|", map { "[$_]" } scalar(study $s), scalar(study $num), scalar(study $w), scalar(study $u), scalar(study "")), "\n";
t("chop e", sub { chop(@e) }); t("chop h", sub { chop(%e) }); t("chop u", sub { my $z; chop $z }); t("chop x,e", sub { my $z = "xy"; chop($z, @e) }); t("chop l", sub { my @l = ("ab", "cd"); chop @l });
for my $n ("nan", 1e30, -1e30) { t("gmtime $n", sub { gmtime $n }); t("localtime $n", sub { localtime $n }) }
print +(my @t = gmtime "nan") ? "true\n" : "false\n";
my @f = ("Foo", "HASH"); my %q = (1, 2); t("bless a", sub { ref bless [], @f }); t("bless h", sub { ref bless [], %q }); t("bless r", sub { bless [], ["Foo"] }); t("bless s", sub { ref bless [], $f[0] });
PL

both_agree(<<'PL', 'chmod @list / chown @list: the LIST begins with the mode / the ids (#5812); a false -x leaves $! (#7911); a refused sleep / alarm (#7906); `nosuch` is undef with $? = -1 (#7909)');
$SIG{__WARN__} = sub { }; for my $n ("t11a", "t11b") { open my $o, ">", $n or die } my (@e, @f) = (); @f = ("t11a", "t11b");
sub m { sprintf " %o", (stat $_[0])[2] & 07777 }
my @l = (0600, "t11a"); print chmod(@l), main::m("t11a"), "\n"; @l = (0640); print chmod(@l, @f), main::m("t11b"), chmod(@l), chmod(@e), chmod(0644, @f), chmod(0600, "t11a", "no"), "\n";
@l = (-1, -1, "t11a"); print chown(@l), chown(@l[0, 1], @f), chown(-1, -1), chown(@e), "\n";
$! = 0; print -x "t11a" ? "x" : "no", $! + 0, -x "no" ? "x" : "no", $! + 0, "\n"; unlink @f;
$! = 0; print sleep(-1), " ", $! + 0, "\n"; alarm 100; $! = 0; my $r = alarm -1; print defined $r ? "[$r]" : "undef", " ", $! + 0, alarm(0) > 90 ? " still" : " gone", "\n";
$! = 0; my $v = `/no/such/cmd`; print defined $v ? "[$v]" : "undef", " $? ", $! + 0; my @v = `/no/such/cmd`; print " ", scalar(@v), "\n"; $v = `echo a  b`; print "$v$?\n"; $v = `echo "a  b"; exit 3`; print "$v$?\n";
PL

# ---- s555w: a subscript before the start of the array, for every writer
#      (#7817 `local', #1306 an argument the callee writes): one answerer,
#      %p-writable-array-index ----------------------------------------------
both_agree(<<'PL', '#7817 #1306 $a[-N-1]: every writer dies with the one message and changes nothing; a read, exists, delete and an unwritten argument live');
our @a;
sub w { $_[0] = 9 } sub look { my $x = $_[0]; defined $x ? "def" : "undef" } sub count { my @x = @_; scalar @x }
sub t {
  my ($n, $c) = @_;
  @a = (1, 2, 3);
  my $ok = eval { $c->(); 1 };
  my $e = $ok ? "lived" : $@; $e =~ s/ at \S+ line \d+\.?\n//;
  print "$n: $e | ", join(',', map { defined ? $_ : 'u' } @a), "\n";
}
t('=', sub { $a[-4] = 9 });
t('local', sub { local $a[-4]; print "in @a\n" });
t('local =', sub { local $a[-4] = 9; print "in @a\n" });
t('local slice', sub { local @a[0, -4]; print "in\n" });
t('local nested', sub { my $r = [[1, 2]]; local $r->[0][-3] = 1; print "in\n" });
t('arg written', sub { w($a[-4]) });
t('ref', sub { my $r = \$a[-4]; $$r = 5 });
t('push', sub { push @{ $a[-4] }, 1 });
t('hash', sub { $a[-4]{k} = 1 });
t('.=', sub { $a[-4] .= 'x' });
t('foreach', sub { for ($a[-4]) { $_ = 3 } });
t('slice =', sub { @a[-4, 0] = (7, 8) });
t('local ok', sub { local $a[-3] = 9; print "in @a\n" });
t('local far', sub { local $a[5] = 9; print "in ", scalar(@a), "\n" });
t('arg ok', sub { w($a[-1]) });
t('arg read', sub { print look($a[-4]), "\n" });
t('arg counted', sub { print count(1, $a[-9], 2), "\n" });
t('read', sub { my @s = @a[-4, -1]; print scalar(@s), "\n" });
t('exists', sub { print exists $a[-4] ? 1 : 0, defined $a[-4] ? 1 : 0, "\n" });
PL

# ---- s555w: THE NUMBER IN A STRING has one reader (%p-scan-number: #7816,
#      #7819): isSPACE before and behind, no Unicode space or digit ----------
both_agree(<<'PL', '#7816 #7819 26 strings x five askers of "the number in it": + 0, ==, ++, looks_like_number, an array subscript');
use Scalar::Util qw(looks_like_number);
my @a = (0 .. 9);
sub show { my $s = shift; $s =~ s/([^ -~])/sprintf '\\x%02x', ord $1/ge; $s }
for my $s ("5", "\r5", "\f5", "\x0b5", "\t\n 5", "5\r\n", "5\f", "5\x0b", "\xa05", "5\xa0", "\x{2003}5", "\x{665}",
           "+5", "-3", "- 3", "--3", "5.", ".5e1", "5e", "5abc", "0x5", "0 but true", "1_0", "", " ", "5\0") {
  my ($n, $e, $i, $l, $x) = ($s) x 5;
  $n = $n + 0; $e = $e == 5 ? 1 : 0; $i++; $l = looks_like_number($l) ? 1 : 0; $x = $a[$x];
  print '<', show($s), "> +0=$n ==5:$e ++=", show($i), " lln=$l el=$x\n";
}
PL
both_agree(<<'PL', '#7816 #7819 the other askers: hex, oct, unary minus, a range bound, POSIX::strtod, looks_like_number of an object');
use POSIX (); use Scalar::Util qw(looks_like_number);
sub show { my $s = shift; $s =~ s/([^ -~])/sprintf '\\x%02x', ord $1/ge; "<$s>" }
print "hex ", show($_), " ", hex($_), "\n" for "ff", " ff", "-1", "0xff", "xff", "f_f", "f__f", "ffg", "";
print "oct ", show($_), " ", oct($_), "\n" for "755", " 755", "\r\f\x0b755", "0x1f", " 0b101", "o17", "789", "-7", "+7", "0x 1", "";
print "neg ", show($_), " ", -$_, "\n" for "inf", "-inf", "+5.0", "+foo", "-foo", "-5.50", "foo", " foo", "", "12foo", "-12foo", "\r5", "10";
sub r { my ($x, $y) = @_; my @l; for my $i ($x .. $y) { push @l, $i; last if @l > 12 } print show($x), "..", show($y), " @l\n" }
r("1", "3"); r("01", "03"); r("1", "03"); r("0", "03"); r("\r1", "3"); r("1\r", " 3\n"); r(".5", "3"); r("0.5", "3");
r("5.", "7"); r("a", "e"); r("1", "c"); r("0 but true", "2"); r("0", "-1");
print "strtod ", show($_), " @{[POSIX::strtod($_)]}\n" for "\x0b5", " 7 \t", "5e", "3.5abc", "\xa05", "", "nanq", "5\0x";
{ package O; use overload '0+' => sub { 42 }, '""' => sub { "str" }, fallback => 1 }
{ package S; use overload '""' => sub { $_[0][0] }, fallback => 1 }
print "lln ", join('|', map { my $r = looks_like_number($_); defined $r ? "<$r>" : 'undef' }
  bless({}, 'O'), bless(["12"], 'S'), bless(["x"], 'S'), [], undef, 1.5, !!1, "0 but true", "0 but false"), "\n";
PL

# ---- s555w: THE ANCESTORS OF A CLASS are one list (#4522 #3631 #581 #7822):
#      one diamond D -> (B, C) -> A, asked by the call, can, AUTOLOAD, SUPER::,
#      `""', isa, get_linear_isa and (at exit) DESTROY, under each order ------
for my $order ('dfs', 'c3') {
    my $code = <<'PL';
package UA; sub new { bless {}, shift } sub who { "UA" } sub DESTROY { print "destroy UA\n" }
use overload '""' => sub { "str UA" }, fallback => 1;
sub AUTOLOAD { our $AUTOLOAD; "auto UA $AUTOLOAD" }
package UB; our @ISA = ('UA');
package UC; our @ISA = ('UA'); sub who { "UC" } sub DESTROY { print "destroy UC\n" }
use overload '""' => sub { "str UC" };
sub AUTOLOAD { our $AUTOLOAD; "auto UC $AUTOLOAD" }
package Dia; use mro 'ORDER'; our @ISA = ('UB', 'UC');
sub up { my $s = shift; $s->SUPER::who } sub upauto { my $s = shift; $s->SUPER::zip }
package main;
my $o = Dia->new; my $m = $o->can('who');
print join("\n", $o->who, $o->$m, $o->zap, $o->up, $o->upauto, "$o", $o->who), "\n";
print join(',', map { $o->isa($_) ? 1 : 0 } qw(UA UB UC ua Ua UNIVERSAL Dia dia)), "\n";
print "@{mro::get_linear_isa('Dia')} ", mro::get_mro('Dia'), " | @{mro::get_linear_isa('Dia', 'c3')} | @{mro::get_linear_isa('Dia', 'dfs')}\n";
PL
    $code =~ s/ORDER/$order/;
    both_agree($code, "#4522 #3631 #581 a diamond under $order: call, can, AUTOLOAD, SUPER::, \"\", isa, get_linear_isa, DESTROY");
}
both_agree(<<'PL', '#7810 #7822 a kept ancestor list is compared at each use: @ISA assigned, pushed, localized, one element set, a method defined / removed / overridden later, set_mro; `Import` is no `import`');
use mro; package UA; sub new { bless {}, shift } sub who { "UA" } package UB; our @ISA = 'UA'; package UC; our @ISA = 'UA'; sub who { "UC" }
package Q; sub who { "Q" } package Dia; our @ISA = ('UB', 'UC');
package V; use overload '""' => sub { "V" }; package W; use overload '""' => sub { "W" };
package main;
my $o = Dia->new; my @r; sub ask { push @r, $o->who }
ask(); ask(); { local @UB::ISA = ('Q'); ask(); ask() } ask();
mro::set_mro('Dia', 'c3'); ask(); mro::set_mro('Dia', 'dfs'); ask();
push @Dia::ISA, 'Q'; ask(); @Dia::ISA = ('Q'); ask(); $Dia::ISA[0] = 'UC'; ask(); @Dia::ISA = ('UB', 'UC'); ask();
{ no warnings; eval 'sub UB::who { "UB" } 1' or die; ask(); undef &UB::who; delete $UB::{who}; ask(); eval '*UB::who = sub { "glob" }'; ask(); eval 'sub Dia::who { "own" }'; ask(); }
print "@r\n";
my $v = bless [], 'X1'; @X1::ISA = ('V', 'W'); my @s = ("$v", "$v"); @X1::ISA = ('W', 'V'); push @s, "$v"; print "@s\n";
print eval { Q->Import(1); 1 } ? "lived" : $@ =~ /^Can't locate object method "Import" via package "Q"/ ? "dies" : $@, "\n";
sub UNIVERSAL::late { "late" } print Q->late, "\n"; print Q->can('late') ? "can\n" : "cannot\n";
PL

# ---- s555w: A STORE INTO WHAT IS NOT A BOX is said (#7070) -----------------
both_agree(<<'PL', '#7070 a store that has no box dies as perl\'s does: $1, $&, $^V; $^O $^X $^H ${^WARNING_BITS} $[ are variables');
sub t { my ($n, $c) = @_; my @r = eval { $c->() }; my $e = $@; $e =~ s/ at \S+ line \d+\.?\n.*//s; print "$n: ", ($e ne '' ? "DIED $e" : join('|', @r)), "\n" }
t('$1', sub { "a" =~ /(a)/; $1 = 5; 1 }); t('$1 .=', sub { "a" =~ /(a)/; $1 .= 5; 1 });
t('$&', sub { "a" =~ /a/; $& = 5; 1 }); t('$^V', sub { $^V = 5; 1 });
t('$^O', sub { my $o = $^O; $^O = 'MSWin32'; my $r = $^O; { local $^O = 'VMS'; $r .= $^O } $r .= $^O; $^O = $o; $r });
t('$^X', sub { my $o = $^X; $^X = 'q'; my $r = $^X; $^X = $o; $r . ($^X eq $o) });
t('$^H', sub { local $^H = 1; $^H |= 0x100; $^H }); t('${^WARNING_BITS}', sub { my $r = ref \(${^WARNING_BITS} = undef); $r });
t('$[', sub { $[ = 0; $[ }); t('$[ = 1', sub { my $n = 1; $[ = $n; 1 });
PL
both_agree(<<'PL', '#7070 a list assignment as the target of another: `(@a = LIST1) = LIST2` stores into the elements the first one made');
no warnings; our (@a, %h, $x, $y, $z); sub show { print join('|', map { defined $_ ? $_ : 'u' } @_), "\n" }
(@a = (1, 2, 3)) = (7, 8); show(@a); (@a = split(//, "abc")) = 1 .. 10; show(@a);
(my @c = (1, 2)) = (5); show(@c); my $r = []; (@$r = (1, 2)) = (5, 6, 7); show(@$r);
(($x, $y) = (1, 2)) = (3, 4); show($x, $y); ($z, (@a = (1, 2)), $y) = (5, 6, 7, 8); show($z, @a, $y);
(%h = (a => 1)) = ('q', 9); show(%h); my $q = {}; (%$q = (a => 1)) = ('z', 3); show(%$q);
my @l = ((@a = (1, 2)) = (5, 6, 7)); show(@l); show(scalar((@a = (1, 2, 3)) = (7, 8))); $_ *= 2 for (@a = (1, 2)) = (4, 5); show(@a);
PL
both_agree(<<'PL', '#7810 SUPER:: in a program with a stash alias: only the class itself is taken by its own package, its parents by name');
BEGIN { package Other; sub x { 1 } } BEGIN { *Alias:: = *Other::; }
package G1; sub hi { "G1:$_[1]" } package P1; our @ISA = 'G1';
package K1; our @ISA = 'P1'; sub hi { my $s = shift; "K1>" . $s->SUPER::hi(@_) }
package main; my $o = bless [], 'K1'; print $o->hi(7), ' ', $o->hi(8), "\n";
PL
# every asker of the ancestor list (call, can, SUPER::, a qualified name, AUTOLOAD, "", +, x, isa, get_linear_isa,
# next::method) against every way the list changes under it: local, a glob, set_mro, eval, a delete, a stash alias
both_agree(<<'PL', '#7810 every asker of the ancestors x every way they change');
no warnings; require mro;
BEGIN { package Far; sub x { 1 } } BEGIN { *Near:: = *Far::; }
our @d;
for my $l (qw(L R)) {
  eval qq{ package $l; sub new { bless [], \$_[1] } sub who { "$l" } sub only$l { "only$l" } sub nx { "$l-nx" }
    sub AUTOLOAD { our \$AUTOLOAD; return if \$AUTOLOAD =~ /DESTROY/; "$l-auto(\$AUTOLOAD)" }
    sub DESTROY { push \@main::d, "$l" }
    use overload '""' => sub { "$l-str" }, '+' => sub { "$l-plus" }, fallback => } . ($l eq 'L' ? 1 : 0) . '; 1' or die $@;
}
sub mk { my ($k, $isa) = @_; eval qq{ package $k; \@${k}::ISA = qw($isa); sub sup { my \$s = shift; \$s->SUPER::who(\@_) } sub supauto { my \$s = shift; \$s->SUPER::zork } sub nx { my \$s = shift; "$k>" . \$s->next::method } 1 } or die $@ }
sub ask {
  my ($tag, $k) = @_; my $o = bless [], $k; my $cls = $k; my $f = $o->can('who');
  my @r = (eval { $o->who } // 'die', eval { $k->who } // 'die', $f ? $f->($o) : 'no', eval { $o->sup } // 'die', eval { $o->supauto } // 'die',
    eval { my $m = "${k}::who"; $o->$m } // 'die', eval { my $m = "${k}::SUPER::who"; $o->$m } // 'die', eval { $o->zap } // 'die', (eval { "$o" } // 'die') =~ s/\(0x.*//r, (eval { $o + 1 } // 'die') =~ s/^\d+$/num/r,
    (eval { $o x 2 } // 'die') =~ s/\(0x[^)]*\)//gr, join('', map { $o->isa($_) ? 1 : 0 } qw(L R UNIVERSAL), $k), join('', map { UNIVERSAL::can($o, $_) ? 1 : 0 } qw(onlyL onlyR sup nope)), "@{mro::get_linear_isa($k)}", eval { $o->nx } // 'die');
  @d = (); undef $o; print "$tag: ", join(' | ', @r), "\n";
}
mk('K0', 'L R'); ask('plain', 'K0') for 1 .. 3;
{ local @K0::ISA = ('R'); ask('local @ISA', 'K0') for 1 .. 2 } ask('after local', 'K0');
{ my @x = ('R', 'L'); *K0::ISA = \@x; ask('glob-assigned', 'K0') for 1 .. 2; @x = ('L'); ask('its array changed', 'K0') for 1 .. 2; push @x, 'R'; ask('its array pushed', 'K0') }
mk('B1', 'L'); mk('B2', 'L'); eval 'package B2; sub who { "B2" } use overload q("") => sub { "B2-str" }; 1' or die; mk('Dm', 'B1 B2');
ask('diamond', 'Dm') for 1 .. 3; mro::set_mro('Dm', 'c3'); ask('set_mro c3', 'Dm') for 1 .. 2; { local @B1::ISA = ('R'); ask('c3, a parent local', 'B1') } ask('c3 again', 'Dm'); mro::set_mro('Dm', 'dfs'); ask('set_mro dfs', 'Dm') for 1 .. 2;
print eval { NewC->who } // 'none yet', "\n"; mk('NewC', 'Mid'); print eval { NewC->who } // 'no parent yet', "\n"; mk('Mid', 'R'); ask('class made at run time', 'NewC') for 1 .. 2;
@Mid::ISA = 'L'; ask('grandparent changed', 'NewC') for 1 .. 2; eval 'sub Mid::who { "Mid-who" } 1'; ask('a nearer method', 'NewC') for 1 .. 2; undef &Mid::who; delete $Mid::{who}; ask('and removed', 'NewC') for 1 .. 2;
$Mid::ISA[0] = 'R'; ask('one element set', 'NewC'); @Mid::ISA = (); ask('emptied', 'NewC') for 1 .. 2; delete $NewC::{ISA}; ask('ISA glob deleted', 'NewC');
{ package Far; our @ISA = 'L'; sub sup { my $s = shift; $s->SUPER::who } sub supauto { my $s = shift; $s->SUPER::zork } sub nx { my $s = shift; 'Far>' . $s->next::method } } ask('alias target', 'Far') for 1 .. 2;
@main::ISA = 'L'; sub sup { my $s = shift; $s->SUPER::who } ask('main', 'main'); @UNIVERSAL::ISA = 'R'; mk('Lone', ''); ask('UNIVERSAL with a parent', 'Lone') for 1 .. 2;
PL
both_agree(<<'PL', '#7810 an @ISA cycle dies at the lookup, and the class works again when it is gone');
no warnings; require mro; { package E1; sub new { bless [], shift } sub m { "E1::m" } sub DESTROY { print "destroy\n" } } @D1::ISA = ('E1'); @A1::ISA = ('D1'); @B1::ISA = ('D1'); @K1::ISA = ('A1', 'B1');
my $o = K1->new; print $o->m, " @{mro::get_linear_isa('K1')}\n";
print eval { @E1::ISA = ('B1'); $o->nope; 1 } ? 'lived' : $@ =~ /^Recursive inheritance detected/ ? 'recursive' : $@, "\n";
print eval { mro::get_linear_isa('K1'); 1 } ? 'lived' : $@ =~ /^Recursive inheritance detected/ ? 'recursive' : $@, "\n";
@E1::ISA = (); print $o->m, "\n"; print eval { @S1::ISA = 'S1'; S1->x; 1 } ? 'lived' : $@ =~ /^Recursive/ ? 'recursive' : $@, "\n"; print "end\n";
PL
