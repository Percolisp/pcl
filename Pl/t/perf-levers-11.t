#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# perf-levers-11.t — perf round 42 (s513c, docs/faster-codegen-suggestions.md
# "Round 42 movers").  EMISSION rows (the slot class the verdict gives), a
# TIMED row (seconds on the round's base, main 33721af7; well under one here)
# and ANSWER rows: programs whose expected output below IS perl's own (probed
# on 5.40.3; nothing in them needs perl >= 5.38).
#
#   #2880 an append-only accumulator declared WITHOUT an initializer
#         (`my $s;`) gets the str-buffer slot when every read is in
#         VarAnnotator's %STRBUF_USE; undef is the zero-capacity buffer, so
#         `length` keeps answering undef until the first append.
#   #2881 a read that keeps nothing (substr's extraction, a single m//,
#         length) reads a :strbuf cell live; an element reaches it as its
#         slot box (%p-peek-helem / -aelem).
use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use lib "$RealBin/../..";
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl   = "$project_root/pl2cl";
my $runtime = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);
plan skip_all => "pl2cl not found" if !-x $pl2cl;
plan skip_all => "sbcl not found"  if !`which sbcl 2>/dev/null`;

sub src_file {
    my ($src) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $src;
    close $fh;
    return $file;
}

sub transpile { my ($src) = @_; return PCLCore::transpile(qq{$pl2cl } . src_file($src)) }

sub run_pl {
    my ($src) = @_;
    my $cl = transpile($src);
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^(?:caught |compilation unit|-->|==>|PCL Runtime loaded).*\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

sub answers {
    my ($src, $expected, $what) = @_;
    is(run_pl($src), $expected, $what);
}

# The runtime's own answers to a few forms (the MECHANISM rows).
sub lisp_out {
    my ($forms) = @_;
    my ($lfh, $lfile) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $lfh "(in-package :pcl)\n$forms";
    close $lfh;
    return scalar `sbcl @sbcl_rt --load $lfile 2>&1`;
}

use Time::HiRes qw(time);

# ─────────────────────────────────────────────────────────────────────────────
# #2880 EMISSION: every definedness-insensitive read (and `length`) widens; a
# read outside %STRBUF_USE keeps the ordinary :scalar slot.
{
    my %slot;
    my $cl = transpile(<<'END_SRC');
{ my $ua; $ua .= "a" for 1..3; print "[$ua]\n"; }
{ my $ub; print(($ub ? "T" : "F"), "\n"); $ub .= "x"; }
{ my $uc; print(($uc eq "" ? 1 : 0), "\n"); $uc .= "y"; }
{ my $ue; print substr($ue, 0, 1); $ue .= "zz"; }
{ my $uf; print $uf; $uf .= "p"; }
{ my $ul; print length($ul) // "undef"; $ul .= "p"; }
sub f { my $ug; for my $i (1..3) { $ug .= $i } return "$ug" }
{ my $acc; for my $w (qw(a b)) { { my $t; $t .= $w; $acc .= $t } } print $acc; }
{ my $wa; print defined $wa ? 1 : 0; $wa .= "x"; }
{ my $wb; my $n = $wb // "d"; $wb .= "x"; }
{ my $wd; my $v = $wd; $wd .= "x"; }
{ my $wf; push my @l, $wf; $wf .= "x"; }
END_SRC
    $slot{$1} = $2 while $cl =~ /\(\$(\w+) (:[\w-]+) /g;
    is(join(' ', map { "$_=$slot{$_}" } qw(ua ub uc ue uf ul ug acc t)),
       join(' ', map { "$_=:str-buffer" } qw(ua ub uc ue uf ul ug acc t)),
       '#2880 emission: `my $x;` + .= with only str/bool/length reads (also in a sub, a nested block, an inner loop accumulator) is a :str-buffer slot');
    is(join(' ', map { "$_=" . ($slot{$_} // 'none') } qw(wa wb wd wf)),
       'wa=:scalar wb=:scalar wd=:scalar wf=:scalar',
       '#2880 emission: defined / `//` / a copy / a push of the value withhold the verdict (the slot stays :scalar)');
    like($cl, qr/\(\$ua :str-buffer \(%pcl-str-buffer \(p-undef\)\)\)/,
         '#2880 emission: the undef start is (%pcl-str-buffer (p-undef)) -- the zero-capacity buffer');
}

{
    # 30 000 appends to `my $u;`: ~2 s on the base (a fresh concatenation per
    # append), ~0.1 s here.  The bound is generous (CI is slower).
    my $t0 = time;
    my $out = run_pl(q{my $u; for my $i (1 .. 30000) { $u .= "line $i\n" } print length($u), " ", substr($u, -6);});
    my $dt = time - $t0;
    is($out, "318894 30000\n", '#2880 timed: the answer');
    cmp_ok($dt, '<', 1.5, sprintf('#2880 timed: 30 000 appends to an undef-declared accumulator in under 1.5 s (took %.2f s)', $dt));
}

answers(<<'END_SRC', <<'END_EXP', '#2880 answers: widened reads and the withheld definedness reads are perl\'s');
{ my $ua; $ua .= "a" for 1..3; print "[$ua]\n"; }
{ my $ub; print(($ub ? "T" : "F"), "\n"); $ub .= "x"; print "$ub\n"; }
{ my $uc; print(($uc eq "" ? 1 : 0), "\n"); $uc .= "y"; print "$uc\n"; }
{ my $ud; print(($ud =~ /a/ ? 1 : 0), "\n"); $ud .= "a"; print "$ud\n"; }
{ my $ue; print "[", substr($ue, 0, 1), "]\n"; $ue .= "zz"; print substr($ue, 0, 1), "\n"; }
{ my $uf; print $uf; $uf .= "p"; print $uf, "\n"; }
sub f { my $ug; for my $i (1..3) { $ug .= $i } return "$ug" } print f(), "\n";
{ my $acc; for my $w (qw(a b c)) { { my $t; $t .= $w; $t .= "!"; $acc .= $t } } print "$acc\n"; }
{ my $wa; print defined $wa ? 1 : 0; $wa .= "x"; print "\n"; }
{ my $wb; my $n = $wb // "d"; $wb .= "x"; print "$n\n"; }
{ my $wc; print length($wc) // "undef"; $wc .= "x"; print "\n"; }
{ my $wd; my $v = $wd; $wd .= "x"; print defined $v ? 1 : 0, "\n"; }
{ my $xa; print length($xa) // "undef", "\n"; $xa .= ""; print length($xa) // "undef", "\n"; $xa .= "ab"; print length($xa), "\n"; }
sub nothing { return undef } { my $xb = nothing(); for my $i (1..2) { $xb .= "" if $i > 5 } print length($xb) // "undef", "\n"; }
{ my $xc; for my $i (1..5) { $xc .= $i } print length($xc), " $xc\n"; }
{ my $xd; for my $i (1..2) { $xd .= "" } print length($xd) // "undef", "\n"; }
{ my $xe; print $xe ? "T\n" : "F\n"; $xe .= "0"; print $xe ? "T\n" : "F\n"; }
{ my $xf; print lc($xf), ord($xf), index($xf, "x"), index("abc", $xf), "|", join(",", $xf, $xf), "|", $xf x 2, "|", ($xf cmp ""), "\n"; $xf .= "Q"; print lc($xf), "\n"; }
END_SRC
[aaa]
F
x
1
y
0
a
[]
z
p
123
a!b!c!
0
d
undef
0
undef
0
2
undef
5 12345
0
F
F
0-10|,||0
q
END_EXP

# ─────────────────────────────────────────────────────────────────────────────
# #2881 a READ of a growing accumulator does not copy it: substr's extraction,
# a single m// and length read a :strbuf cell LIVE (%p-live-text), and an
# ELEMENT reaches them as its slot box (%p-peek-helem / -aelem, compiler
# macros).  MECHANISM: the peek spellings; /g, s/// and 4-argument substr
# keep the ordinary read.
like(lisp_out(q{(let ((*print-pretty* nil)) (print (list (funcall (compiler-macro-function (quote p-substr)) (quote (p-substr (p-gethash h "u") -2 1)) nil) (funcall (compiler-macro-function (quote p-=~)) (quote (p-=~ (p-aref a 2) (p-regex :pat "x" :flags ""))) nil) (funcall (compiler-macro-function (quote p-length)) (quote (p-length (p-gethash h "u"))) nil))) (print (list (funcall (compiler-macro-function (quote p-substr)) (quote (p-substr (p-gethash h "u") 0 1 "r")) nil) (funcall (compiler-macro-function (quote p-=~)) (quote (p-=~ (p-gethash h "u") (p-regex :pat "x" :flags "g"))) nil) (funcall (compiler-macro-function (quote p-=~)) (quote (p-=~ (p-gethash h "u") (p-subst :pat "x"))) nil))))}),
     qr/\Q((p-substr (%p-peek-helem h "u") -2 1) (p-=~ (%p-peek-aelem a 2) (p-regex :pat "x" :flags "")) (p-length (%p-peek-helem h "u"))) \E\n\Q((p-substr (p-gethash h "u") 0 1 "r") (p-=~ (p-gethash h "u") (p-regex :pat "x" :flags "g")) (p-=~ (p-gethash h "u") (p-subst :pat "x"))) \E/,
     '#2881: substr / m// / length of an element read it through %p-peek-*; 4-arg substr, /g and s/// do not');

{
    # 30 000 appends to a hash element, each followed by a substr AND a match
    # of the growing string: ~4 s on the base (two whole-string copies per
    # iteration), well under a second here.  The bound is generous.
    my $t0 = time;
    my $out = run_pl(q{my %h; my $m = 0; for my $i (1 .. 30000) { $h{u} .= "line $i\n"; $m++ if substr($h{u}, -2, 1) eq "9"; $m++ if $h{u} =~ /9\n\z/ } print "$m\n";});
    my $dt = time - $t0;
    is($out, "6000\n", '#2881 timed: the answer');
    cmp_ok($dt, '<', 1.5, sprintf('#2881 timed: 30 000 append + substr + match on a growing hash element in under 1.5 s (took %.2f s)', $dt));
}

answers(<<'END_SRC', <<'END_EXP', '#2881 answers: a copy keeps its value, $& / captures / substr results survive later appends, pos, s///, 4-arg substr, memfh, boxed lexical, global');
my $n = 0;
sub row { my ($name, @v) = @_; $n++; print "$n $name: ", join("|", map { defined $_ ? $_ : "U" } @v), "\n" }
my %h; my @a; our $g; my $u = "";
for my $i (1 .. 60) { $h{u} .= "line $i\n"; $a[2] .= "item $i\n"; $g .= "g$i,"; $u .= "u$i;" }
my $copy = $h{u}; $h{u} .= "MORE\n";
row("copy keeps", length($copy), substr($copy, -3), length($h{u}));
row("substr helem", substr($h{u}, -5, 4), substr($h{u}, 0, 4), length(substr($h{u}, 5)));
row("substr aelem", substr($a[2], -3, 2), length($a[2]));
row("match helem", $h{u} =~ /line (\d+)\nMORE\n\z/ ? "$1 $-[0] $+[0]" : "no");
$h{u} .= "after\n";
row("\$& after append", $&, $1, length($`), $', length($h{u}));
row("match aelem list", join(",", $a[2] =~ /item (5)(\d)/));
row("match miss", ($h{u} =~ /nope/) ? 1 : 0, $1);
row("global var", substr($g, -4), $g =~ /g60,\z/ ? 1 : 0, length($g));
row("boxed lexical", $u =~ /u(\d+);\z/ ? $1 : "no", substr($u, 0, 3));
my $m = 0; while ($h{u} =~ /line (\d)\n/g) { $m++ } row("helem //g", $m);
my $p = $u; pos($p) = 0; $p =~ /u1/g; row("pos after //g", pos($p));
$h{u} =~ s/after/AFTER/; row("s/// helem", substr($h{u}, -6, 5));
substr($h{u}, 0, 4, "LINE"); row("4-arg substr", substr($h{u}, 0, 6));
my $w = substr($h{u}, 0, 4); $h{u} .= "x"; row("substr result kept", $w);
my @caps = ($h{u} =~ /^(LINE) (1)/); $h{u} .= "y"; row("list caps kept", @caps);
row("index", index($h{u}, "MORE"), rindex($h{u}, "line"));
row("eq", ($h{u} eq $h{u}) ? 1 : 0, ($copy eq $h{u}) ? 1 : 0);
my $buf = ""; open my $fh, ">", \$buf; for my $i (1 .. 50) { print $fh "rec $i\n" } row("memfh", length($buf), $buf =~ /rec (50)\n\z/ ? $1 : "no", substr($buf, 0, 5));
row("pos(\$h{u})", defined pos($h{u}) ? pos($h{u}) : "U");
END_SRC
1 copy keeps: 471|60
|476
2 substr helem: MORE|line|471
3 substr aelem: 60|471
4 match helem: 60 463 476
5 $& after append: line 60
MORE
|60|463||482
6 match aelem list: 5,0
7 match miss: 0|5
8 global var: g60,|1|231
9 boxed lexical: 60|u1;
10 helem //g: 9
11 pos after //g: 2
12 s/// helem: AFTER
13 4-arg substr: LINE 1
14 substr result kept: LINE
15 list caps kept: LINE|1
16 index: 471|463
17 eq: 1|0
18 memfh: 341|50|rec 1
19 pos($h{u}): U
END_EXP

# ─────────────────────────────────────────────────────────────────────────────
# #3830 (s532d) a read that asks only "defined? / a reference?" does not
# snapshot a private-buffer cell: `defined` (%pcl-definedp, and an ELEMENT
# through the same %p-peek-* compiler macro as length), the REF test of a
# scalar ref to one (%scalar-holds-ref-p), and p-scalar -- every `($)`
# prototype slot -- which answers the box itself, as it does a dualvar.
# IO::Uncompress's read loop asks all three per chunk, which made a 16 MB
# inflate quadratic and exhausted the heap.  MECHANISM: the peek spelling of
# `defined $h{K}`, and the runtime's answers on a :strbuf box without the
# getter (the snapshot slot stays NIL).
like(lisp_out(q{(let ((*print-pretty* nil)) (print (funcall (compiler-macro-function (quote p-defined)) (quote (p-defined (p-gethash h "u"))) nil)) (let ((b (make-p-box ""))) (%p-append-box b (make-string 300 :initial-element #\x)) (let ((sb (%p-strbuf-of (p-box-value b)))) (print (list (and sb t) (%pcl-definedp b) (eq (p-scalar b) b) (%scalar-holds-ref-p b) (p-strbuf-snap sb))))))}),
     qr/\Q(p-defined (%p-peek-helem h "u")) \E\n\Q(t t t nil nil) \E/,
     '#3830: defined of an element peeks; defined / p-scalar / the REF test answer a :strbuf box without its snapshot');

answers(<<'END_SRC', <<'END_EXP', '#3830 answers: defined, ref, readonly and scalar() of :strbuf / :memfh scalars; scalar() aliases its argument like perl');
use strict; use warnings;
use Scalar::Util qw(readonly);
my $big = 'x' x 300;
my %h = (b => ''); $h{b} .= $big;
print "1 ", (defined $h{b} ? 1 : 0), " ", length($h{b}), "\n";
$h{b} = undef; print "2 ", (defined $h{b} ? 1 : 0), "\n";
my @a = (''); $a[0] .= $big; print "3 ", (defined $a[0] ? 1 : 0), "\n";
our $g = ''; $g .= $big; $g .= 'y'; print "4 ", (defined $g ? 1 : 0), " ", length($g), "\n";
my $s = ''; my $r = \$s; $$r .= $big; print "5 ", (defined $$r ? 1 : 0), " ", ref($r), " ", ref(\$r), "\n";
print "6 ", (readonly($$r) ? 1 : 0), "\n";
sub app { $_[0] .= "Z" } app(scalar($$r)); print "7 ", substr($s, -2), "\n";
my $copy = scalar($$r); $$r .= "W"; print "8 ", length($copy), " ", length($s), "\n";
my @kept = (scalar($h{none} // 'u'), scalar($$r)); $$r .= "V"; print "9 ", length($kept[1]), "\n";
open my $fh, '>', \my $mem or die; print $fh $big; print "10 ", (defined $mem ? 1 : 0), " ", length($mem), "\n";
close $fh; print "11 ", (defined $mem ? 1 : 0), "\n";
my $o = ''; open my $fh2, '>>', \$o or die; print "12 ", (defined $o ? 1 : 0), "\n"; close $fh2;
my $u; my $ru = \$u; print "13 ", (defined $$ru ? 1 : 0), " ", ref($ru), "\n";
$g = undef; print "14 ", (defined $g ? 1 : 0), "\n";
my $rr = \$h{c}; $h{c} = ''; $$rr .= $big; print "15 ", (defined $h{c} ? 1 : 0), " ", ref(\$h{c}), "\n";
my $sc = scalar($$r) . "!"; print "16 ", length($sc), "\n";
END_SRC
1 1 300
2 0
3 1
4 1 301
5 1 SCALAR REF
6 0
7 xZ
8 301 302
9 302
10 1 300
11 1
12 1
13 0 SCALAR
14 0
15 1 SCALAR
16 304
END_EXP

# ─────────────────────────────────────────────────────────────────────────────
# s553b: the runtime's scaling fixes, strings and small list walks
# (docs/scaling-review-s552.md section 6).
#   #6780 (c) read / sysread at OFFSET = the buffer's length is an append
#   #6783     index / rindex stop at the first hit in their direction
#   #6789     the truth test, eq / lt / cmp, index / rindex read a growing
#             buffer live; the peeks reach `$r->{k}`, `$r->[i]` and `$h{$k}`
#   #6788 #6784  readdir's names and sprintf's arguments are simple-vectors
#   #6781     a sub whose last statement is an append leaves a LAZY copy
# MECHANISM: the buffer object survives each step and no step takes its
# snapshot (T); the peek spellings.
like(lisp_out(<<'END_LISP'),
(let* ((*print-pretty* nil) (*package* (find-package :pcl)) (b (make-p-box "")) (v nil) (all '()))
  (%p-append-box b (make-string 300 :initial-element #\x))
  (let ((sb (%p-strbuf-of (p-box-value b))))
    (flet ((live () (and (eq sb (%p-strbuf-of (p-box-value b))) (null (p-strbuf-snap sb))))
           (note (&rest x) (push x all)))
      (%p-read-store b (%p-live-text b) 300 "yz")
      (note :read (live) (p-length b))
      (setf v (list (p-true-p b) (p-str-eq b "x") (p-str-lt b "y") (p-str-cmp b "a") (p-index b "yz") (p-rindex b "x" 7)))
      (note :readers (live) v)
      (setf v (%p-leavesub b))
      (note :leave (live) (null (p-strbuf-snap (%p-strbuf-of (p-box-value v)))))
      (%p-append-box b "!")
      (note :kept (length (to-string v)) (p-length b))
      (dolist (f '((p-true-p (p-gethash h "u")) (p-true-p (p-gethash-deref r "u" :strict-lv)) (p-str-eq "x" (p-aref-deref r i))
                   (%p-str-ne-truth (p-aref a i) "") (p-index (p-gethash h "u") "y" p) (p-! (p-gethash h k))))
        (push (funcall (compiler-macro-function (car f)) f nil) all))))
  (format t "~&~S~%" (reverse all)))
END_LISP
     qr/^\Q((:read t 302) (:readers t (t "" "1" 1 300 7)) (:leave t t) (:kept 302 303) (p-true-p (%p-peek-helem h "u")) (p-true-p (%p-peek-helem-deref r "u" :strict-lv)) (p-str-eq "x" (%p-peek-aelem-deref r i)) (%p-str-ne-truth (%p-peek-aelem a i) "") (p-index (%p-peek-helem h "u") "y" p) (p-! (%p-peek-helem h k)))\E\s*$/m,
     '#6780 #6789 #6781 mechanism: read-append, the live readers and the frame exit leave the buffer in place and take no snapshot; the peek spellings');

# ANSWERS (perl's own, probed on 5.40.3).
answers(<<'END_SRC', <<'END_EXP', '#6780 (c) answers: read / sysread at every offset, an element, `$r->{k}`, an alias, a copy taken between two reads, pos, a tied element');
use strict; no warnings; use File::Temp qw(tempfile);
sub r { print join("|", map { !defined $_ ? "U" : length($_) > 30 ? length($_) . ":" . substr($_, -5) : $_ } @_), "\n" }
my ($o, $f) = tempfile(UNLINK => 1); print $o join(",", 1 .. 400); close $o;
sub op { open my $h, "<", $f or die; $h }
{ my $h = op(); my $b; my $c = 0; while (my $n = read($h, $b, 100, length $b)) { $c += $n } my $k = $b; my $z = read($h, $b, 9, length $b); r("read", $c, $b, $z, $b eq join(",", 1 .. 400) ? 1 : 0, $k eq $b ? 1 : 0) }
for my $off (0, 5, 250, 251, 254, -1, -250, -251) { my $h = op(); my $b = "z" x 249; $b .= "y"; my $n = eval { sysread($h, $b, 4, $off) }; r("off $off", $n, $b, $@ =~ /^(Offset outside string)/ ? $1 : "") }
{ my $h = op(); my %h = (b => ""); my $s = { b => "" }; my @a = (""); our $g = ""; my $i = 0; my $k = "b"; my $x = "";
  for (1 .. 60) { read($h, $h{$k}, 5, length $h{$k}); read($h, $s->{b}, 6, length $s->{b}); read($h, $a[$i], 7, length $a[$i]); read($h, $g, 4, length $g); for my $al ($x) { read($h, $al, 3, length $al) } }
  my $c = $h{b}; my $rf = \$h{b}; read($h, $h{b}, 5, length $h{b}); r("elems", $h{b}, $s->{b}, $a[0], $g, $x); r("copy", $c, $$rf, scalar(keys %h), scalar(@a)); $h{b} =~ /4/g; read($h, $h{b}, 1, length $h{b}); r("pos", pos($h{b})) }
{ package T; my $n = ""; sub TIEHASH { bless {} } sub FETCH { $n .= "F"; $_[0]{$_[1]} } sub STORE { $n .= "S"; $_[0]{$_[1]} = $_[2] } package main; tie my %t, "T"; $t{a} = "y" x 250; $n = ""; my $h = op(); read($h, $t{a}, 5, 250); my $m = $n; r("tied", $m, $t{a}) }
END_SRC
read|1491|1491:9,400|0|1|1
off 0|4|1,2,|
off 5|4|zzzzz1,2,|
off 250|4|254:y1,2,|
off 251|4|255: 1,2,|
off 254|4|258: 1,2,|
off -1|4|253:z1,2,|
off -250|4|1,2,|
off -251|U|250:zzzzy|Offset outside string
elems|300:,397,|360:98,39|418:9,400|236:9395,|177:39396
copy|300:,397,|300:,397,|1|1
pos|U
tied|FS|255:1,2,3
END_EXP

answers(<<'END_SRC', <<'END_EXP', '#6780 / #6789 answers: `$$r` of a growing buffer is the variable -- a copy keeps its value, a write through $_[0] reaches it');
use strict; my $b='x' x 300; $b.='y'; my %h=(b=>$b); $h{b}.='z'; sub r{print join('|',map{length($_)>30?length($_).':'.substr($_,-4):$_}@_),"\n"} for my $p (\$b,\$h{b}) { r($$p,length $$p,ref $p,ref \$$p); my $c=$$p; $$p.='1'; r($c,$$p); my @l=($$p,"$$p"); $$p.='2'; r(@l,$$p); sub m1{$_[0].='M'} m1($$p); r($$p); my %k=($$p=>1); r(keys %k); push @l,$$p; $$p.='3'; r(@l); my $q=[$$p]; $$p.='4'; r(@$q); r($$p=~/(\d+)$/, substr($$p,-2), index($$p,'z'), $$p eq $b?1:0); for my $e ($$p){$e.='E'} r($$p); my $t=$$p||'d'; $$p.='5'; r($t,${$p}.'c',"[${$p}]"); chop $$p; r($$p); $$p=~s/x+/X/; r($$p); $$p='short'; r($$p) }
sub g{ my $r=shift; return $$r } $b='q' x 250; $b.='w'; my $v=g(\$b); $b.='e'; r($v,$b); sub g2{ ${$_[0]} } $v=g2(\$b); $b.='r'; r($v,$b); my ($i,$j)=(${\$b},${\$b}); $b.='t'; r($i,$j,$b); my @s=map{$$_}(\$b,\$b); $b.='u'; r(@s); my $o={r=>\$b}; $v=${$o->{r}}; $b.='o'; r($v,${$o->{r}}); r(join ',',map{length $$_}\$b); local $_=${\$b}; $b.='p'; r($_); my $w=$b?${\$b}:0; $b.='a'; r($w); our $G='g' x 250; $G.='h'; my $gr=\$G; { local $$gr if 0; } r(${"main::G"}) if 0; my $rr=\\$b; $v=$$$rr; $b.='s'; r($v,$$$rr);
{ no strict 'refs'; our $gg = 'q' x 300; $gg .= 'w'; my $gl = *gg; my $c2 = $$gl; $gg .= 'e'; r("glob", $c2, ${*gg}, length ${*gg}); }
END_SRC
301:xxxy|301|SCALAR|SCALAR
301:xxxy|302:xxy1
302:xxy1|302:xxy1|303:xy12
304:y12M
304:y12M
302:xxy1|302:xxy1|304:y12M
305:12M3
34|34|-1|1
307:M34E
307:M34E|309:4E5c|310:4E5]
307:M34E
Xy12M34E
short
302:xxyz|302|SCALAR|SCALAR
302:xxyz|303:xyz1
303:xyz1|303:xyz1|304:yz12
305:z12M
305:z12M
303:xyz1|303:xyz1|305:z12M
306:12M3
34|34|301|0
308:M34E
308:M34E|310:4E5c|311:4E5]
308:M34E
Xyz12M34E
short
251:qqqw|252:qqwe
252:qqwe|253:qwer
253:qwer|253:qwer|254:wert
254:wert|254:wert
255:ertu|256:rtuo
256
256:rtuo
257:tuop
258:uopa|259:opas
glob|301:qqqw|302:qqwe|302
END_EXP

answers(<<'END_SRC', <<'END_EXP', '#6783 / #6789 answers: rindex / index at every position, the truth values, comparisons of growing buffers, overload and tie counts');
use strict; no warnings;
sub r { print join("|", map { !defined $_ ? "U" : length($_) > 30 ? length($_) . ":" . substr($_, -5) : $_ } @_), "\n" }
my $s = "ab" x 6; my ($p, @p) = length $s; while ($p > 0 && ($p = rindex($s, "b", $p - 1)) >= 0) { push @p, $p } r("walk", @p);
for my $x ("ab", "bca", "", "abcabcabcd") { r("[$x]", rindex("abcabcabc", $x), map { rindex("abcabcabc", $x, $_) . "/" . index("abcabcabc", $x, $_) } -2, 0, 1, 3, 5, 6, 7, 9, 99) }
r("wide", rindex("\x{263a}ab\x{263a}\x{e9}", "\x{263a}", 2), rindex("ab", "\x{263a}"), index("a\x{e9}b", "\x{e9}b"), rindex(12321, 2), rindex(undef, "a"));
for my $c (undef, "", "0", "00", "0.0", "0" x 300, "") { my %h = (b => $c); my $q = { b => $c }; my @a = ($c); my $i = 0; our $g = $c; my $v = $c; my $y = \$v; if (defined $c && $c ne "") { my $e = ""; $_ .= $e for $h{b}, $q->{b}, $a[0], $g, $v }
  r("truth", map { $_ ? 1 : 0 } ($h{b} ? 1 : 0), ($q->{b} ? 1 : 0), ($a[$i] ? 1 : 0), ($g ? 1 : 0), ($$y ? 1 : 0), !$h{b}, (not $q->{b})) }
{ my %h; my $q = {}; for my $l ("xyz" x 100, "abc") { $h{b} .= $l; $q->{b} .= $l; my $w = $h{b}; r("eq", $h{b} eq $w, $w eq $q->{b}, $h{b} ne $q->{b}, $h{b} eq "x", $q->{b} lt "y", $h{b} cmp "$w!", index($q->{b}, "zx", 5), rindex($h{b}, "xy"), rindex($h{b}, $q->{b}), $h{b} ? 1 : 0) } }
{ package O; my $c = ""; use overload fallback => 1, q("") => sub { $c .= "s"; "hello" }, bool => sub { $c .= "b"; 0 }, eq => sub { $c .= "e"; "EQ" }; package main; my $o = bless {}, "O"; my %h = (o => $o); my $q = [$o]; my @v = ($h{o} ? 1 : 0, $h{o} eq "z", index($q->[0], "l"), !$q->[0] ? 1 : 0); r("overload", @v, $c) }
{ package T; my $c = ""; sub TIEHASH { bless {} } sub FETCH { $c .= "F"; "v" x 300 } package main; tie my %t, "T"; my @v = ($t{a} ? 1 : 0, $t{a} eq "z" ? 1 : 0, index($t{a}, "v", 9), !$t{a}); r("tied", @v, $c) }
{ my $u; r("viv", $u->{a} ? 1 : 0, ref $u); my $e = eval { use strict; my $n = "str"; $n->{a} ? 1 : 0 }; r("strict", $@ =~ /^(Can't use string)/) }
END_SRC
walk|11|9|7|5|3|1
[ab]|6|-1/0|0/0|0/3|3/3|3/6|6/6|6/-1|6/-1|6/-1
[bca]|4|-1/1|-1/1|1/1|1/4|4/-1|4/-1|4/-1|4/-1|4/-1
[]|9|0/0|0/0|1/1|3/3|5/5|6/6|7/7|9/9|9/9
[abcabcabcd]|-1|-1/-1|-1/-1|-1/-1|-1/-1|-1/-1|-1/-1|-1/-1|-1/-1|-1/-1
wide|0|-1|1|3|-1
truth|0|0|0|0|0|1|1
truth|0|0|0|0|0|1|1
truth|0|0|0|0|0|1|1
truth|1|1|1|1|1|0|0
truth|1|1|1|1|1|0|0
truth|1|1|1|1|1|0|0
truth|0|0|0|0|0|1|1
eq|1|1|||1|-1|5|297|0|1
eq|1|1|||1|-1|5|297|0|1
overload|0|EQ|2|1|besb
tied|1|0|9||FFFF
viv|0|HASH
strict|Can't use string
END_EXP

answers(<<'END_SRC', <<'END_EXP', '#6781 answers: the value of a sub ending in an append, consumed every way, does not see a later append');
use strict; no warnings;
sub r { print join("|", map { !defined $_ ? "U" : length($_) > 30 ? length($_) . ":" . substr($_, -5) : $_ } @_), "\n" }
my $buf = "z" x 300; sub add { $buf .= $_[0] } sub two { return add($_[0]) }
my $x = add("x"); add("1"); r("kept", $x, $buf); my @l = (add("a"), add("b")); add("q"); r("list", @l); my ($p, $q) = (add("p"), two("q")); add("r"); r("my list", $p, $q);
r("use", add("x") . "y", length add("x"), add("x") =~ /x$/ ? 1 : 0, add("w") ? 1 : 0, add("k") eq $buf ? 1 : 0, index(add("I"), "I"), (sort { $a cmp $b } add("s"))[0]);
my %h = (add("K") => 1); add("k"); r("key", keys %h); my $f = sub { my ($a) = @_; add("F"); $_[0] .= "G"; r("arg", $a, $_[0]) }; $f->(add("x")); r("buf", $buf);
{ my $r = \add("x"); $$r = 10; r("ref", $$r, ref $r, $buf); my $t = \add("t"); $$t .= "MORE"; add("n"); r("ref .=", $$t, $buf) } sub mod { $_[0] = 12 } mod(add("m")); r("mod", $buf);
{ package O; sub emit { $_[0]{out} .= $_[1] } } my $o = bless { out => "o" x 250 }, "O"; my $e = $o->emit("1"); $o->emit("2"); r("method", $e, $o->{out}); my $c = sub { $buf .= $_[0] }; my $y = $c->("C"); $c->("D"); r("closure", $y, $buf);
my $v = eval { add("E") }; add("e"); r("eval", $v); for my $i (add("i")) { $i .= "W"; r("for", $i, $buf) } push my @a, add("P"); add("u"); $a[0] .= "!"; r("push", @a, $buf);
our $g = "g" x 250; sub gl { local $g = "l" x 250; $g .= $_[0] } my $w = gl("1"); r("local", $w, $g); { my $n = "1" x 250; my $fn = sub { $n .= 0 }; r("num", $fn->() > 1 ? 1 : 0) } my @w = map { add($_) } "a", "b"; r("map", @w); my $z = add("cp"); my $z2 = $z; $z2 .= "2"; $z .= "1"; r("copies", $z, $z2); undef $z; r("undef", $z);
END_SRC
kept|301:zzzzx|302:zzzx1
list|303:zzx1a|304:zx1ab
my list|306:1abqp|307:abqpq
use|310:pqrxy|310|1|1|1|313|315:xwkIs
key|316:wkIsK
arg|318:IsKkx|319:sKkxG
buf|319:sKkxF
ref|10|SCALAR|320:KkxFx
ref .=|325:tMORE|322:xFxtn
mod|323:Fxtnm
method|251:oooo1|252:ooo12
closure|324:xtnmC|325:tnmCD
eval|326:nmCDE
for|329:DEeiW|328:CDEei
push|330:EeiP!|330:EeiPu
local|251:llll1|250:ggggg
num|1
map|331:eiPua|332:iPuab
copies|335:abcp1|335:abcp2
undef|U
END_EXP

answers(<<'END_SRC', <<'END_EXP', '#6788 / #6784 answers: readdir / telldir / seekdir; sprintf\'s * and explicit-index arguments');
use strict; no warnings; use File::Temp qw(tempdir); my $d = tempdir(CLEANUP => 1); for (1 .. 12) { open my $f, ">", "$d/f$_" }
opendir(my $h, $d) or die; my @s; while (defined(my $e = readdir $h)) { push @s, $e } print scalar(@s), "\n"; rewinddir $h; my $a = readdir $h; my @r = readdir $h; print "$a @r" eq "@s" ? 1 : 0, scalar(my @n = readdir $h), "\n";
rewinddir $h; readdir $h for 1 .. 5; my $t = telldir $h; my $n = readdir $h; readdir $h; seekdir $h, $t; print $n eq readdir($h) ? 1 : 0, "\n"; closedir $h; print defined(readdir $h) ? 1 : 0, "\n";
my @a = (3, "x", 7); print join("|", sprintf("%*d", 5, 42), sprintf("%-*s", 6, "ab"), sprintf("%.*f", 2, 3.14159), sprintf("%*vd", ":", "1.2"), sprintf("%v02x", "abc"), sprintf("%2\$s %1\$s", "a", "b"), sprintf("%s-%s-%s", @a), sprintf("%*3\$d", 5, 6, 7), sprintf("%.*2\$f", 3.14159, 3)), "\n"; printf "%s,%s\n", @a[0, 1];
END_SRC
14
10
1
0
   42|ab    |3.14|49:46:50|61.62.63|b a|3-x-7|      5|3.142
3,x
END_EXP

answers(<<'END_SRC', <<'END_EXP', '#6921 answers: a reference is ONE argument of sprintf and every printf spelling (each kind, blessed, overloaded, %d, an alias); an array, a hash, a tied one spread');
use strict; no warnings; { package B; sub new{bless [5,6],shift} package OV; use overload '""'=>sub{"ov<$_[0][0]>"},'0+'=>sub{42},fallback=>1; package OH; use overload '""'=>sub{'oh'}; }
sub mm { my $s=join'~',@_; $s=~s/0x[0-9a-f]+/0xA/g; print "$s\n" } my @a=(1,2); my %h=(k=>'v'); my $r=[7,8]; my $e=[]; my $x=5; my $b=B->new; my $o=bless[9,10],'OV'; my $oh=bless{q=>1},'OH';
mm(sprintf("%s",$r),sprintf("%s",[1,2]),sprintf("%s",{a=>1}),sprintf("%s",\%h),sprintf("%s",sub{1}),sprintf("%s",\$x),sprintf("%s",\"lit"),sprintf("%s",\$r),sprintf("%s",$b),sprintf("%s",$o),sprintf("%s",$oh),sprintf("%s",$e),sprintf("%s",\@a));
mm(sprintf("%s|%s",[1,2],"x"),sprintf("%s|%s","x",[1,2]),sprintf("%s|%s|%s",$r,$e,"z"),sprintf('%2$s|%1$s',$r,"x"),sprintf("%s %s",$b,"x"),sprintf("%s %s",$o,"x"),sprintf("%-20s|%s",$oh,"x"),sprintf("%d-%s",3,[1]),sprintf("%*d|%s",4,7,$r));
for my $q ($r,\%h,sub{2},\$x,$b,[1]) { print sprintf("%d",$q)==0+$q?1:0, sprintf("%x",$q) eq sprintf("%x",0+$q)?1:0, sprintf("%s",$q) eq "$q"?1:0 } print sprintf("%d",$o),"\n";
mm(sprintf("%s-%s",@a),sprintf("%s-%s-%s",@a,3),sprintf("%s-%s",%h),sprintf("%s-%s-%s",0,%h),sprintf("%s-%s",@$r),sprintf("%s=%s",%{{c=>3}}),sprintf("%s-%s",map{$_*2}@a),sprintf("%s-%s",@h{'k','k'}),sprintf("%s-%s",@{[1,[2]]}),sprintf("%s%s",(3,4)),sprintf("%s-%s",sub{@a}->()),sprintf("%s-%s",@a[1,0]),sprintf("%s-%s",(grep{1}@a)),sprintf("%s",scalar(@a)),sprintf("%s",splice(@{[1,2]},0,1)));
my @n=($r,"t"); mm(sprintf("%s|%s",@n)); my %hh=(r=>$r); mm(sprintf("%s|%s",$hh{r},"u"),sprintf("%s|%s",$n[0],"u"),sprintf("%s",$hh{r}[1])); my ($p,$q)=@n; for my $al (@n){ mm(sprintf("%s|%s",$al,"w")) } sub f{ return $r } mm(sprintf("%s|%s",f(),"w")); sub g{ sprintf shift, @_ } mm(g("%s|%s",$r,"y")); sub av{ sprintf("%s|%s",$_[0],"y") } mm(av($r)); my @un; $un[2]='c'; mm(sprintf("%s|%s|%s",@un));
our @tie; { package T; require Tie::Array; our @ISA='Tie::StdArray'; package TH; require Tie::Hash; our @ISA='Tie::StdHash' } tie @tie,'T'; @tie=('p','q'); tie my %th,'TH'; %th=(z=>1); mm(sprintf("%s-%s",@tie),sprintf("%s-%s",%th),sprintf("%s|%s",\@tie,"x"));
{ my $cap=''; open my $fh,'>',\$cap; printf $fh "%s|%s;",$r,"x"; printf {$fh} "%s|%s;",[1],"x"; printf $fh "%s-%s;",@a; printf $fh "%s-%s;",%h; printf $fh ("%s|%s;",$b,$o); my @l=("%s|%s;",$r,"L"); printf $fh @l; $fh->printf("%s|%s;",$r,"M") if $fh->can('printf'); close $fh; mm($cap); my $old=select; printf STDOUT "%s\n", ref($r)||'n'; printf("%s\n",(sprintf("%s",$r) eq "$r")?1:0); } use IO::Handle; { open my $fh,'>',\my $c; $fh->printf("%s|%s",$r,"io"); $fh->close; mm($c) }
END_SRC
ARRAY(0xA)~ARRAY(0xA)~HASH(0xA)~HASH(0xA)~CODE(0xA)~SCALAR(0xA)~SCALAR(0xA)~REF(0xA)~B=ARRAY(0xA)~ov<9>~oh~ARRAY(0xA)~ARRAY(0xA)
ARRAY(0xA)|x~x|ARRAY(0xA)~ARRAY(0xA)|ARRAY(0xA)|z~x|ARRAY(0xA)~B=ARRAY(0xA) x~ov<9> x~oh                  |x~3-ARRAY(0xA)~   7|ARRAY(0xA)
11111111111111111142
1-2~1-2-3~k-v~0-k-v~7-8~c=3~2-4~v-v~1-ARRAY(0xA)~34~1-2~2-1~1-2~2~1
ARRAY(0xA)|t
ARRAY(0xA)|u~ARRAY(0xA)|u~8
ARRAY(0xA)|w
t|w
ARRAY(0xA)|w
ARRAY(0xA)|y
ARRAY(0xA)|y
||c
p-q~z-1~ARRAY(0xA)|x
ARRAY(0xA)|x;ARRAY(0xA)|x;1-2;k-v;B=ARRAY(0xA)|ov<9>;ARRAY(0xA)|L;ARRAY(0xA)|M;
ARRAY
1
ARRAY(0xA)|io
END_EXP


# TIMED: each part's CPU beside perl's in the same run (on the base: read 47 s,
# rindex 1.5 s, the live readers 0.7 s, sprintf 0.5 s, the last-statement append 2.2 s).
{
    my $src = <<'END_SRC';
use strict; no warnings; use File::Temp qw(tempfile); my ($o, $f) = tempfile(UNLINK => 1); print $o "x" x 99, "\n" for 1 .. 60000; close $o; my $c = 0;
sub t { my ($n, $code) = @_; my $t0 = (times)[0]; $code->(); printf "%s %.2f\n", $n, (times)[0] - $t0 }
t("read", sub { my $b = ""; my %h = (b => ""); for my $p (\$b, \$h{b}) { open my $h, "<", $f; 1 while read($h, $$p, 4096, length $$p) } open my $h, "<", $f; my $q = { b => "" }; 1 while sysread($h, $q->{b}, 4096, length $q->{b}); $c += length($b) + length($q->{b}) });
t("rindex", sub { my $s = "ab" x 12000; my $p = length $s; while ($p > 0 && ($p = rindex($s, "b", $p - 1)) >= 0) { $c++ } });
t("live", sub { my %h = (b => ""); my $q = { b => "" }; my $p = 0; for (1 .. 12000) { $h{b} .= "line $_\n"; $q->{b} .= "line $_\n"; $c++ if $h{b}; $c++ if $q->{b} eq "x"; while ((my $n = index($q->{b}, "\n", $p)) >= 0) { $p = $n + 1; $c++ } } });
t("sprintf", sub { my $s = sprintf("%s," x 30000, 1 .. 30000); $c += length $s });
my $buf = ""; sub add { $buf .= $_[0] } t("leave", sub { add("abcd") for 1 .. 50000; $c += length $buf });
print "answer $c\n";
END_SRC
    my $file = src_file($src);
    my %perl = `$^X $file` =~ /^(\w+) ([\d.]+)$/mg;
    my $out  = run_pl($src);
    my %pcl  = $out =~ /^(\w+) ([\d.]+)$/mg;
    is($pcl{answer}, $perl{answer}, 's553b timed: the answer is perl\'s');
    for my $part (qw(read rindex live sprintf leave)) {
        my $bound = 8 * $perl{$part} + 0.5;
        cmp_ok($pcl{$part} // 1e9, '<', $bound, sprintf('s553b timed: %s in %.2f s (perl %.2f s)', $part, $pcl{$part} // -1, $perl{$part}));
    }
}

done_testing();
