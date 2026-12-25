#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# perf-levers-08.t — perf round 39 (s507p, docs/faster-codegen-suggestions.md
# §0.2w).  RUNTIME levers: the generated code is unchanged, so each lever's
# MECHANISM row reads the loaded runtime (it fails on the round's base), and
# its ANSWER rows run a program and compare with perl 5.40.3's own output
# (probed; the expected text below IS perl's).
#
#   #2539 one predicate for box-set's two pos() resets (%p-clear-match-pos):
#         a store asks the table only when some pos() exists;
#   #2637 %p-tied refuses a NON-EMPTY container before the weak tie table
#         (a tied container is an empty shell), so one live tie no longer
#         costs every untied container a weak-table lookup.
#   #2111 an in-memory filehandle owns a PRIVATE buffer; its scalar answers
#         simple-string snapshots (a :memfh magic cell), so no later print
#         changes a copy, an element, a hash value or a hash key.
#   #2115 (a) a readline record is a simple string; (c) `.=` on a scalar,
#         a hash / array element or a deref element appends IN PLACE once the
#         string is long (a :strbuf cell answering snapshots), so 200k
#         appends are linear and no copy, key, element or closure changes.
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

sub run_pl {
    my ($src) = @_;
    my $file = src_file($src);
    my $cl = PCLCore::transpile(qq{$pl2cl $file});
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^(?:caught |compilation unit|-->|==>|PCL Runtime loaded).*\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

# Every line of EXPECTED must appear, whole, in OUT, in order and alone.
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

# ─────────────────────────────────────────────────────────────────────────────
# MECHANISM (runtime reads)
# ─────────────────────────────────────────────────────────────────────────────
my $mech = lisp_out(<<'LISP');
(format t "clearpos ~a~%" (and (fboundp '%p-clear-match-pos) t))
(format t "tiedshape ~a~%"
  (and (search "%p-tie-shell-shape-p"
               (string-downcase (prin1-to-string (macroexpand-1 '(%p-tied x)))))
       t))
(format t "memfh ~a~%"
  (let* ((b (make-p-box "x")) (fh (make-p-box *p-undef*)))
    (%p-open-memory fh ">" b)
    (let ((c (p-box-value b)))
      (list (and (p-magic-cell-p c) (p-magic-cell-kind c))
            (simple-string-p (unbox b))))))
(format t "shapes ~a~%"
  (list (%p-tie-shell-shape-p (make-hash-table))
        (%p-tie-shell-shape-p (let ((h (make-hash-table))) (setf (gethash :__class__ h) "C") h))
        (%p-tie-shell-shape-p (let ((h (make-hash-table :test 'equal)))
                                (setf (gethash "a" h) 1 (gethash "b" h) 2) h))
        (%p-tie-shell-shape-p (make-array 0 :adjustable t :fill-pointer 0))
        (%p-tie-shell-shape-p (make-array 2 :adjustable t :fill-pointer 2))
        (%p-tie-shell-shape-p "")
        (%p-tie-shell-shape-p (make-p-box 1))))
(format t "records ~a~%"
  (list (simple-string-p (%p-read-record (make-string-input-stream (format nil "ab~%cd")) (string #\Newline)))
        (simple-string-p (%p-read-record (make-string-input-stream "abXYcd") "XY"))
        (simple-string-p (%p-read-record (make-string-input-stream "abcd") nil))))
(format t "strbuf ~a~%"
  (let* ((b (make-p-box (make-string 300 :initial-element #\a))))
    (%p-append-box b "x")
    (%p-append-box b "y")
    (list (p-magic-cell-kind (p-box-value b)) (simple-string-p (unbox b)) (length (unbox b))
          (p-magic-cell-p (p-box-value (%p-append-box (make-p-box "s") "t"))))))
(format t "livelen ~a~%"
  (let* ((b (make-p-box "")) (fh (make-p-box *p-undef*)))
    (%p-open-memory fh ">" b)
    (let ((s (p-get-stream fh)))
      (write-string "abcd" s)
      (let ((n (p-length b)))
        (list n (null (psos-snap s)) (p-length (let ((x (make-p-box (make-string 300 :initial-element #\z)))) (%p-append-box x "q"))))))))
(format t "elemlen ~a~%"
  (funcall
   (compile nil
            '(lambda ()
              (let ((h (make-hash-table :test 'equal))
                    (a (make-array 1 :adjustable t :fill-pointer 1 :initial-element "")))
                (setf (gethash "u" h) (make-string 250 :initial-element #\a))
                (%p-hash-append h "u" "b")
                (%p-array-append a 0 (make-string 250 :initial-element #\c))
                (%p-array-append a 0 "d")
                (let ((hsb (p-magic-cell-data (p-box-value (gethash "u" h))))
                      (asb (p-magic-cell-data (p-box-value (aref a 0)))))
                  (list (p-length (p-gethash h "u")) (null (p-strbuf-snap hsb))
                        (p-length (p-aref a 0)) (null (p-strbuf-snap asb))
                        (p-length (p-gethash h "none")) (p-length (p-aref a 5)))))))))
LISP
like($mech, qr/^clearpos T$/mi,
     '#2539: box-set\'s two pos() resets share %p-clear-match-pos');
like($mech, qr/^tiedshape T$/mi,
     '#2637: %p-tied asks the shell-shape test before the weak tie table');
like($mech, qr/^memfh \(MEMFH T\)$/mi,
     '#2111: a writable in-memory handle owns its buffer; the scalar holds a :memfh cell answering a simple-string snapshot');
like($mech, qr/^shapes \(T T NIL T NIL NIL NIL\)$/mi,
     '#2637: only an empty vector or a hash of at most one entry can be a tied shell');
like($mech, qr/^records \(T T T\)$/mi,
     '#2115 (a): a readline record is a SIMPLE string (line, multi-char separator, slurp), so a store keeps it without a snapshot');
like($mech, qr/^strbuf \(STRBUF T 302 NIL\)$/mi,
     '#2115 (c): a long string appended with .= lives in a :strbuf cell whose reads are simple snapshots; a short one stays plain');
like($mech, qr/^livelen \(4 T 301\)$/mi,
     '#2111 / #2115: length() of a :memfh or :strbuf scalar reads the live buffer and takes no snapshot');
like($mech, qr/^elemlen \(251 T 251 T UNDEF UNDEF\)$/mi,
     '#2115: length($h{k}) / length($a[i]) of a :strbuf element reads the live buffer and takes no snapshot; a missing element is undef');

# ─────────────────────────────────────────────────────────────────────────────
# ANSWERS (perl's)
# ─────────────────────────────────────────────────────────────────────────────
answers(<<'PERL', <<'EXPECTED', '#2539: a store resets pos() on both store arms');
my $s = "aaa"; $s =~ /a/g; print "p1 ", pos($s), "\n";
$s = "bbbb"; print "fast ", (defined pos($s) ? "def" : "undef"), "\n";
$s =~ /b/g; $s =~ /b/g; print "p2 ", pos($s), "\n";
my $t = "cc"; $s = $t; print "general ", (defined pos($s) ? "def" : "undef"), "\n";
$s =~ /c/g; my $r = [1]; $s = $r; print "ref ", (defined pos($s) ? "def" : "undef"), "\n";
my $u = "zz"; my $n = 0; $n++ while $u =~ /z/g; print "loop $n\n";
my $w = "abab"; my @p; while ($w =~ /b/g) { push @p, pos($w) } $w = "x"; print "w @p ", (defined pos($w) ? "def" : "undef"), "\n";
PERL
p1 1
fast undef
p2 2
general undef
ref undef
loop 2
w 2 4 undef
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2637: untied containers beside a live tie, and the tied ones');
require Tie::Hash; require Tie::Array;
my %one = (a => 1); my %empty; my @emp; my @full = (1, 2);
my $obj = bless {}, 'Foo'; my $obj1 = bless { x => 1 }, 'Foo';
my %pre = (h => 9); tie my %t, 'Tie::StdHash'; $t{x} = 1; $t{y} = 2;
tie my @ta, 'Tie::StdArray'; push @ta, 3, 4;
tie %pre, 'Tie::StdHash';
print "t ", join(",", map { "$_=$t{$_}" } sort keys %t), "\n";
print "ta ", join(",", @ta), " n=", scalar(@ta), "\n";
print "pre tied ", (exists $pre{h} ? "has-h" : "no-h"), " n=", scalar(keys %pre), "\n";
$pre{z} = 3; print "pre z ", $pre{z}, "\n";
$one{b} = 2; print "one ", join(",", sort keys %one), "\n";
$empty{q} = 1; print "empty ", join(",", keys %empty), "\n";
push @emp, 5; print "emp @emp\n"; push @full, 3; print "full @full\n";
my @c = @full; my %c = %one; print "copies ", scalar(@c), " ", scalar(keys %c), "\n";
$obj->{k} = 1; print "obj ", ref($obj), " ", join(",", keys %$obj), "\n";
print "obj1 ", $obj1->{x}, "\n";
print "tied? ", (tied(%t) ? 1 : 0), (tied(%one) ? 1 : 0), (tied(@ta) ? 1 : 0), (tied(@emp) ? 1 : 0), (tied(%empty) ? 1 : 0), "\n";
my $bt = bless {}, 'Bar'; tie %$bt, 'Tie::StdHash'; $bt->{m} = 4; print "blessed tied ", ref($bt), " ", $bt->{m}, " ", (tied(%$bt) ? 1 : 0), "\n";
untie %pre; print "pre after untie ", join(",", map { "$_=$pre{$_}" } sort keys %pre), "\n";
untie @ta; print "ta after untie n=", scalar(@ta), "\n";
tie my @ta2, 'Tie::StdArray'; @ta2 = (1, 2, 3); print "ta2 ", shift(@ta2), " ", scalar(@ta2), "\n";
PERL
t x=1,y=2
ta 3,4 n=2
pre tied no-h n=0
pre z 3
one a,b
empty q
emp 5
full 1 2 3
copies 3 2
obj Foo k
obj1 1
tied? 10100
blessed tied Bar 4 1
pre after untie h=9
ta after untie n=0
ta2 1 2
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2111: an in-memory handle\'s writes never reach a copy, an element, a hash value or KEY');
use strict; use warnings;
my $n = 0;
sub show { my ($tag, @v) = @_; $n++; print "$n $tag: ", join(" | ", map { defined $_ ? "[" . ($_ =~ s{\0}{0}gr) . "]" : "undef" } @v), "\n" }

# 1. the #2111 reproducer
{ my $buf = ""; open my $fh, ">", \$buf or die; print $fh "a";
  my $copy = $buf; my @arr = ($buf); my %h = (k => $buf); my %kk; $kk{$buf} = 1;
  print $fh "b"; close $fh;
  show("repro", $copy, $arr[0], $h{k}, join(",", keys %kk), (exists $kk{"a"} ? "key-a" : "no-key-a"), $buf); }
# 2. every mode
for my $mode (">", ">>", "+<", "+>", "+>>") {
  my $buf = "XYZ"; open my $fh, $mode, \$buf or die "$mode: $!";
  print $fh "ab"; my $mid = $buf; print $fh "cd";
  show("mode $mode", $mid, $buf, tell($fh)); close $fh; show("mode $mode closed", $buf);
}
# 3. read mode
{ my $buf = "l1\nl2\n"; open my $fh, "<", \$buf or die; my $l = <$fh>; $buf = "changed\n"; my $l2 = <$fh>;
  show("read", $l, $l2, $buf); }
# 4. reads between prints: length, regex, substr, element, hash key, value
{ my $buf; open my $fh, ">", \$buf or die; my (@len, @m, @el, %hk, %hv);
  for my $i (1 .. 4) { print $fh "x$i"; push @len, length $buf; push @m, ($buf =~ /x(\d)$/ ? $1 : "-");
    push @el, $buf; $hk{$buf} = $i; $hv{$i} = $buf; }
  show("between", "@len", "@m", "@el", join(",", map { "$_=$hk{$_}" } sort keys %hk), join(",", map { "$_=$hv{$_}" } sort keys %hv));
  show("hk exists", (exists $hk{"x1"} ? 1 : 0), (exists $hk{"x1x2"} ? 1 : 0)); }
# 5. seek / tell / truncate
{ my $buf = ""; open my $fh, "+>", \$buf or die; print $fh "hello world";
  my $snap = $buf; seek($fh, 0, 0); print $fh "J"; show("seek", $snap, $buf, tell($fh));
  seek($fh, 0, 2); show("tell end", tell($fh)); seek($fh, 15, 0); print $fh "!"; (my $vis = $buf) =~ s/\0/0/g; show("gap", $vis, length $buf);
  truncate($fh, 3); ($vis = $buf) =~ s/\0/0/g; show("truncate", $vis, length $buf); }
# 6. a write through the scalar while the handle is open
{ my $buf = ""; open my $fh, ">", \$buf or die; print $fh "ab"; $buf .= "x"; print $fh "c"; show("dot-eq", $buf);
  $buf = ""; print $fh "d"; (my $vis = $buf) =~ s/\0/0/g; show("assign-empty", $vis, length $buf);
  $buf = "QQQQQQ"; print $fh "e"; show("assign-long", $buf); my $c = $buf; print $fh "f"; show("copy after", $c, $buf); }
# 7. close and reopen
{ my $buf = ""; open my $fh, ">", \$buf or die; print $fh "one"; close $fh; my $c1 = $buf;
  open $fh, ">>", \$buf or die; print $fh "two"; my $c2 = $buf; print $fh "three"; close $fh;
  show("reopen", $c1, $c2, $buf); }
# 8. references, ref(), defined, numeric
{ my $buf; open my $fh, ">", \$buf or die; print $fh "42"; my $r = \$buf; show("ref", ref($r), $$r, defined($buf) ? 1 : 0, $buf + 1);
  my $sref = $r; print $fh "7"; show("ref after", $$sref, $buf * 2); }
# 9. printf / say / syswrite / write via select
{ my $buf = ""; open my $fh, ">", \$buf or die; printf $fh "%03d", 7; my $a = $buf; { local $\ = "\n"; print $fh "z" } my $b = $buf;
  my $old = select($fh); $| = 1; print "sel"; select($old); show("printf", $a, $b, $buf); }
# 10. two handles on one scalar
{ my $buf = ""; open my $f1, ">", \$buf or die; print $f1 "aaa"; open my $f2, ">>", \$buf or die; print $f2 "B"; print $f1 "c";
  show("two", $buf); }
# 11. pushed onto an array, sorted, joined, interpolated, passed to a sub that keeps it
{ my @keep; sub keep { push @keep, $_[0]; my $x = $_[0]; push @keep, $x } my $buf = ""; open my $fh, ">", \$buf or die;
  print $fh "p"; keep($buf); my $s = "<$buf>"; my $j = join("-", $buf, $buf); print $fh "q";
  show("kept", @keep, $s, $j, $buf); }
# 12. chomp / chop / s/// / tr on the scalar while open
{ my $buf = ""; open my $fh, ">", \$buf or die; print $fh "line\n"; chomp $buf; print $fh "X"; show("chomp", $buf);
  $buf =~ s/l/L/; print $fh "Y"; show("subst", $buf); (my $t = $buf) =~ tr/a-z/A-Z/; show("tr", $t, $buf); }
# 13. a closure capturing the scalar, a returned value
{ my $buf = ""; open my $fh, ">", \$buf or die; my $get = sub { $buf }; print $fh "c1"; my $v1 = $get->();
  sub ret { return $_[0] } my $rv = ret($buf); print $fh "c2"; show("closure", $v1, $rv, $get->()); }
our $g = ""; { open my $fh, ">", \$g or die; print $fh "g1"; { local $g = "L"; show("local inside", $g) } print $fh "g2"; show("local after", $g); }
PERL
1 repro: [a] | [a] | [a] | [a] | [key-a] | [ab]
2 mode >: [ab] | [abcd] | [4]
3 mode > closed: [abcd]
4 mode >>: [XYZab] | [XYZabcd] | [7]
5 mode >> closed: [XYZabcd]
6 mode +<: [abZ] | [abcd] | [4]
7 mode +< closed: [abcd]
8 mode +>: [ab] | [abcd] | [4]
9 mode +> closed: [abcd]
10 mode +>>: [XYZab] | [XYZabcd] | [7]
11 mode +>> closed: [XYZabcd]
12 read: [l1
] | [nged
] | [changed
]
13 between: [2 4 6 8] | [1 2 3 4] | [x1 x1x2 x1x2x3 x1x2x3x4] | [x1=1,x1x2=2,x1x2x3=3,x1x2x3x4=4] | [1=x1,2=x1x2,3=x1x2x3,4=x1x2x3x4]
14 hk exists: [1] | [1]
15 seek: [hello world] | [Jello world] | [1]
16 tell end: [11]
17 gap: [Jello world0000!] | [16]
18 truncate: [Jello world0000!] | [16]
19 dot-eq: [abc]
20 assign-empty: [000d] | [4]
21 assign-long: [QQQQeQ]
22 copy after: [QQQQeQ] | [QQQQef]
23 reopen: [one] | [onetwo] | [onetwothree]
24 ref: [SCALAR] | [42] | [1] | [43]
25 ref after: [427] | [854]
26 printf: [007] | [007z
] | [007z
sel]
27 two: [aaac]
28 kept: [p] | [p] | [<p>] | [p-p] | [pq]
29 chomp: [line0X]
30 subst: [Line0XY]
31 tr: [LINE0XY] | [Line0XY]
32 closure: [c1] | [c1] | [c1c2]
33 local inside: [L]
34 local after: [g1g2]
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2115 (c): copies, keys, elements, closures, pos, local and evaluation order around an in-place .=');
my $B = "b" x 250; our ($g); my $n = 0;
sub show { my ($tag, @v) = @_; $n++; print "$n $tag: ", join(" | ", map { !defined $_ ? "undef" : length($_) > 20 ? length($_) . ":" . substr($_, -4) : "[$_]" } @v), "\n" }
$g = $B; $g .= "1"; my $c2 = $g; $g .= "2"; show("pkg copy", $c2, $g);
my %h = (k => $B); $h{k} .= "1"; my $c3 = $h{k}; $h{k} .= "2"; show("helem copy", $c3, $h{k});
my @a = ($B); $a[0] .= "1"; my $c4 = $a[0]; $a[0] .= "2"; show("aelem copy", $c4, $a[0]);
my $o = { buf => $B }; $o->{buf} .= "1"; my $c5 = $o->{buf}; $o->{buf} .= "2"; show("deref copy", $c5, $o->{buf});
my %k; $g = $B; $g .= "x"; $k{$g} = 1; push my @keep, $g; $g .= "y"; show("key push", (exists $k{$B . "x"} ? "yes" : "no"), $keep[0], $g);
my $get = sub { $g }; $g .= "c1"; my $v1 = $get->(); $g .= "c2"; show("closure", $v1, $get->());
$g = "a" x 220; $g .= "ab"; $g =~ /a/g; my $p1 = pos($g); $g .= "c"; show("pos", $p1, pos($g));
$g = $B; $g .= "s"; $g .= $g; show("self append", $g);
sub gb { $g = $B; "W" } $g = "short"; $g .= gb(); show("order", $g);
$g = $B; $g .= "L"; { local $g = "in"; $g .= "side"; show("local in", $g); } $g .= "M"; show("local out", $g);
$o->{buf} .= "end\n"; chomp $o->{buf}; $o->{buf} =~ s/d$/D/; show("chomp s///", $o->{buf}, ref(\$o->{buf}));
my $d = delete $h{k}; show("delete", $d, scalar(keys %h));
PERL
1 pkg copy: 251:bbb1 | 252:bb12
2 helem copy: 251:bbb1 | 252:bb12
3 aelem copy: 251:bbb1 | 252:bb12
4 deref copy: 251:bbb1 | 252:bb12
5 key push: [yes] | 251:bbbx | 252:bbxy
6 closure: 254:xyc1 | 256:c1c2
7 pos: [1] | undef
8 self append: 502:bbbs
9 order: 251:bbbW
10 local in: [inside]
11 local out: 252:bbLM
12 chomp s///: 255:2enD | [SCALAR]
13 delete: 252:bb12 | [0]
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2115 (c): .= evaluates its right side BEFORE reading the element (perl\'s concat order), the key once, and vivifies');
my %h = (k => "a"); sub f { $h{k} = "Z"; "v" } $h{k} .= f(); print "$h{k}\n";
my @a = ("a"); sub g { $a[0] = "Y"; "w" } $a[0] .= g(); print "$a[0]\n";
my $r = { k => "b" }; sub q1 { $r->{k} = "X"; "u" } $r->{k} .= q1(); print "$r->{k}\n";
my $calls = 0; sub key { $calls++; "k" } $h{key()} .= "1"; print "$h{k} $calls\n";
my %e; $e{new} .= "x"; print exists $e{new} ? "viv $e{new}\n" : "none\n";
my @n; $n[3] .= "y"; print scalar(@n), " $n[3]\n"; $n[-1] .= "z"; print "$n[3]\n";
my $u; $u->{a}{b} .= "deep"; print "$u->{a}{b}\n";
my %num = (n => 5); $num{n} .= 1; print "$num{n}\n";
my $big = { b => "q" x 300 }; sub h2 { $big->{b} = "short"; "S" } $big->{b} .= h2(); print length($big->{b}), " ", substr($big->{b}, 0, 6), "\n";
PERL
Zv
Yw
Xu
Zv1 1
viv x
4 y
yz
deep
51
6 shortS
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2115 (c): $$r .= through a hard reference appends to the referent (evaluated once); symbolic, vivifying, non-scalar and substr-lvalue operands keep their rules');
my $B = "d" x 250; my $x = $B; my $r = \$x; $$r .= "1"; my $c = $x; $$r .= "2"; ${$r} .= "3"; print length($c), " ", length($x), " ", substr($x, -3), "\n";
my $u; $$u .= "viv"; print ref($u), " $$u\n";
our $pkg = $B; { no strict 'refs'; ${"pkg"} .= "S"; } print length($pkg), substr($pkg, -1), "\n";
my @a = (1); my $ar = \@a; my $ok = eval { $$ar .= "x"; 1 }; print $ok ? "lived\n" : "died: " . ($@ =~ /Not a SCALAR reference/ ? "not scalar ref" : $@) . "\n";
my $s = "abcdefghij"; my $sr = \substr($s, 2, 3); $$sr .= "XY"; print "$s\n";
my $calls = 0; sub rr { $calls++; $r } ${rr()} .= "Z"; print "$calls ", substr($x, -1), "\n";
PERL
251 253 123
SCALAR viv
251S
died: not scalar ref
abcdeXYfghij
1 Z
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2115: length() of a hash / array ELEMENT that holds a buffer cell is the live length; copies, plain, missing and in-memory-handle elements keep perl\'s answers');
my %h = (n => 12345, s => "abc", e => ""); my @a = (12345, undef, "xy");
print join(",", map { defined length($h{$_}) ? length($h{$_}) : "U" } qw(n s e none)), " ",
      join(",", map { defined length($a[$_]) ? length($a[$_]) : "U" } 0, 1, 2, 9, -1), "\n";
$h{b} = "q" x 250; $h{b} .= "x" for 1..10; my $c = $h{b}; $h{b} .= "more"; print length($c), " ", length($h{b}), "\n";
$a[5] = "w" x 250; $a[5] .= "yz" for 1..3; print length($a[5]), " ", length($a[-1]), "\n";
open my $fh, '>', \$h{m} or die; print $fh "abcdef"; print length($h{m}), " "; print $fh "gh"; print length($h{m}), "\n"; close $fh;
$h{b} = "short"; print length($h{b}), "\n";
PERL
5,3,0,U 5,U,2,U,2
260 264
256 256
6 8
5
EXPECTED

answers(<<'PERL', <<'EXPECTED', '#2115 (s509 review F1): PLACE .= VALUE reads a variable index / key BEFORE the value runs, below and above the buffer threshold');
for my $len (0, 300) {
  my $p = "p" x $len;
  my @a = ("${p}z", "${p}y"); my $i = 0; $a[$i] .= ++$i; print length($a[0]), substr($a[0], -2), " ", length($a[1]), substr($a[1], -1), " i=$i\n";
  my %h = (a => "${p}q", b => "${p}r"); my $key = "a"; $h{$key} .= ($key = "b"); print substr($h{a}, -2), " ", substr($h{b}, -2), "\n";
  my $r = ["${p}m", "${p}n"]; my $n = 0; $r->[$n] .= ++$n; print substr($r->[0], -2), " ", substr($r->[1], -2), "\n";
  my @l = ("${p}one\\", "two", "three"); my $j = 0; $l[$j] .= $l[++$j]; print substr($l[0], -5), " $j\n";
  my %o = (k => "${p}x"); my $kk = "k"; my $v = "V"; $o{$kk} .= $v; $o{$kk} .= "L"; print substr($o{k}, -3), "\n";
}
PERL
2z1 1y i=1
qb r
m1 n
e\two 1
xVL
302z1 301y i=1
qb pr
m1 pn
e\two 1
xVL
EXPECTED

# ─────────────────────────────────────────────────────────────────────────────
# s555j: A WRITE INTO PART OF A STRING.  #6780: substr (4-argument, lvalue),
# chop and read at an offset edit a long string's :strbuf buffer in place --
# a cut at either end only moves the buffer's window -- under THE ONE WRITE
# RULE: a character someone else may read is never written, the text moves
# first.  #6591: vec writes there too, and vec / `use bytes` know which
# characters were already found to be bytes instead of scanning the string.
# ─────────────────────────────────────────────────────────────────────────────
my $part = lisp_out(<<'LISP');
(defun data-of (box) (values (%p-str-window (p-strbuf-buf (%p-strbuf-of (p-box-value box))))))
(let* ((b (make-p-box (make-string 1000 :initial-element #\a)))
       (s (progn (p-substr b 0 1 "Z") (p-box-value b))))   ; the first write: a plain string
  (format t "cut ~a~%"
          (list (simple-string-p s) (p-substr b 0 4 "") (p-chop b) (eq (data-of b) s) (length s) (p-length b)
                (progn (p-substr b 1 1 "X") (eq (data-of b) s))
                (count #\X s)
                (let ((d (data-of b))) (p-substr b 5 1 "X") (p-substr b 0 9 "") (eq (data-of b) d))))
  (let ((copy (%p-strbuf-copy (%p-strbuf-of (p-box-value b)))) (d (data-of b)))
    (p-substr b 0 1 "Q")
    (format t "copy ~a~%" (list (eq (data-of b) d) (char (unbox copy) 0) (char (unbox b) 0)))))
(let ((b (make-p-box (make-string 9000 :initial-element #\a))))
  (p-substr b 0 1 "Z")
  (loop while (> (p-length b) 300) do (p-substr b 0 100 ""))
  (format t "kept ~a~%" (list (p-length b) (<= (length (data-of b)) 1200) (p-box-sv b))))
(let ((b (make-p-box (make-string 1000 :initial-element #\a))) (s (make-string 500 :initial-element #\b)))
  (p-vec-set b 0 8 66) (p-vec-set b 1 8 66)
  (p-vec b 999 8)
  (format t "bytes ~a~%"
          (list (p-strbuf-narrow (%p-strbuf-of (p-box-value b)))
                (progn (p-substr b 2 1 (string (code-char 9786))) (%p-text-wide-p b))
                (progn (p-substr b 2 1 "c") (%p-text-wide-p b))
                (null (p-strbuf-snap (%p-strbuf-of (p-box-value b))))
                (eq (%p-as-octets s) s)
                (and (find s **p-octet-memo** :key (lambda (e) (and (consp e) (sb-ext:weak-pointer-value (car e))))) t))))
LISP
like($part, qr/^cut \(T Zaaa a T 1000 995 NIL 0 T\)$/mi,
     '#6780: the first partial write leaves a plain string; then a cut at either end copies nothing; the first write moves the text away from the shared string, the next ones stay in place');
like($part, qr/^copy \(NIL a Q\)$/mi,
     '#6780: a write after a lazy copy moves the text first: the copy keeps the old character');
like($part, qr/^kept \(300 T NIL\)$/mi,
     '#6780: a small rest keeps no large text alive: the vector is at most four times the text, and the box has let go of the old string');
like($part, qr/^bytes \(1000 T NIL T T T\)$/mi,
     '#6591: a vec read leaves the whole buffer known to be bytes, a wide replacement and its removal are seen, no snapshot is taken; a plain long string is scanned once');

# A window's bugs are SEQUENCE bugs: 2,500 seeded steps, each a partial write
# to a global, an element, a lexical or its reference, or something that can
# observe the window (reads past the cut, index, pos and \G, reverse, sprintf,
# eq, a hash key, utf8::upgrade, a copy taken before the cut, a reference,
# local, print, syswrite, match variables).  perl is asked, now.
{
    my $src = <<'PERL';
use strict; use warnings; $SIG{__WARN__} = sub { };   # the values are the subject; #7579
sub sig { my ($s) = @_; return 'undef' if !defined $s; my $h = 7; my $n = length $s;
  for my $c (unpack 'W*', $s) { $h = ($h * 31 + $c) % 1000003 } return "$n:$h" }
our $x = 4711; sub rnd { my ($n) = @_; $x = ($x * 1103 + 12345) % 1000003; return $n > 0 ? $x % $n : 0 }
our $g = ''; my %o = (b => ''); my @e = ('', ''); my $lex = ''; my $lexr = \$lex; my @held; my %seen;
sub keep { push @held, $_[0]; shift @held if @held > 5 }
sub show_g { return sig($g) }
sub edit {
  my $n = length $_[0]; my $k = rnd(14); my $p = 'p' x (1 + rnd(60));
  if ($k < 4) { $_[0] .= $p . chr(65 + rnd(26)) }
  elsif ($k < 7) { my $cut = substr($_[0], 0, rnd(30), ''); print 'cut ', sig($cut), "\n" }
  elsif ($k == 7) { substr($_[0], rnd($n), 1 + rnd(3)) = chr(97 + rnd(26)) x rnd(5) if $n }
  elsif ($k == 8) { substr($_[0], rnd($n + 1), rnd(6), "\x{263A}") if rnd(5) == 0 }
  elsif ($k == 9) { my $c = ''; $c .= chop $_[0] for 1 .. rnd(5); print 'chop ', sig($c), "\n" }
  elsif ($k == 10) { $_[0] .= "\n"; print 'chomp ', chomp($_[0]), ' ', sig($_[0]), "\n" }
  elsif ($k == 11) { if ($_[0] !~ /[^\x00-\x{ff}]/) { vec($_[0], rnd($n + 20), 8) = 48 + rnd(40) } }
  elsif ($k == 12) { substr($_[0], 0, 0, 'F' x rnd(9)) }
  else { open my $f, '<', \('z' x 200) or die; my $got = read($f, $_[0], 1 + rnd(90), rnd($n + 40)); print "read $got\n" }
}
sub look {
  my $n = length $_[0]; my $k = rnd(19);
  if ($k == 0) { print "len $n ", sig(substr($_[0], $n + 1, 5)), ' ', sig(substr($_[0], $n, 5)), ' ', sig(substr($_[0], -3)), "\n" }
  elsif ($k == 1) { print 'ix ', join(' ', index($_[0], 'A'), index($_[0], 'pp', rnd($n + 9)), rindex($_[0], 'p'), rindex($_[0], 'pA', rnd($n + 9)), index($_[0], '', $n + 5)), "\n" }
  elsif ($k == 2) { pos($_[0]) = rnd($n + 1); my $m = $_[0] =~ /\G(.)(.?)/gcs ? "$1$2" : 'no'; print 'G ', sig($m), ' ', pos($_[0]) // 'u', ' ', $_[0] =~ /\Gp+/gc ? "yes @-" : 'no', ' ', pos($_[0]) // 'u', "\n" }
  elsif ($k == 3) { pos($_[0]) = 5 if $n > 5; substr($_[0], 0, 2, '') if $n > 9; print 'pos ', pos($_[0]) // 'u', ' ', $_[0] =~ /\G(..)/g ? sig($1) : 'no', "\n"; pos($_[0]) = undef }
  elsif ($k == 4) { my $c = 0; $c += pos($_[0]) while $_[0] =~ /[A-Z]/g; print "g $c ", scalar(() = $_[0] =~ /p[A-Z]/g), "\n" }
  elsif ($k == 5) { print 'rev ', sig(scalar reverse $_[0]), ' ', sig(sprintf('%s|%.7s', $_[0], $_[0])), "\n" }
  elsif ($k == 6) { my $f = join '', split //, $_[0]; print 'eq ', ($_[0] eq $f ? 1 : 0), ($_[0] ne "${f}q" ? 1 : 0), ' ', $_[0] cmp "${f}q", ' ', $_[0] lt 'pp' ? 1 : 0, "\n" }
  elsif ($k == 7) { $seen{$_[0]}++; my ($s) = grep { $_ eq $_[0] } keys %seen; print 'key ', sig($s), ' ', $seen{$_[0]}, ' ', exists $seen{substr($_[0], 1)} ? 1 : 0, "\n"; %seen = () if keys %seen > 9 }
  elsif ($k == 8) { my $u = $_[0]; utf8::upgrade($u); print 'up ', $u eq $_[0] ? 1 : 0, ' '; my $ok = utf8::downgrade($u, 1); print $ok ? 1 : 0, ' ', sig($u), "\n"; utf8::upgrade($_[0]); utf8::downgrade($_[0], 1) }
  elsif ($k == 9) { my $before = $_[0]; substr($_[0], 0, 11, ''); my $mid = $_[0]; substr($_[0], 1, 1) = '#' if length $_[0] > 2; $_[0] .= 'tail'; chop $before; print 'cow ', join(' ', map { sig($_) } $before, $mid, $_[0]), "\n" }
  elsif ($k == 10) { my $r = \$_[0]; substr($$r, 0, 3) = 'R'; $$r .= 'ref'; my $c = $$r; substr($c, 0, 1, ''); print 'ref ', sig($$r), ' ', sig($c), ' ', length($$r) - length($_[0]), "\n" }
  elsif ($k == 11) { { local $g = $g; substr($g, 0, 5, 'L'); $g .= 'loc' x 80; chop $g; substr($g, 0, 9, ''); print 'loc ', show_g(), "\n" } print 'back ', show_g(), "\n" }
  elsif ($k == 12) { my $c = $_[0]; utf8::encode($c); print "out $c\n"; print "raw ", $_[0], "\n" if $_[0] !~ /[^\x00-\xff]/ }
  elsif ($k == 13) { my $f = $_[0]; $f =~ s/[^\x00-\x7e]/?/g; my $t = $_[0]; if ($t !~ /[^\x00-\x7e]/) { $| = 1; syswrite(STDOUT, $_[0]); syswrite(STDOUT, "\n"); syswrite(STDOUT, $_[0], 5, rnd($n)) if $n; print "\n" } }
  elsif ($k == 14) { my ($a) = $_[0] =~ /^(.{0,9})/s; my $w = $&; substr($_[0], 0, 4, ''); $_[0] .= 'm'; print 'm ', join(' ', sig($a), sig($w), sig($'), "@- @+"), "\n" }
  elsif ($k == 15) { (my $c = $_[0]) =~ tr/p/q/; my $t = ($_[0] =~ tr/A-Z//); (my $s = $_[0]) =~ s/p+/-/g; print 'tr ', sig($c), " $t ", sig($s), ' ', sig(uc $_[0]), ' ', sig(ucfirst $_[0]), "\n" }
  elsif ($k == 16) { print 'join ', sig(join('|', $_[0], $_[0])), ' ', sig($_[0] x 2), ' ', sig("<$_[0]>"), ' ', sig(quotemeta $_[0]), ' ', ord $_[0], ' ', scalar(my @p = split(/[A-Z]/, $_[0])), "\n" }
  elsif ($k == 17) { my @l = ($_[0], $_[0]); substr($l[0], 0, 6, ''); substr($_[0], 0, 1, 'W'); my %h = (v => $_[0]); chop $h{v}; print 'list ', join(' ', map { sig($_) } @l, $h{v}, $_[0]), "\n" }
  else { my $b = do { use bytes; length $_[0] }; print "bytes $b ", $_[0] =~ /[^\x00-\xff]/ ? 'w' : 'n ' . unpack('%32C*', $_[0]) . ' ' . (vec($_[0], int($n / 2), 8)), "\n" }
}
my $steps = 2500;
for my $i (1 .. $steps) {
  my $w = rnd(5);
  for my $f (rnd(2) ? \&edit : \&look) {
    if ($w == 0) { $f->($g) } elsif ($w == 1) { $f->($o{b}) } elsif ($w == 2) { $f->($e[1]) } elsif ($w == 3) { $f->($$lexr) } else { $f->($lex) }
  }
  keep($w == 0 ? $g : $w == 1 ? $o{b} : $w == 2 ? $e[1] : $lex) if rnd(6) == 0;
  for my $r (\$g, \$o{b}, \$e[1], \$lex) { $$r = substr($$r, 0, 700) if length $$r > 1800 }
  print "$i ", join(' ', map { sig($_) } $g, $o{b}, $e[1], $lex, @held), "\n" if $i % 7 == 0;
}
PERL
    my $file = src_file($src);
    my $want = `$^X $file 2>&1`;
    my $got  = run_pl($src);
    my @w = split /\n/, $want; my @g = split /\n/, $got;
    my $i = 0; $i++ while $i < @w && $i < @g && $w[$i] eq $g[$i];
    ok(@w > 500 && @w == @g && $i == @w, '#6780 / #6591 answers: 2,500 random partial writes and observations of the written text are perl\'s')
        or diag("line $i: perl [", $w[$i] // '', "] pcl [", $g[$i] // '', ']');
}

answers(<<'PERL', <<'EXPECTED', '#6591: the right side of `vec(...) = EXPR` runs before the offset; #6780: ties count one FETCH and one STORE; a read-only target dies; a `my` text appended to stays read right as bytes; $k[-1] and $k[-9]');
my ($i, $s) = (0, "\0" x 3); sub n { return $i++ } vec($s, n(), 8) = 65 + n(); print unpack('H*', $s), "\n";
package T; my ($f, $w) = (0, 0); sub TIESCALAR { my $v = $_[1]; bless \$v } sub FETCH { $f++; ${$_[0]} } sub STORE { $w++; ${$_[0]} = $_[1] } package main;
tie my $t, 'T', 'a' x 300; my $old = substr($t, 0, 2, 'XYZ'); print "$old $f $w ", length($t), "\n";
for my $l ("abc") { eval { substr($l, 0, 1, 'x'); 1 } or print $@ =~ /^(Modification of a read-only value)/, "\n" }
my $m = ''; { use bytes; $m .= 'ab' while length($m) < 200; print length $m; $m .= "\x{263A}"; print ' ', length($m), ' ', ord(substr($m, 201, 1)); $m .= 'z'; print ' ', length($m), "\n" }
my @k = (1, 'abcd' x 100); substr($k[-1], 0, 1, ''); substr($k[-1], 0, 1, ''); substr($k[-1], 0, 2, ''); print length $k[-1], ' ', length $k[1], ' ', substr($k[-1], 2, 1), ' ', length($k[-9]) // 'none', "\n";
PERL
004100
aa 1 1 301
Modification of a read-only value
200 203 152 204
396 396 c none
EXPECTED

# The timed rows: each program times ITS OWN loops (CPU), so that neither the
# transpile nor the start-up is in the number.  The bound is RELATIVE to perl's
# own time in this run; the base took 6.6 s and 6.9 s for these programs (s555j).
for my $row (['#6780', <<'PERL'], ['#6591', <<'PERL']) {
my @t0 = times; my $c = 0;
my $buf = 'abcd' x 40000; while (length $buf) { my $p = substr($buf, 0, 4, ''); $c++ if $p eq 'abcd' }
my $s = 'ab' x 40000; for (my $i = 1; $i < length $s; $i += 2) { substr($s, $i, 1, 'c') } for (my $i = 0; $i < length $s; $i += 2) { substr($s, $i, 1) = 'd' }
$c += ($s =~ tr/cd//); while (length $s) { chop $s; $c++ }
my @t1 = times; print "$c\n"; print 'T ', $t1[0] + $t1[1] - $t0[0] - $t0[1], "\n";
PERL
my @t0 = times; my ($c, $n, $v) = (0, 60000, '');
for my $i (2 .. $n) { next if vec($v, $i, 1); $c++; for (my $j = $i * $i; $j <= $n; $j += $i) { vec($v, $j, 1) = 1 } }
{ use bytes; my $s = 'ab' x 30000; for my $i (0 .. length($s) - 1) { $c++ if substr($s, $i, 1) eq 'b' } my $g = ''; while (length($g) < 40000) { $g .= 'ab'; $c++ } }
my @t1 = times; print "$c\n"; print 'T ', $t1[0] + $t1[1] - $t0[0] - $t0[1], "\n";
PERL
    my ($task, $src) = @$row;
    my $file = src_file($src);
    my ($pc, $pt) = `$^X $file 2>&1` =~ /^(\d+)\nT (\S+)$/;
    my ($gc, $gt) = run_pl($src) =~ /^(\d+)\nT (\S+)$/;
    my $bound = 8 * $pt + 0.5;
    ok(defined $gc && $gc == $pc && $gt < $bound, sprintf('%s timed: loops of partial writes / byte reads within 8x perl + 0.5 s = %.2f s (took %s s)', $task, $bound, $gt // 'no answer'));
}

done_testing();
