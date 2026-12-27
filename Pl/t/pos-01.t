#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pos-01.t: pos() function and /g iterative match tests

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

sub run_cl {
    my ($code, $lisp_after) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code, $lisp_after // "";
    close $cl_fh;

    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^caught .*\n//gm;
    $out =~ s/^compilation unit.*\n//gm;
    $out =~ s/^\s*Undefined.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

plan tests => 18;

# Basic /g pos tracking
is run_cl(<<'END'), "2\n", '/g match sets pos';
my $x = 'banana'; $x =~ /.a/g; print pos($x), "\n";
END

# /gc keeps pos on failed match
is run_cl(<<'END'), "2\n", '/gc keeps pos on failure';
my $x = 'banana'; $x =~ /.a/g; $x =~ /.z/gc; print pos($x), "\n";
END

# Second /g continues from stored pos
is run_cl(<<'END'), "4\n", 'second /g continues from pos';
my $x = 'banana'; $x =~ /.a/g; $x =~ /.a/g; print pos($x), "\n";
END

# Assigning to the variable resets pos
is run_cl(<<'END'), "4\n", 'assign resets pos, then new match works';
my $x = 'banana'; $x =~ /.a/g; $x =~ /.a/g;
$x = '123 56'; $x =~ / /g; print pos($x), "\n";
END

# pos returns undef when no /g in progress
is run_cl(<<'END'), "undef\n", 'pos returns undef with no active match';
my $x = 'hello';
print defined(pos($x)) ? pos($x) : "undef", "\n";
END

# Failed /g (no /c) resets pos to undef
is run_cl(<<'END'), "undef\n", 'failed /g resets pos to undef';
my $x = 'banana'; $x =~ /.a/g; $x =~ /NOMATCH/g;
print defined(pos($x)) ? pos($x) : "undef", "\n";
END

# while /g loop
is run_cl(<<'END'), "2\n4\n6\n", 'while /g loop iterates correctly';
my $x = 'banana';
while ($x =~ /.a/g) { print pos($x), "\n"; }
END

# /g in list context returns all matches
is run_cl(<<'END'), "ba:na:na\n", '/g list context returns all matches';
my $x = 'banana';
my @m = ($x =~ /.a/g);
print join(':', @m), "\n";
END

# pos $_[N] - Magic var with subscript must not bleed args into pos()
# Regression: PPI::Token::Magic was not handled in is_strictly_single path,
# causing `is pos $_[1], 3, 'desc'` to be parsed as `is(pos($_[1], 3, 'desc'))`.
is run_cl(<<'END'), "3\n", 'pos $_[N] parsed correctly (magic+subscript)';
sub check_pos { pos $_[0] = 3; return pos $_[0]; }
my $x = "hello"; print check_pos($x), "\n";
END

# undef pos() as a NON-final list element must not be dropped.  p-pos returned
# raw CL nil for "no position"; nil is spread as the empty list during Perl list
# flattening, so `f(pos($x), undef, $name)` silently lost the middle argument
# (broke t/re/pos.t's `is(pos($str), undef, 'desc')`).  Returning *p-undef*
# keeps it as one element.  (found via Perl's t/re/pos.t through test.pl)
is run_cl(<<'END'), "n=3 a=U b=U c=tail\n", 'undef pos() survives list flattening';
sub f { my ($a, $b, $c) = @_;
        printf "n=%d a=%s b=%s c=%s\n", scalar(@_),
               defined($a)?$a:"U", defined($b)?$b:"U", defined($c)?$c:"U"; }
my $x = "bird"; $x =~ /i/g; $x =~ /nomatchhere/g;
f(pos($x), undef, "tail");
END

# #3210 (s517a): `$s = $s` is perl's sv_setsv(sv, sv), a NO-OP: pos() survives, and a
# TIED scalar is neither FETCHed nor STOREd (probed 5.40.3).  A copy through
# another variable still resets pos.
is run_cl(<<'END'), "1\nundef\nok\n", '#3210 self-assignment keeps pos() and never touches a tie';
my $s = "aaa"; $s =~ /a/g; $s = $s; print pos($s) // "undef", "\n";
my $t = "bb"; $t =~ /b/g; my $u = $t; $t = $u; print pos($t) // "undef", "\n";
package T; sub TIESCALAR { bless {v=>1} } sub FETCH { print "F\n"; $_[0]{v} } sub STORE { print "S\n" }
package main; tie my $x, "T"; $x = $x; print "ok\n";
END

# #6786: pos() and an each() iterator are perl's magic ON the scalar and a field
# OF the container: they die with it.  PCL's three side tables forget the
# entries whose key the program dropped (%p-side-scrub, ir-spec 10-side): 20,000
# abandoned //g matches, hash and array `each`es leave at most the 8,192 entries
# (twice *p-side-min*) the bound allows (they left 60,001), the heap a fraction
# of the 80 MB they held -- and a position the program still holds survives.
my $abandon = <<'END';
my $kept = "abcabc"; $kept =~ /b/g; my %kh = (a => 1, b => 2, c => 3); my ($k1) = each %kh;
my @ka = (7, 8, 9); my ($i1) = each @ka; my $n = 0;
for my $i (1 .. 20000) {
    my $s = ('x' x 999) . $i; $n++ if $s =~ /x/g;
    my %h = (a => 1, b => $i); my ($k) = each %h; $n++ if defined $k;
    my @a = ($i, 2); my ($j) = each @a; $n++ if $j == 0;
}
my %seen = ($k1 => 1); while (my ($k) = each %kh) { $seen{$k}++ }
my ($i2) = each @ka; $kept =~ /b/g;
print "n=$n pos=", pos($kept), " each=", join(',', map { "$_$seen{$_}" } sort keys %seen), " $i1$i2\n";
END
like run_cl($abandon, '(progn (format t "~&bounded=~A~%" (<= (+ (hash-table-count pcl::*p-match-pos*)'
        . ' (hash-table-count pcl::*hash-iterators*) (hash-table-count pcl::*array-iterators*)) 8192))'
        . ' (sb-ext:gc :full t) (format t "~&small=~A~%" (< (sb-kernel:dynamic-usage) 70000000)))'),
     qr/^n=60000 pos=5 each=a1,b1,c1 01\nbounded=t\nsmall=t$/m,
     '#6786: abandoned pos() and each() entries are let go, a live one is kept';

# More live entries than a scrub's limit: every position is kept.
is run_cl(<<'END'), "9000 9000\n", '#6786: 9,000 live positions and iterators all survive';
my @s = map { "r$_ x" } 1 .. 9000; my @h = map { { a => $_, b => 1 } } 1 .. 9000;
/ x/g for @s; my @k = map { (each %$_)[0] } @h;
my ($p, $e) = (0, 0);
for (@s) { $p++ if pos($_) == length($_) }
for my $i (0 .. $#h) { my ($k) = each %{ $h[$i] }; my @end = each %{ $h[$i] }; $e++ if $k ne $k[$i] && !@end }
print "$p $e\n";
END

# Live state survives scrubs that REALLY RAN: the program's work runs again with
# *p-side-min* bound to 4 and every scrub counted.  A //g loop, a /gc lexer, a
# hash and an array `each' each stay half way while an inner loop abandons
# entries; a %SIG handler abandons 100 more and starts no scrub.
like run_cl(<<'END', <<'LISP'), qr/^before 0\ng=246 lex=1,22,x h=a1b2c3 a=0:7,1:8,2:9 pos=2 sig=100\nran=t in-handler=0$/m,
sub junk { my $n = 0; for (1 .. $_[0]) { my $s = "x$_"; $n++ if $s =~ /x/g; my %h = ($_ => 1); my ($k) = each %h; my @a = (1, 2); my ($i) = each @a } $n }
sub go {
    my ($g, $h, $a, $lex, $sig) = ('', '', '', '', 0);
    my $s = "a1b2c3"; while ($s =~ /\d/g) { $g .= pos($s); junk(9) }
    my %h = (a => 1, b => 2, c => 3); my %got; while (my ($k, $v) = each %h) { $got{$k} .= $v; junk(9) }
    my @a = (7, 8, 9); my @got; while (my ($i, $v) = each @a) { push @got, "$i:$v"; junk(9) }
    my $t = "1 22 x"; my @l; { if ($t =~ /\G(\w+)\s*/gc) { push @l, $1; junk(9); redo } }
    my $o = "abab"; $o =~ /b/g;
    local $SIG{USR1} = sub { main::mark(1); $sig = junk(100); main::mark(0) }; kill USR1 => $$; for (1 .. 50) { last if $sig; select undef, undef, undef, 0.02 }
    junk(9);
    print "g=$g lex=", join(',', @l), " h=", join('', map { "$_$got{$_}" } sort keys %got), " a=", join(',', @got), " pos=", pos($o), " sig=$sig\n";
}
our $mark = 0; sub mark { $mark = $_[0] }
END
(defvar cl-user::*ran* 0) (defvar cl-user::*in* 0)
(sb-int:encapsulate 'pcl::%p-side-scrub 'count
  (lambda (f) (incf cl-user::*ran*) (when (eql 1 (pcl::unbox main::$mark)) (incf cl-user::*in*)) (funcall f)))
(format t "~&before ~D~%" cl-user::*ran*)
(let ((pcl::*p-side-min* 4)) (main::pl-go))
(format t "~&ran=~A in-handler=~D~%" (> cl-user::*ran* 20) cl-user::*in*)
LISP
     '#6786: a live pos, lexer and each survive scrubs that ran; none runs in a signal handler';

# #6791: the regex caches (pattern text -> op -> scanner) are bounded: 20,000
# distinct patterns from data leave at most two generations of each, and a qr
# object, an interpolated qr, a literal and a pattern in use still match.
like run_cl(<<'END', '(flet ((n (m) (+ (hash-table-count (pcl::%p-memo-young m)) (hash-table-count (pcl::%p-memo-old m)))))'
my $x = 'q'; my $re = qr/a$x(\d)/i; my $use = '^u(.)$'; my ($n, $u) = (0, 0);
sub lit { $_[0] =~ /lit(\w)/ ? $1 : '-' } my $l = lit("lita");
for my $i (1 .. 20000) { $n++ if "x${i}y" =~ /x${i}y/; $u++ if "uv" =~ /$use/ }
print "n=$n u=$u ", ("AQ7" =~ $re ? $1 : '-'), ("aq53" =~ /$re\d/ ? $& : '-'), $l, lit("litb"), "\n";
END
        . ' (format t "~&bounded=~A~%" (and (<= (n pcl::*p-regex-op-cache*) (* 2 pcl::*p-regex-memo-cap*))'
        . ' (<= (n pcl::*pcl-scanner-cache*) (* 2 pcl::*p-regex-memo-cap*)) (< (* 2 pcl::*p-regex-memo-cap*) 20000))))'),
     qr/^n=20000 u=20000 7aq53ab\nbounded=t$/m, '#6791: the regex caches are bounded, what is in use keeps matching';

# An evicted entry holds nothing the program can see: with a cap of 4, `cycle'
# turns both memos five times between two uses of one op.  A qr object keeps its
# identity, class, text and flags; the last match keeps $1 $& @- @+ %+ pos().
like run_cl(<<'END', <<'LISP'), qr/^iv Regexp \(\?\^i:k\(\\d\+\)\) \(\?\^x:K\(\\d\)\) 11 42 4 7 1,2 Foo 9 1\nv 5 aa 1 aa aa=1; 0,0,3 5,2,4 1\nv2 bb 8 cc333 17 c 0 1\ncached=t$/m,
my $serial = 0; sub cycle { my $h = 0; for (1 .. 20) { $serial++; $h++ if "u$serial" =~ /^u$serial$/ } $h }
sub go {
    my $src = 'k(\d+)'; my $re = qr/$src/i; my $lit = qr/K(\d)/x; my $al = $re; my $addr = $re + 0; cycle();
    print join(' ', 'iv', ref $re, $re, $lit, ($re == $al ? 1 : 0) . ($re + 0 == $addr ? 1 : 0),
        "aK42" =~ $re, "aK42" =~ $lit, "zK7z" =~ /z${re}z/, join(',', "k1K2" =~ /$re/g)), ' ';
    bless $re, 'Foo'; cycle(); my $re2 = qr/$src/i; print ref $re, ' ', ("k9" =~ $re ? $1 : 'no'), ' ', ($re2 == $re ? 0 : 1), "\n";
    my $s = "aa=1;bb=22;cc=333"; $s =~ /(?<k>\w+)=(?<v>\d+);/g; cycle();
    print "v ", pos($s), " $+{k} $+{v} $1 $& ", join(',', @-), ' ', join(',', @+), " $+\n";
    my @l = $s =~ /\G(\w+)=/gc ? ($1, pos $s) : 'no'; cycle(); pos($s) = 11; my $v = 'cc';
    push @l, $s =~ /\G(?<z>$v)=(\d+)/gc ? do { cycle(); "$+{z}$2" } : 'no'; push @l, pos $s; cycle();
    { my $x = 'c'; "abcd" =~ /(?<n>$x)/; cycle(); push @l, $+{n}, $-[0] - 2, $+[1] - 2 } print "v2 @l\n";
}
END
(let ((pcl::*p-regex-memo-cap* 4)) (main::pl-go))
(format t "~&cached=~A~%" (<= (hash-table-count (pcl::%p-memo-young pcl::*p-regex-op-cache*)) 4))
LISP
     '#6791: a qr object and the last match outlive their evicted cache entries';

# #1457 (s556l): while the replacement of an s/// runs, pos() of the target is
# the START of the current match (perl's pp_substcont) -- String::CamelCase asks
# it to know the first word.  The write after the last match resets it.
is run_cl(<<'END'), "0123 5678910?\ncustom_cons|foo_bar|a_b\na1b3 a1b3 a1bX a<1>b<3> 01 u\n0a1b2c3 a2b4 11,33, 0:a/2:b s1s3\n", '#1457: pos() inside an s/// replacement is the start of the match';
sub decamelize {
    my $s = shift;
    $s =~ s{([^a-zA-Z]?)([A-Z]*)([A-Z])([a-z]?)}{
        my $fc = pos($s) == 0; my ($p0, $p1, $p2, $p3) = ($1, lc $2, lc $3, $4);
        my $t = $p0 || $fc ? $p0 : '_';
        $t .= $p3 ? $p1 ? "${p1}_$p2$p3" : "$p2$p3" : "$p1$p2"; $t }ge;
    $s;
}
{ my $x = "test string?"; $x =~ s/\w/pos($x)/eg; print "$x\n"; }
print join('|', map { decamelize($_) } qw(CustomCons fooBar aB)), "\n";
{ local $_ = "aXbX"; s/X/pos/ge; my %h = (k => "aXbX"); $h{k} =~ s/X/pos($h{k})/ge; my $x = "aXbX"; $x =~ s/X/pos($x)/e;
  my $y = "aXbX"; $y =~ s/X/<@{[pos($y)]}>/g; my @a = ("XX"); for my $v (@a) { $v =~ s/X/pos($v)/ge }
  print "$_ $h{k} $x $y @a ", defined pos($y) ? 'd' : 'u', "\n"; }
{ my $x = "abc"; $x =~ s/x*/pos($x)/ge; my ($y, $l) = ("a1b2", ''); $y =~ s/(\d)/$l .= pos($y) . length($`) . ','; $1*2/ge;
  my $m = "a\nb"; $m =~ s/^/pos($m) . ':'/gem; $m =~ s/\n/\//; my $w = "\x{263a}X\x{263a}X"; $w =~ s/X/pos($w)/ge; $w =~ s/\x{263a}/s/g;
  print "$x $y $l $m $w\n"; }
END

# The neighbours: /r leaves the original's pos() alone, a miss keeps it, a
# constant replacement resets it, a die in the replacement leaves the target
# unchanged with pos() at that match, a nested s/// and a \G keep their own.
is run_cl(<<'END'), "a2b2 2|u 3|u|aXbXc 3|aa11b13bX a11b13|aa23|a0b0\n", '#1457: /r, a miss, a constant, a die, a nested s///, \G';
my $r = "aXbX"; pos($r) = 2; my $q = $r =~ s/X/pos($r)/ger; print "$q ", pos($r), '|';
my $m = "aXbX"; pos($m) = 3; $m =~ s/Q/pos($m)/ge; my $c = "aXbX"; pos($c) = 3; $c =~ s/a/z/; print defined pos($c) ? 'd' : 'u', ' ', pos($m), '|';
print defined pos(my $n) ? 'd' : 'u', '|';
my $d = "aXbXc"; eval { $d =~ s/X/die "out\n" if pos($d) > 2; 'y'/ge }; print "$d ", pos($d), '|';
my $x = "aXbX"; my $s = "aXbX"; $x =~ s/X/$s =~ s{X}{pos($x) . pos($s)}ge; $s/e; print "$x $s|";
my $g = "aaaa"; pos($g) = 2; $g =~ s/\Ga/pos($g)/ge; my $z = "aXbX"; $z =~ s/X/pos($z) = 0; pos($z)/ge; print "$g|$z\n";
END
