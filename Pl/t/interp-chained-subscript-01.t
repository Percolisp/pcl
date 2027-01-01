#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# interp-chained-subscript-01.t — string interpolation of chained subscripts with
# an IMPLICIT arrow: "$h->{a}[1]" == $h->{a}->[1], "$a->[1][0]" == $a->[1]->[0],
# "$h->{a}{b}{c}" == $h->{a}->{b}->{c}.
#
# Session 218: the interpolation arrow-deref chain loop in Pl/PExpr/StringInterpolation.pm
# only continued on an EXPLICIT '->', so after the first subscript the chained
# bracket was left as literal text ("$h->{a}[1]" -> "ARRAY(0x..)[1]"). Fixed to accept
# either an explicit arrow or a bare bracket between subscripts.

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

plan tests => 30;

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

# hashref then implicit array subscript
test_cl('"$h->{a}[1]"', q{my $h={a=>[1,2,3]}; print "$h->{a}[1]\n";}, "2\n");
# arrayref then implicit array subscript
test_cl('"$a->[1][0]"', q{my $a=[[1,2],[3,4]]; print "$a->[1][0]\n";}, "3\n");
# three chained hash subscripts, implicit arrows
test_cl('"$h->{a}{b}{c}"', q{my $h={a=>{b=>{c=>9}}}; print "$h->{a}{b}{c}\n";}, "9\n");
# mixed implicit array+hash chain
test_cl('"$d->{a}[1]{n}"',
    q{my $d={a=>[{n=>"X"},{n=>"Y"}]}; print "$d->{a}[1]{n}\n";}, "Y\n");

# explicit-arrow forms still work (regression guards)
test_cl('"$h->{a}->[1]" explicit', q{my $h={a=>[1,2,3]}; print "$h->{a}->[1]\n";}, "2\n");
test_cl('"$h->{c}" single', q{my $h={c=>9}; print "$h->{c}\n";}, "9\n");

# does not over-consume following text or a spaced brace
test_cl('trailing text after chain',
    q{my $h={a=>[5]}; print "val=$h->{a}[0]!end\n";}, "val=5!end\n");
test_cl('spaced brace is literal',
    q{my $x=7; print "$x {literal}\n";}, "7 {literal}\n");

# --- task #414: a SUBSCRIPT INSIDE an interpolated subscript ------------
# "$x[$i[0]]" dropped the whole statement with "no form emitter for
# expression leaf PPI::Token::Number:?".  Cause: the fragment parser cloned
# the top-level parts but nothing held the clones, and PPI's DESTROY empties
# every descendant — so the inner tokens went HOLLOW (content undef) between
# the parse and the emit.  The clones are anchored now (_anchor).  One
# program, one SBCL launch: every shape the census carried.
test_cl('subscript inside an interpolated subscript',
    q{my @x=(10,20,30); my @i=(0,1,2); my %h=(k=>1);
      my @ops=('a','b','c'); my @cur=([1,2],[0]);
      sub f { return "1:$_[$_[2]] plus 2:$_[!$_[2]]" }
      print f(5,6,0), "\n";
      print "A:$x[$i[0]]\n";
      print "B:$x[!$i[0]]\n";
      print "C:$x[$h{k}]\n";
      print "D:$x[$i[$i[1]]]\n";
      my $first=0; my $last=2;
      print "E:@ops[$first,@{$cur[0]},$last]\n";
      my @aoa=([1,2],[3,4]);
      print "I:$aoa[$i[1]][$i[0]]\n";
      print "J:$x[ $i[1] + 1 ]\n";},
    "1:5 plus 2:6\nA:10\nB:20\nC:20\nD:20\nE:a b c c\nI:3\nJ:30\n");

# the shape as it stands in t/op/postfixderef.t: the '.' overload handler
# whose body interpolates $_[$_[2]] — the drop made the handler compile to
# nil, so the overload silently returned undef.
test_cl('interpolated subscript inside an overload handler',
    q{package O; use overload fallback=>1, '""' => sub { $_[0][0] },
        '.' => sub { bless [ "$_[$_[2]]"." plus "."$_[!$_[2]]" ] };
      package main; my $o = bless ["X"], "O";
      print "".($o . "Y"), "\n";},
    " plus X plus Y\n");

# --- task #420 (s426): a DEREF spelling with a trailing subscript --------
# `"$$r[1]"` / `"$$h{k}"` / `"${$r}[i]"` / `"@$r[…]"` / `"@{$r}[i]"` used to
# interpolate the deref and leave the subscript as LITERAL string text
# (`ARRAY(0x…)[1]`).  The scanner (Pl::InterpScan) carries the chain now and
# the reference is compiled from its own source text, so the interpolation
# and the equivalent CODE give the same answer — perl's.  Probed vs 5.40.3.
test_cl('deref spelling with a trailing subscript',
    q{our @x=(10,20,30); our $r=\@x; our %h=(a=>'HA',b=>'HB'); our $hr=\%h;
      our @i=(0,1,2); our $aoa=[[1,2],[3,4]]; our $sr=\"SVAL";
      print "A:$$r[1]\n";
      print "B:x $$r[1] y\n";
      print "C:$$hr{b}\n";
      print "D:${$r}[1]\n";
      print "E:@$r[0,1]\n";
      print "F:@{$r}[1]\n";
      print "G:@{$hr}{'a','b'}\n";
      print "H:$$r[$i[1]]\n";
      print "I:$$aoa[0][1]\n";
      print "J:${$aoa}[1][0]\n";
      print "K:$$r[1]$$hr{b}\n";
      print "L:$$sr\n";
      print "M:@$r\n";
      print "N:$$sr\[1]\n";
      print "O:$$sr [1]\n";},
    "A:20\nB:x 20 y\nC:HB\nD:20\nE:10 20\nF:20\nG:HA HB\nH:20\n"
  . "I:2\nJ:3\nK:20HB\nL:SVAL\nM:10 20 30\nN:SVAL[1]\nO:SVAL [1]\n");

# --- task #422 item 1 + the slice-through-a-reference family ------------
# `"@{^CAPTURE}"` DROPPED the statement ("Bug. Fell through. Missing case").
# A braced CARET name is the magic ARRAY of that name, not an expression —
# and, like every braced NAME, it closes the reference (`"@{^CAPTURE}[0]"`
# is the array then a literal `[0]`, probed).
# The slice rows are the emitter half of #420: a slice whose container is a
# SCALAR is a slice through a reference, so it must be dereferenced before
# p-aslice/p-hslice index it.  `@$r[0,1]` came back all-undef (silent wrong)
# and every hash spelling died "Not a HASH reference".
test_cl('braced caret array + slices through a reference',
    q{our @x=(10,20,30); our $r=\@x; our %h=(a=>'HA',b=>'HB'); our $hr=\%h;
      "ab" =~ /(a)(b)/;
      print "A:@{^CAPTURE}\n";
      print "B:@{^CAPTURE}[0]\n";
      print "C:$#{^CAPTURE}\n";
      my @s = @$r[0,1];        print "D:@s\n";
      my @t = @{$hr}{'a','b'}; print "E:@t\n";
      my %k = %$hr{'a'};       print "F:", join(",", map {"$_=$k{$_}"} sort keys %k), "\n";
      my @d = delete @$hr{'a'};print "G:@d\n";
      @$r[0,1] = (1,2);        print "H:@x\n";},
    "A:a b\nB:a b[0]\nC:1\nD:10 20\nE:HA HB\nF:a=HA\nG:HA\nH:1 2 30\n");

# #2704: perl drops the backslash before the construct's OWN delimiter before
# it scans the body for variables, so an escaped delimiter right after a `$`
# is a punctuation VARIABLE: "$\"" is $", qq<$\>> is $>, qq|$\|| is $|.  PCL
# scanned `$\` + the delimiter.  The last row holds the breaking cases that
# must not move (passing before the fix too): a `\"` after no sigil, a key
# written `\"a\"`, an escaped bracket that is not after a sigil, a `\\`
# before a `\"`, and a block fragment (#521).
test_cl('"$\"" is $" interpolated (the escaped delimiter after a sigil)',
    q{$" = "-"; my @a = (1,2); print "1[$\"]\n"; print qq"2[$\"]\n"; print "3[@a$\"@a]\n";},
    "1[-]\n2[-]\n3[1-2-1-2]\n");
test_cl('qq<$\>> is $>, qq|$\|| is $|, qq($\)) is $) (a bracketing pair too)',
    q{print qq<a[$\>]> eq "a[$>]" ? "ok\n" : "no\n"; $| = 0; print qq|b[$\|]|, "\n"; print qq(c[$\)]) eq "c[$)]" ? "ok\n" : "no\n";},
    "ok\nb[0]\nok\n");
test_cl('an escaped delimiter NOT after a sigil is unchanged', <<'PL',
my %h = (a => 1, 'b"c' => 2); my @a = (5);
print "[\"x\"][$h{\"a\"}][$h{'b\"c'}][\"$a[0]\"][\\\"]\n";
print qq{[\{$a[0]\}][$h{a}\}]}, "\n";
print "[${\ \"L\"}]\n";
PL
    "[\"x\"][1][2][\"5\"][\\\"]\n[{5}][1}]\n[L]\n");

# #7570: `$` before a name, `$`, `{` is a dereference inside a string, a
# here-doc and a pattern exactly as in code; `$$` before anything else is the
# process id.  The strings read the pid of `$$$r` and then "REF(0x...)".
test_cl('"$$$r": a run of casts in a string, a here-doc, a pattern, an s///',
    <<'PL', "5 a5.b 7\n7 3 4 6\n4 5|4 5|1\nh 5\nm m n\nav Z\n3 3\n1\n");
my $r = \\5; my $rrr = \\\7; print "$$$r a$$$r.b $$$$rrr\n";
my $h = \{ k => 7, n => { z => 3 } }; my $l = \[4, 5, 6];
print "$$$h{k} $$$h{n}{z} $$$l[0] $$$l[-1]\n";
print "@$$l[0,1]|@{$$l}[0,1]|", "$#$$l" - 1, "\n";
print <<X;
h $$$r
X
my $q = \\"v"; my $re = qr/^$$$q\z/;
print "av" =~ /a$$$q/ ? "m" : "n", " ", "v" =~ $re ? "m" : "n", " ", "x" =~ $re ? "m" : "n", "\n";
(my $s = "ax") =~ s/x/$$$q/; (my $u = "v") =~ s/$$$q/Z/; print "$s $u\n";
my $one = \3; print "$$one $${one}\n";
my $x = 1; my @a = (\\$x); my $c = $a[0]; print "$$$c\n";
PL
test_cl('"$$" is still the pid before anything that is no name, `$` or `{`', <<'PL',
my $p = $$; my @g = ("$$", "$$ x", "$$.t", "$$-$$", "$$\n", "($$)", "\$$p", "$$@{[1]}");
my @w = ($p, $p . " x", $p . ".t", $p . "-" . $p, $p . "\n", "(" . $p . ")", '$' . $p, $p . 1);
print join("", map { $g[$_] eq $w[$_] ? 1 : 0 } 0 .. $#g), " ", $p =~ /^$$\z/ ? 1 : 0, "\n";
PL
    "11111111 1\n");
test_cl('"$$$r" names the innermost lexical: a closure, a shadow, a renamed twin', <<'PL',
my $r = \\1; my @o;
for my $i (1 .. 3) { my $r = \\($i * 2); push @o, sub { "$$$r" } }
print join(",", map { $_->() } @o), " $$$r\n";
{ my $r = \{ k => "in" }; my %r = (k => "no"); print "$$$r{k} $r{k}\n"; }
our @m = (8, 9); print "@::m @::m[1]\n";
PL
    "2,4,6 1\nin no\n8 9 9\n");

# #7402: white space between the `$` and the rest of a reference (toke.c
# S_scan_ident skips it, a `#` comment included): in a string, a here-doc, an
# s/// replacement and a string eval `$ {s}`, `$ s`, `$ $r` and `$ s[0]` are the
# references without it; in a PATTERN `$ ` is the anchor, and `@ ` is text.
test_cl('"$ {name}": white space after the sigil interpolates, in every dq text', <<'PL',
my $s = "ab"; my @s = (10, 20); my %s = (k => "sk"); my $r = \$s; my $ar = \@s; my $name = "v";
print "[$ {s}][$ s][$	{s}][$
 {s}][$ # note
 s] $ {s}::$name\n";
print "[$ s[1]][$ s{k}][$ {s}[1]][$ $r][$ {$r}][$ $ar[1]][$ {$ar}[0]][$ {\ 'ref'}]\n";
print qq{$ {s}}, <<"E", eval '"$ {s} $ s"', "\n";
 $ {s} $ name
E
(my $v = "xQ") =~ s/Q/<$ {s}$ $r>/; (my $w = "xQ") =~ s/(Q)/<$ {1}$ 1>/; print "$v $w\n";
print "\$ {s} \\$ {s} @ {s} \U$ {s}\E|", "xab" =~ /^x$ {s}$/ ? 1 : 0, "xab" =~ /^x$ s/x ? 1 : 0,
      " ", qr/^x$ {s}/ eq "(?^:^x\$ {s})" ? 1 : 0, "xab" =~ /^x@{[ $ {s} ]}\z/ ? 1 : 0, "\n";
PL
    "[ab][ab][ab][ab][ab] ab::v\n[20][sk][ab[1]][ab][ab][20][10][ref]\nab ab v\nab ab\nx<abab> x<QQ>\n"
  . "\$ {s} \\ab @ {s} AB|00 11\n");
test_cl('"$ {name}" names the lexical in scope: a rename, a shadow, a closure, a raw slot, a glob name', <<'PL',
use strict; my $s = "out"; my @s = (1, 2); my $ref = [3, 4]; my $late = "L1";
sub f { "$ {s}|$ s[1]" } sub g { "$ late" } $late = "L2"; print f(), " ", g(), "\n";
{ my $s = "in"; my @s = (7); my $c = sub { "$ s$ s[0]" }; print $c->(), " $ {s} "; } print "$ s\n";
my @c; for my $i (1 .. 3) { push @c, sub { "$ {i}" } } print join(",", map { $_->() } @c), "\n";
for my $i (1 .. 2) { print "$ i" } my $n = 1; $n += 2; print " $ {n}"; my $a = ""; $a = "$ {a}$_" for 1 .. 3; print " $a\n";
(my $t = "Q") =~ s/Q/$ {$ref}[1]/; print "$t\n";
{ no strict 'refs'; my $dest = "Pk"; my $name = "v"; local *SYM = *{"$ {dest}::$name"}; *SYM = \"set"; print ${"Pk::v"}, "\n"; }
PL
    "out|2 L2\nin7 in out\n1,2,3\n12 3 123\n4\nset\n");

# #8331: where a numbered variable ENDS in an s/// replacement is read off the
# text as written, not off the text its escapes make: an escape for a digit
# never lengthens `$2`, an escaped or escape-made `$` never starts a reference.
test_cl('a numbered variable in a replacement ends at an escape; `\$1` is text', <<'PL',
my @r = map { my $f = $_; my $s = "abcdefghijkl"; $f->($s) }
  sub { $_[0] =~ s/(a)(b)/$2\x{31}$1/r }, sub { $_[0] =~ s/(a)(b)/$1\x31$2\061\1\o{62}/r },
  sub { $_[0] =~ s/(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)(k)/$1\N{U+31}$11\x31$10/r },
  sub { $_[0] =~ s/(a)b/US\$1.00 $1\$2 \x241 \$\1/r }, sub { $_[0] =~ s/(\w)/$1\x31/gr },
  sub { $_[0] =~ s/(a)(b)/$1\x5b0]$2\x{7b}k}/r }, sub { $_[0] =~ s/(a)b/$1\t2$1\\1/r },
  sub { $_[0] =~ s/(a)b/$1\
1/r };
print "$_\n" for @r;
PL
    "b1acdefghijkl\na1b1a2cdefghijkl\na1k1jl\nUS\$1.00 a\$2 \$1 \$acdefghijkl\n"
  . "a1b1c1d1e1f1g1h1i1j1k1l1\na[0]b{k}cdefghijkl\na\t2a\\1cdefghijkl\na\n1cdefghijkl\n");

# #8620: the VALUE of a single-quoted body has one answerer
# (Pl::InterpScan::single_quoted_value): the backslash goes before the
# construct's own delimiters and before a backslash, every other one stays.
test_cl('q, qw, s\'\'\' and qx\'\' drop the backslash of their own delimiters only', <<'PL', <<'OUT');
our %h = ('a)b' => 1, x => 3); use constant { q!k! => q!v\!w! }; use constant K2 => q(v\)w);
print join("|", q{a\}b}, q{a{\}b}c}, q(a\)b\(), q[a\[b\]\\c], q<a\>b\<c>, q!a\!b!, q/a\/b/, q#a\#b#, q'a\'b', q"a\"b", q xa\xbx), "\n";
print join("|", q{\'}, q{a\nb}, q{a\\\}b}, q{a\\\\b}, q(a\}b), q{\{\}}, q{a\\}, 'a\'b', 'a\\\'b', 'a\"b'), "\n";
print join("|", k, K2, $h{q(a\)b)}, q!a\!b! eq 'a!b' ? 1 : 0, length q(\)\)), eval q{ q(a\)b) . "\}" }, eval q( 'x\)y' )), "\n";
print join("|", qw{a\{b c\}d}, qw(a\\\\b), qw(a\'b \n), qw!a\!b c\\d!), "\n";
{ local $h{q(a\)b)} = 9; print $h{'a)b'} } { local @h{qw(a\)b x)} = (7, 8); print join ",", map { "$_=$h{$_}" } sort keys %h } print "\n";
(my $t = "a'b") =~ s'a\'b'c\'d\\$1\n'; print $t, " ", qx'echo x\'y\'', <<'EOT';
\' \\ \}
EOT
PL
a}b|a{}b}c|a)b(|a[b]\c|a>b<c|a!b|a/b|a#b|a'b|a"b|axb
\'|a\nb|a\}b|a\\b|a\}b|{}|a\|a'b|a\'b|a\"b
v!w|v)w|1|1|2|a)b}|x)y
a{b|c}d|a\\b|a\'b|\n|a!b|c\d
9a)b=7,x=8
c'd\$1\n xy
\' \\ \}
OUT

# #8810: a literal's text is read without the backslash before its own
# delimiter (Pl::InterpScan::undelimit, every quote-like operator alike), and
# only then is it a pattern, a replacement, code or a list; a PATTERN in
# brackets keeps it.
test_cl('a pattern is read without the backslash of its own delimiter', <<'PL', <<'OUT');
my ($v, %h) = ("q", 'a/b' => 'Z');
print qr/a\/b/, qr!a\!b!, qr|a\|b|, qr'a\'b', qr xa\xbx, qr/a\\\/b/, qr/[\/x]/, qr/$v\/z$v/, qr!\Qa\!b.c!, "\n";
print qr{a\}b\{c}, qr{a\|b\/c}, qr(a\)b), qr<a\>b>, "\n";
print join("|", join(",", split m|\||, "a|b"), join(",", split /\//, "a/b/c"), join(",", split /\|/, "a|b")), "\n";
print join("|", map { $_ ? 1 : 0 } scalar("a?b" =~ m?^a\?b$?), "a|b" =~ m{^a\|b$}, "aa" =~ m+^a\+$+, "anb" =~ m na\nbn,
  "b" =~ m-[a\-c]-, 'a\\/b' =~ /^a\\\/b$/, "a" =~ m#^a\#b$#x, "Z" =~ m/^$h{'a\/b'}$/, "3" =~ /^@{[ 6\/2 ]}$/), "\n";
PL
(?^:a/b)(?^:a!b)(?^:a|b)(?^:a'b)(?^:axb)(?^:a\\/b)(?^:[/x])(?^:q/zq)(?^:a\!b\.c)
(?^:a\}b\{c)(?^:a\|b\/c)(?^:a\)b)(?^:a\>b)
a,|,b|a,b,c|a,b
0|1|1|1|1|1|1|1|1
OUT

test_cl('a replacement, its /e code, a tr list, qq and qx are read so too', <<'PL', <<'OUT');
my ($x, $y, %y) = (2, "S", k => "E"); my @a = (1, 2, 3);
my @r = map { my ($in, $f) = @$_; local $_ = $in; $f->(); $_ }
  [ "a+b", sub { s+a\+b+x\+y+ } ], [ "aab", sub { s+a\+b+x\+y+ } ], [ "8 4", sub { s/(\d+)/$1\/$x/ge } ],
  [ "8", sub { s/(\d+)/'$1\/2'/ee } ], [ "ab", sub { s/b/'\/'/e } ], [ "x", sub { s{x}{ "\{a\}" . '\}' }e } ],
  [ "x", sub { s{x}{$y\{k\}} } ], [ "x", sub { s/x/$a[4\/2]/ } ], [ "x8x", sub { s{(8)}/$1\/4/e } ],
  [ "x", sub { s/x/\"$y\"/ } ], [ "x", sub { s"x"\"$y\"" } ], [ "axb", sub { s/(x)/\/$1\// } ], [ "xax", sub { s{a}'b\'c' } ],
  [ "abc-", sub { tr-a\-c-X- } ], [ "anb", sub { y na\nnXn } ], [ "a/b", sub { tr/\//|/ } ];
print join("|", @r), "\n";
print join("|", qq na\nbn, qq!a\!b!, qq{a\}b\{c}, qq 1a\1b1, qx!echo a\!b!, qx necho "a\nb$x"n);
PL
a+b|x+y|4 2|4|a/|{a}}|E|3|x2x|"S"|"S"|a/x/b|xb'cx|XXX-|XXb|a|b
anb|a!b|a}b{c|a1b|a!b
|anb2
OUT

# s557w (the rows leg): a block in a literal whose own text holds the literal's escaped delimiter.
test_cl('#444 #575 #693 #3698 an escaped quote inside ${ } / @{ } of a string and of an s/// replacement; an escaped delimiter in s///e',
  <<'PL', <<'OUT');
no strict 'refs'; our $tag = "M"; our @name = (1, 2); our %hh = (k => 7); my $s = "tag";
print "P:${ \"tag\" }|@{[ \"lit\" ]}|${\ (2*3) }|${\ join(q{,}, 1, 2)}\n";
print "[${\"tag\"}] [@{\"name\"}] [${\"$s\"}] [${\"name\"}[1]] [${\"hh\"}{k}]\n";
my $x = "mAn"; $x =~ s/A/${\ "L\"Q"}/; print "$x\n"; $x = "mAn"; $x =~ s/A/@{[ "L\"Q" ]}/; print "$x\n"; $x = "mAn"; $x =~ s/A/${\ q(L"Q)}/; print "$x\n";
my $t = "abc"; $t =~ s/(\w+)/join(":", split(\/\/, $1))/e; print "$t\n"; $t = "x"; $t =~ s|x|0 \|\| 7|e; print "$t\n";
PL
P:M|lit|6|1,2
[M] [1 2] [M] [2] [7]
mL"Qn
mL"Qn
mL"Qn
a:b:c
7
OUT
test_cl('#5580 #7623 "@::name": the whole array, an element, a hash slice, in a pattern, a replacement and a here-document',
  <<'PL', "[1 2] [1 2] [5 6] [2]\nm\n1 2\n<1 2>\n");
our @k = (1, 2); our %h = (a => 5, b => 6); my $i = 1; print "[@::k] [@::k[0,1]] [@::h{'a','b'}] [@::k[$i]]\n";
print "1 2" =~ /^@::k$/ ? "m\n" : "n\n"; (my $t = "z") =~ s/z/@::k/; print "$t\n"; print <<"E";
<@::k>
E
PL

test_cl('a bracket in a literal or a comment of a block is none (#9084)', <<'PL', <<'OUT');
my ($x, %h) = (6, a => 6, b => 2, '}' => 'R', '{' => 'O'); my @a = (1, 2, 3); my $r = [1, 2]; my $s = "a}b"; $_ = "x}{";
print "@{[ join '{', 1, 2 ]}|@{[ join '}', 1, 2 ]}|${\ join('}', 1, 2)}|@{[ '\'' ]}|@{[ $s =~ /\}/ ? 1 : 0 ]}|@{[ split /}/, $s ]}|$h{'}'}|\n";
print "@{[ $x / 2 ]}|@{[ $h{a} / $h{b} ]}}|@{[ $x / 2, '}' ]}|@{[ @a / 3 ]} /}|@{[ (6) / 2 ]} a/b}|@{[ $#a ]}|@{[ $#{$r} ]}|\n";
(my $t = $_) =~ s/(\})/$h{'}'}/; print "$t "; ($t = $_) =~ s/x/"}"/e; print "$t "; ($t = $_) =~ s/\{/$h{'{'}/; print "$t\n";
print <<E1, <<E2;
@{[ do {
  # a brace } here, isn't it
  42 } ]} tail }
E1
@{[ 4, # four {
  2 ]} tail
E2
PL
1{2|1}2|1}2|'|1|a b|R|
3|3}|3 }|1 /}|3 a/b}|2|1|
xR{ }}{ x}O
42 tail }
4 2 tail
OUT

test_cl('the code of a block in a pattern and in a replacement has its own contexts (#6639)', <<'PL', <<'OUT');
sub f { wantarray ? "L@_" : "S@_" } my @l = (1, 2); my $s;
print qr{@{[ join(',', qw( [a] x )) ]}}, qr/@{[ map { "$_" } @l ]}/, qr/@l[(0, 1)]/, qr/@{[ sprintf '%s-%s', qw(a b) ]}/, "\n";
print "2" =~ m/^@{[ scalar(@l) ]}$/ ? 1 : 0, " ", "a x" =~ /^@{[ join(' ', qw(a x)) ]}$/ ? 1 : 0, "\n";
($s = "xL1 2y") =~ s/@{[ f(1, 2) ]}//; print "$s "; ($s = "q") =~ s/q/@{[ join ',', qw(a b) ]} @{[ f(1) ]}/; print "$s\n";
PL
(?^:[a],x)(?^:1 2)(?^:1 2[(0, 1)])(?^:a-b)
1 1
xy a,b L1
OUT

test_cl('every punctuation variable, wherever it stands in a literal (#2741 #5232 #7650 #8400)', <<'PL', <<'OUT');
no strict; no warnings; my $x = 'X'; my $p = $$; my ($r, $k) = (\$x, 'k'); "abc" =~ /b/;
${"main::}"} = 'B'; %^ = (k => 'V'); @: = (1, 2); @{"main::\$"} = (3, 4); $, = undef; $; = ';'; @, = (7, 8);
print "[$}]|$}", "|$^{$k}|$^{k}|$^W|@:|a@$ y|$,[1]|$;", "|$&|$&.", "|$#:|$#{:}|\n";
print "$$" eq $p ? 1 : 0, "$$." eq "$p." ? 1 : 0, "|$$r|@{[1]}|user@example.com|\n";
@{"main::'"} = (1, 2); %{"main::'"} = (k => 2); ${"main::xy"} = 'Y'; $@ = { k => [5, 6] };
print qr/a$'[1]@'[1]$'{k}@$[1]/, qr/$,[1]$@->{k}[1]$'xy$#$/, "$'xy|$'[1]$'{k}$,[1]$@->{k}[1]\n";
$; = 'q'; print "q" =~ /^$;/ ? 1 : 0, "aB" =~ /a$}/ ? 1 : 0, "x" =~ /a$|x/ ? 1 : 0, "ba" =~ /(a$)/ ? 1 : 0, "x" =~ /x$/ ? 1 : 0, "\n";
PL
[B]|B|V|V|0|1 2|a3 4 y|8|;|b|b.|1|1|
11|X|1|user.com|
(?^:a2224)(?^:86Y1)Y|2286
11111
OUT

test_cl('a package variable in a literal that `:` delimits (#9123)', <<'PL', <<'OUT');
our $r = 'b'; package P; print "bc" =~ m:^$r: ? 1 : 0, qq:a$r.:; (my $s = "abc") =~ s:$r:[$r]:; print "$s\n";
PL
1ab.a[b]c
OUT
