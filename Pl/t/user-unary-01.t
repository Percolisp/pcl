#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# user-unary-01.t — task #453: a USER sub whose prototype makes it one of
# perl's NAMED UNARY OPERATORS takes the named-unary operand site.
#
# perl decides from the prototype alone (toke.c, just_a_word): after its
# leading `;`s, a prototype that is exactly one of `$` `_` `*` `+` or one
# `\X` / `\[…]` group makes a named unary operator — an operator whose operand
# binds LOOSER than `.` `+` `*` … and TIGHTER than comparison and the comma.
# So `f "a" . "b"` is f("ab"), and `g + 1, "\n"` is g(1), "\n".
#
# PCL had TWO operand sites in Pl::PExpr::handle_subcalls: the named-unary one
# (Config's BUILTIN table) ran `_extend_high_prec`, the strictly-single one did
# not — and a user `($)`/`(;$)`/`(*)`/`(_)` sub took the second.  `is_named_unary`
# now answers for a declared sub too, so both shapes reach ONE mechanism.
#
# WHY IT IS WORTH A FILE (the s371 rule, and minus-word-01.t's precedent): the
# shape emits IDENTICALLY across every measured population — 951 files of
# lib/**.pm + cpan-tests + perl's own t/, 0 DIFF, plus corpus-diff identical
# over the 111 — so no corpus can guard it and these rows are the guard.  Every
# expectation is the live `perl` answer, taken by running the same source.
#
# THE NEGATIVES ARE AS LOAD-BEARING AS THE POSITIVES: the routing must NOT
# capture a list operator (`($;$)`, `(@)`, the trailing-`;` `($;)`).
#
# s543ag (item 1b of docs/parser-review-s525.md): the two operand sites are
# ONE (`Pl::PExpr::_operand_extent`) and a builtin's class is perl's toke.c
# class (`Pl::PExpr::Config::%KEYWORD_TOKE`), so close / fileno / eof / tell /
# gmtime / chomp ... are named unaries like perl's and glob / getprotobynumber
# list operators -- the rows at the end of this file, one per kind of class
# change, each with the shapes the change would break.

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

plan tests => 36;

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

# Transpile (PCLCore::transpile FAILS the row on a dropped statement) and run.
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

# Both sides of every row: PCL's answer must be PERL's answer, so a future
# change to either can only agree or fail.
sub both_agree {
    my ($code, $desc) = @_;
    my $perl = `perl @{[ write_pl($code) ]} 2>&1`;
    my $pcl  = run_cl($code);
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}

# ---- the four unary-class prototypes, operand through a high-prec op -------

both_agree('sub f ($) { "f($_[0])" } print f "a" . "b", "\n";',
           '($): the operand extends through `.`');

both_agree('sub o (;$) { "o($_[0])" } print o "a" . "b", "\n";',
           '(;$): a leading `;` is still a named unary');

both_agree('sub s1 (*) { "s1($_[0])" } print s1 "a" . "b", "\n";',
           '(*): a filehandle-slot prototype is a named unary too');

both_agree('sub u (_) { "u($_[0])" } print u "a" . "b", "\n";',
           '(_): the $_-defaulting prototype is a named unary');

both_agree('sub f ($) { "f($_[0])" } my $x = 5; print f $x + 1, "\n";',
           '($): the operand extends through `+`, so f($x + 1)');

both_agree('sub f ($) { "f($_[0])" } my $x = 5; print f $x * 2, "\n";',
           '($): ... and through `*`');

# ---- the comma is the boundary, which is the other half of #453 -----------

both_agree('sub g (*) { "g($_[0])" } print "R=", g + 1, "\n";',
           '(*): the operand STOPS at the comma — g(1), not g(1, "\n")');

both_agree('sub f ($) { "f($_[0])" } print f -1, "\n";',
           '($): a negative literal is the operand, not a subtraction');

# ---- negatives: a LIST operator must not be narrowed ----------------------

both_agree('sub opt ($;$) { "opt(" . join(",", @_) . ")" }'
         . ' my @r = (3, 4); my $s = opt @r[0,1]; print "$s\n";',
           '($;$) is a LIST operator: two args still reach it');

both_agree('sub lst (@) { "lst(" . join(",", @_) . ")" }'
         . ' my $s = lst 3, 4; print "$s\n";',
           '(@) is a list operator, untouched');

both_agree('sub trail ($;) { "trail($_[0])" } my $s = trail "a" . "b";'
         . ' print "$s\n";',
           '($;): a TRAILING `;` keeps it a list operator (perl, toke.c)');

# ---- negatives: the builtins' own operands do not move ---------------------

both_agree('open(F, "<", "/etc/hostname") or die; my $ok = close F;'
         . ' print "ok=$ok\n"; print length "ab" . "cd", "\n";',
           'close FILEHANDLE takes its one operand; length is unchanged');

# ---- task #495: what a BAREWORD means in an operand position --------------
#
# (a) A bareword in a `(*)` slot is the handle/class NAME as a plain string —
#     probed against perl 5.40.3 with `sub fh (*) { ref(\$_[0]) }`: FOO, an
#     OPEN handle G and STDOUT all arrive as SCALAR "FOO"/"G"/"STDOUT", never
#     a glob.  PCL emitted the bareword NODE, which a user sub's argument list
#     has nothing to quote, so it reached SBCL as an unbound variable and
#     killed the run.
both_agree('sub fh (*) { "fh($_[0])" } print fh FOO; print "\n";',
           '(*) slot: a bareword is its NAME as a string');

both_agree('sub fh (*) { "fh($_[0])" } open(G, "<", "/etc/hostname") or die;'
         . ' print fh G; print "\n";',
           '(*) slot: an OPEN handle is still the name, not a glob');

both_agree('sub fh (*) { "fh($_[0])" } print fh(FOO); print "\n";',
           '(*) slot: the PAREN form gives the same answer as the paren-less one');

# The inverse, and it is the reason the rule reads the classifier and not the
# word: perl CALLS a name that is callable here, `(*)` slot or not.
both_agree('sub FOO { "FOO-called" } sub fh (*) { "fh($_[0])" }'
         . ' print fh FOO; print "\n";',
           '(*) inverse: a DECLARED name in the slot is CALLED, not stringified');

# The OTHER inverse, which is the half the two `*` families do NOT share: for
# a BUILTIN handle slot the bareword is always the handle, even when a sub of
# that name exists — `sub FILE1 () {42}; tell FILE1` is -1, not 42 (that is
# t/comp/parser.t:540's shape).
both_agree('sub FILE1 () { 42 } print "t=", (tell FILE1), "\n";',
           'builtin (*) inverse: `tell FILE1` is the HANDLE even with sub FILE1');

# (c) The strictly-single bareword operand ends where perl's precedence says,
#     and `close`/`eof`/`fileno` are named unary operators: their operand runs
#     through everything tighter than named unary and stops at everything
#     looser.  `?` is looser, so `close G ? "a" : "b"` is `close(G) ? …`; PCL
#     read it as `close(G ? …)`, passed the ternary's value to close and died
#     on an unbound `G`.
both_agree('open(G, "<", "/etc/hostname") or die; print close G ? "a" : "b";'
         . ' print "\n";',
           'the bareword operand of `close` ENDS at `?` (#495 shape (c))');

both_agree('open(H, "<", "/etc/hostname") or die; print eof H ? "y" : "n";'
         . ' print "\n";',
           '... and of `eof`, from the same walk');

both_agree('open(F, "<", "/etc/hostname") or die;'
         . ' sub note2 { "note2(" . join("|", @_) . ")" }'
         . ' print note2(close F, "desc"), "\n";',
           '... and still at the comma, which is the case that branch existed for');

# The inverse of (c): `.` binds TIGHTER than a named unary, so perl really does
# read `close G . "x"` as `close("Gx")` — it returns "" for the handle that is
# not open (probed).  A "stop at any operator" rule would have broken it, so
# the operand extent is asserted on the emitted SHAPE (PCL cannot RUN this one
# yet: a registered handle Word inside an expression still emits a bare CL
# symbol — task #530, measured s449r: the fix needs the "which argument slots
# are HANDLE slots" question answered once, which no site can answer from a
# token run alone).
{
    my $cl = PCLCore::transpile("$pl2cl "
        . write_pl('open(G, "<", "/etc/hostname") or die; my $r = close G . "x";'));
    like($cl, qr/\(p-close \(p-\. /,
         '#495 inverse: `close G . "x"` keeps the `.` INSIDE the operand (perl: close("Gx"))');
}

# ---- task #532: a name that is BOTH a declared sub and an open handle ------
#
# perl's open-handle registry says nothing about what a bareword MEANS.  In a
# USER `(*)` slot a DECLARED SUB is CALLED and it WINS over the handle —
# `sub FILE2 {43} tell FILE2; sub fh(*){…} fh FILE2` passes 43 — which is the
# opposite of the BUILTIN handle slot, where the handle wins even against a
# declared sub (`sub FILE1 () {42}; tell FILE1` is -1, t/comp/parser.t:540).
# PCL took the "already a registered handle, leave the Word alone" exit in
# handle_subcalls without asking whether the name is CALLABLE here, so
# `_read_star_slot_bareword` was handed a plain Word it then declined, and the
# leaf emitted the handle's CL SYMBOL: an UNBOUND VARIABLE that killed the run
# — here, and in an `open`'s dup SOURCE slot (#594).  One condition, both.
#
# Emission is IDENTICAL over every measured population (corpus-diff's 111 plus
# 1036 A/B pairs of lib/**.pm + cpan-tests + perl's own t/), so — the s371 rule
# again — these rows ARE the guard.  Expectations are the live perl answers.

both_agree('sub FILE2 {43} tell FILE2; sub fh (*) { "fh(@_)" } print fh FILE2, "\n";',
           '#532: a declared sub in a USER (*) slot is CALLED, handle or not');

# The dup SOURCE slot, #594's site, with the same collision.  The `open` comes
# BEFORE the `sub` on purpose: perl compiles top-down, so the handle slot of
# that `open` really is a handle slot there, and only the LATER dup source sees
# a declared name.
both_agree('open(SRC, ">", "/dev/null") or die; sub SRC { "STDOUT" }'
         . ' my $r = open(my $d, ">&", SRC);'
         . ' print $d "dup-both\n" if $r; close $d if $r; close SRC;',
           '... and in an open\'s dup SOURCE slot too (#594\'s site)');

# THE NEGATIVES: the three readings that must not change.
both_agree('open(G, "<", "/etc/hostname") or die;'
         . ' sub fh (*) { "fh(@_)" } print fh G, "\n"; close G;',
           '#532 inverse: a handle that is NOT a declared sub stays its NAME');

both_agree('sub fh (*) { "fh(@_)" } print fh HH, "\n";',
           '#532 inverse: a bareword that is neither is its NAME');

both_agree('sub FILE1 () {42} print "tell=", tell(FILE1), "\n";',
           '#532 inverse: a BUILTIN handle slot ignores the declared sub');

both_agree('sub G {99} open(G, "<", "/etc/hostname") or die;'
         . ' print "c=", (close(G) ? 1 : 0), " t=", tell(G), "\n";',
           '#532 inverse: close/tell keep the HANDLE when a sub G is declared');

# ---- s543ag: THE BUILTIN CLASS TABLE, one row per kind of class change -------
#
# Each row is a program of labelled lines, perl's answer read live: first the
# shapes the class change fixes, then the shapes it would BREAK if it were
# wrong (the same word before `,`, a comparison, `?`, `||`, a low-precedence
# `or`, inside a list operator's arguments, as a print argument, after `->`).

# (1) a named unary PCL kept "strictly single" (#5751): the operand ran to the
#     first TERM, so the operator applied to the RESULT.  perl: toke.c
#     `case KEY_close: UNI(OP_CLOSE)` -> perly.y `term : UNIOP term`.
both_agree(<<'PL', '#5751: close / tell / readpipe / getpwnam take their operand through `.`, and stop at `,` `<` `?` `||` `or`');
no warnings;
sub fh { open(my $f, "<", $0) or die; $f }
my $f1 = fh(); my $c = close $f1 . "x";          print "a:", (defined $c ? "[$c]" : "U"), "\n";
my $f2 = fh(); my $t = tell $f2 . "x";           print "b:$t\n";
my $r = readpipe "echo " . "hi";                 print "d:$r";
my $g = (getpwnam "ro" . "ot")[0];               print "f:", (defined $g ? $g : "U"), "\n";
my $f4 = fh(); my @l = (close $f4, 1);           print "g:", scalar(@l), "\n";
my $f5 = fh(); my $k = close $f5 < 3;            print "h:[$k]\n";
my $f6 = fh(); my $q = close $f6 ? "y" : "n";    print "i:$q\n";
my $f7 = fh(); my $o = close $f7 || 9;           print "j:$o\n";
my $f8 = fh(); my $w = (close $f8 or 9);         print "k:$w\n";
my $f9 = fh(); my $j = join ",", close $f9, 2;   print "l:$j\n";
my $fa = fh(); print "m:", tell $fa, "\n";
{ package O; sub close { "O::close(@_[1..$#_])" } } my $ob = bless {}, "O";
print "p:", $ob->close("a" . "b"), "\n";
PL

# (2) ... the same for a VALUE operand: gmtime / localtime / sleep / alarm /
#     getgrgid (`(gmtime 0 + 86400)` had ONE element).
both_agree(<<'PL', '#5751: gmtime / localtime / sleep / alarm / getgrgid take `0 + 86400`, and stop at `,` `lt` `?`');
no warnings;
my @t = (gmtime 0 + 86400);                      print "a:", scalar(@t), " $t[3]\n";
my $s = scalar(gmtime 86400 * 2);                print "b:$s\n";
my $l = (localtime 0 + 60)[1];                   print "c:", (defined $l ? "ok" : "U"), "\n";
my $z = sleep 0 * 2;                             print "d:$z\n";
my $a0 = alarm 0 + 0;                            print "e:$a0\n";
my $gg = (getgrgid 0 + 0)[0];                    print "f:", (defined $gg ? "ok" : "U"), "\n";
my @u = (gmtime 0, 1);                           print "g:", scalar(@u), "\n";
my $v = gmtime 0 lt "T" ? "lt" : "ge";           print "h:$v\n";
my @w = (gmtime 0 ? "y" : "n");                  print "i:@w\n";
my @x = (gmtime(0) + 1);                         print "j:", scalar(@x), "\n";
print "k:", scalar(gmtime 0), "\n";
sub rf { return gmtime 0, 1 } my @r = rf();      print "l:", scalar(@r), "\n";
my @p = ("p"); push @p, gmtime 0 + 86400, 2;     print "m:", scalar(@p), "\n";
my @m = map { scalar gmtime $_ * 86400 } 1;      print "n:@m\n";
PL

# (3) chomp / chop are NAMED UNARIES (#5752; PCL had them as list operators):
#     `chomp $s, 2` chomps $s only and yields two elements.
both_agree(<<'PL', '#5752: chomp / chop take ONE operand -- the comma, `||` and `?` are outside');
no warnings;
my $s = "a\n"; my @c = (chomp $s, 2);            print "a:", scalar(@c), " [$s]\n";
my $t = "ab"; my @d = (chop $t, 2);              print "b:", scalar(@d), " [$t]\n";
my $u = "x\n"; my $v = "y\n"; chomp $u, $v;      print "c:[$u][$v]\n";
my $w = "pq"; print "d:", chop $w, "\n";
my $x = "z\n"; my $j = join "-", chomp $x, 7;    print "e:$j\n";
my @a = ("a\n", "b\n"); chomp @a;                print "f:@a\n";
my ($p, $q) = ("p\n", "q\n"); chomp($p, $q);     print "g:[$p][$q]\n";
chomp(my $m = "m\n");                            print "h:[$m]\n";
my $n = "n\n"; my $k = chomp $n || 5;            print "i:$k\n";
my $o = "o\n"; my $r = chomp $o ? "y" : "n";     print "j:$r\n";
my $y = "yy"; my $e = (chop $y or 9);            print "l:$e\n";
$_ = "dflt\n"; chomp;                            print "m:[$_]\n";
PL

# (4) glob / getprotobynumber are LIST operators (#5752; PCL stopped at the
#     first term): `glob $p || "x"` is glob($p || "x").  Their prototypes
#     `(_;)` / `($;)` read as ONE slot -- the class comes from toke.c.
both_agree(<<'PL', '#5752: glob / getprotobynumber take `$p || "x"` and `6 + 0`; `or` and parens stay outside');
no warnings;
my $pat = "*.nonexist-s543ag";
my @g = (glob $pat || "x");                      print "a:", scalar(@g), "\n";
my @h = (glob "*.nonexist" . "-s543ag");         print "b:", scalar(@h), "\n";
my @p = (getprotobynumber 6 || 7);               print "c:", scalar(@p), "\n";
my $q = getprotobynumber 6 + 0;                  print "d:", (defined $q ? $q : "U"), "\n";
my @i = (glob $pat or "x");                      print "e:", scalar(@i), "\n";
my @j = (glob($pat), 1);                         print "f:", scalar(@j), "\n";
my $k = glob("x-s543ag-none") ? "y" : "n";       print "g:$k\n";
my @l = map { glob $_ } "a-s543ag";              print "h:@l\n";
my @m = (getprotobynumber(6), 1);                print "i:", scalar(@m), "\n";
print "j:", scalar(getprotobynumber 6), "\n";
PL

# (5) the six names that had NO row (#5753): lock / reset / study are named
#     unaries (`(lock $s, 2)` has two elements; PCL read `lock $s, 2` as the
#     indirect method call $s->lock(2) and died), unlink / pipe / select list
#     operators.
both_agree(<<'PL', '#5753: lock / reset / study take one operand, unlink / pipe / select a list');
no warnings;
my $s = "Ab";
my @l = (lock $s, 2);                            print "a:", scalar(@l), "\n";
my @r = (reset "x", 2);                          print "b:", scalar(@r), "\n";
my @t = (study "x", 2);                          print "c:", scalar(@t), "\n";
print "d:", lock $s, "\n";
sub rf { return study "x", 2 } my @q = rf();     print "e:", scalar(@q), "\n";
my @p = ("p"); push @p, reset "x", 2;            print "f:", scalar(@p), "\n";
my $n = study $s . "c";                          print "h:", ($n ? 1 : 0), "\n";
my $u = lock $s || 9;                            print "i:$u\n";
my $v = study $s ? "y" : "n";                    print "j:$v\n";
my $w = (reset or 9);                            print "k:$w\n";
open(my $o, ">", "/tmp/s543ag-uu-$$.txt") or die; close $o;
my $k = unlink "/tmp/s543ag-uu-$$.txt", "/tmp/s543ag-none-$$";  print "l:$k\n";
my @x = (unlink "/tmp/s543ag-none-$$" || "/tmp/s543ag-none2-$$");  print "m:@x\n";
my $old = select STDERR; select $old;            print "n:", ($old eq "main::STDOUT" ? "ok" : $old), "\n";
my $sp = select(STDOUT);                         print "o:", ($sp =~ /STDOUT/ ? "ok" : $sp), "\n";
my $pr = pipe(my $rd, my $wr);                   print "p:$pr\n";
my $pq = (pipe PR, PW or 9);                     print "q:$pq\n";
PL

# (6) chmod's prototype is `(@)`: an EMPTY list is legal and answers 0 (#5752's
#     three ARITY cells; PCL's chmod demanded a mode and died).
both_agree(<<'PL', '#5752: chmod with no list answers 0; chmod MODE, LIST unchanged');
no warnings;
$_ = "/tmp/s543ag-none";
my $a = chmod;                                   print "a:$a\n";
my $b = chmod();                                 print "b:$b\n";
my $c = -chmod;                                  print "c:$c\n";
my @e = (); my $d = chmod @e;                    print "d:$d\n";
open(my $o, ">", "/tmp/s543ag-uc-$$") or die; close $o;
my $f = chmod 0600, "/tmp/s543ag-uc-$$";         print "f:$f\n";
unlink "/tmp/s543ag-uc-$$";
my $h = chmod 0644, "/tmp/s543ag-none", "/tmp/s543ag-none2";  print "h:$h\n";
PL

# (7) `unlink` with NO operand reads `$_` (#1930: the arity row [-1,-2] of
#     #5753 gives the list operator perl's `$_` default; the base unlinked
#     nothing and returned 0) -- also as a statement modifier's body and through
#     a `for` alias; a call WITH an operand, even an empty array, gains no `$_`.
both_agree(<<'PL', '#1930: a bare unlink unlinks $_ and returns the count; an operand gains no $_');
no warnings;
my $d = "/tmp/s543ag-1930-$$";
mkdir $d or die "mkdir: $!";
for my $f ("f1", "f2", "f3") { open(my $o, ">", "$d/$f") or die; close $o }
$_ = "$d/f1";
my $n = unlink;                          print "a:$n ", (-e "$d/f1" ? "kept" : "gone"), "\n";
$_ = "$d/f2";
my @l = ("$d/none");
my $m = unlink @l;                       print "b:$m ", (-e "$d/f2" ? "kept" : "gone"), "\n";
my @e = ();
my $z = unlink @e;                       print "c:$z ", (-e "$d/f2" ? "kept" : "gone"), "\n";
unlink for "$d/f2", "$d/f3";             print "d:", (-e "$d/f2" || -e "$d/f3" ? "kept" : "gone"), "\n";
rmdir $d;                                print "e:", (-d $d ? "kept" : "gone"), "\n";
PL

# #271 (s555j): a `my (LIST)` that is the WHOLE argument run of a builtin list
# operator is its argument LIST -- `pipe my ($r, $w)` was handed ONE argument and
# the form did not compile (System::Command).  Fails on -166.
both_agree(<<'P', '#271: pipe / rename / atan2 / index with my (LIST) as the whole argument run, with parentheses and without');
{ pipe my ($r, $w) or die; print {$w} "a\n"; close $w; print scalar <$r>; }
{ pipe(my ($r, $w)) or die; print {$w} "b\n"; close $w; print scalar <$r>; }
{ if (pipe my ($r, $w)) { print {$w} "c\n"; close $w; print scalar <$r>; } }
{ pipe our ($r, $w); print {$w} "d\n"; close $w; print scalar <$r>; }
{ pipe my ($r), my ($w); print {$w} "e\n"; close $w; print scalar <$r>; }
print rename(my ($p, $q)) ? "renamed" : "no", " ", (atan2 my ($y, $x)), " ", index(my ($s, $t)), "\n";
P
both_agree(<<'P', '#271: ... and where the list is ONE operand among others, or a user sub\'s, it stays what it was');
sub f { $_[0] = "A"; $_[1] = "B" if @_ > 1; scalar @_ } sub g ($) { scalar @_ } sub h (&@) { scalar @_ }
print f(my ($a1, $b1)), $a1, $b1, " ", f(my ($c1, $d1), 5), $c1, $d1, " ", g(my ($e1, $f1)), h { 1 } my ($i1, $j1); print "\n";
my @a = (1); push @a, my ($k, $l); unshift @a, my ($m, $n) = (7, 8); print scalar(@a), "$a[0]$a[1]$m$n\n";
chomp(my ($o, $z) = ("x\n", "y\n")); splice @a, my ($u, $v) = (0, 1); print "$o$z", scalar(@a), "\n";
print join("-", map { defined $_ ? $_ : "u" } my ($aa, $bb)), "\n";
P
