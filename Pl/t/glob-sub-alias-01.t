#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# glob-sub-alias-01.t — s454ae: CODE ASSIGNED TO A TYPEGLOB IS A SUB
# DECLARATION, prototype included, from the moment the assignment RUNS
# (Test2::Util's `BEGIN { *try = \&_manual_try }` family), and A MODULE'S
# SUBS ARE IN ITS STASH whatever the import list says (a package-QUALIFIED
# call site parses with the declared prototype:
# `List::Util::first { … } @list` unimported).
#
# Mechanism: Pl::Parser::glob_sub_alias_fact / glob_sub_alias_stmts /
# _glob_alias_sig_info (consumed by the module facts walk for every
# load-time assignment, and by Parser2's pre-scan for same-file BEGIN
# blocks only), Environment::add_pkg_prototype + _proto_entry's
# qualified-first read.  Every expectation below is the live perl 5.40
# answer (probed s454ae/s455).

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

plan tests => 12;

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

# ── 1. Same-file BEGIN, \&TARGET spelling: the alias carries the target's
# (&;@) prototype, so the block-form call parses ────────────────────────────
is(run_cl(<<'PL'),
sub _t (&;@) { my ($cb, @r) = @_; return ($cb->(), @r) }
BEGIN { *tt = \&_t; }
my @x = tt { 42 } 7, 8;
print "x=@x\n";
PL
   "x=42 7 8\n",
   'BEGIN { *tt = \&_t } makes tt a (&;@) block-form call');

# ── 2. The HAVE_PERLIO shape: agreeing anon-sub candidates across a ternary
# give a zero-arg prototype, so the name is a TERM (`HP ? … : …` must not
# read HP as a list operator that swallows the `?`) ─────────────────────────
is(run_cl(<<'PL'),
BEGIN { *HP = 1 ? sub () { 5 } : sub () { 6 }; }
my $v = HP ? "yes" : "no";
print "v=$v hp=", HP + 1, "\n";
PL
   "v=yes hp=6\n",
   '*HP = COND ? sub(){5} : sub(){6} makes HP a zero-arg term');

# ── 3. MODULE side: a file-scope alias in a use'd module runs at load, so
# it is a compile-time fact for the user file (Test2::Util's spelling) ──────
my $moddir = tempdir(CLEANUP => 1);
mkdir "$moddir/My" or die "mkdir: $!";
open my $mfh, '>', "$moddir/My/AliasMod.pm" or die "module fixture: $!";
print $mfh <<'MOD';
package My::AliasMod;
use strict; use warnings;
require Exporter; our @ISA = ('Exporter');
our @EXPORT = ('mtry', 'mkon');
sub _mt (&;@) { my ($cb, @r) = @_; return ($cb->(), @r) }
*mtry = \&_mt;
BEGIN { *mkon = sub () { 7 } }
1;
MOD
close $mfh;
is(run_cl(<<PL),
use lib "$moddir";
use My::AliasMod;
my \@x = mtry { 40 } 1;
print "x=\@x\\n";
print "k=", mkon + 1, "\\n";
PL
   "x=40 1\nk=8\n",
   'a use\'d module\'s file-scope *mtry = \&_mt is a (&;@) fact; BEGIN sub() a term');

# ── 4. QUALIFIED, UNIMPORTED: the module's stash answers the prototype even
# when the name was never imported (and the flat table must NOT change —
# List::Util is use'd empty here) ───────────────────────────────────────────
is(run_cl(<<'PL'),
use List::Util ();
my $f = List::Util::first { $_ > 1 } (1,2,3);
print "f=$f\n";
my $s = List::Util::reduce { $a + $b } (1,2,3,4);
print "s=$s\n";
PL
   "f=2\ns=10\n",
   'List::Util::first { … } LIST parses block-form without an import');

# ── 5. INVERSE: candidates that DISAGREE contribute no fact (perl's answer
# depends on which branch ran; guessing is how silent-wrongs start) — the
# parenthesized call still works ────────────────────────────────────────────
is(run_cl(<<'PL'),
BEGIN { *amb = 0 ? sub (&;@) { 1 } : sub () { 2 }; }
print "amb=", amb(), "\n";
PL
   "amb=2\n",
   'disagreeing candidates register nothing; amb() with parens still right');

# ── 6. WHOLE-GLOB alias in a use'd module (#3851, Test::Warn's
# `*warning_like = *warnings_like;`): `*NAME = *TARGET` aliases the CODE slot
# too, so the target's (&$;$) prototype is a fact; `*TARGET{CODE}` likewise ──
open my $wfh, '>', "$moddir/My/GlobAlias.pm" or die "module fixture: $!";
print $wfh <<'MOD';
package My::GlobAlias;
use strict; use warnings;
require Exporter; our @ISA = ('Exporter');
our @EXPORT = ('wl', 'wc');
sub wls (&$;$) { my ($c, $re, $d) = @_; return "wls " . $c->() . " $re $d" }
no warnings 'once';
*wl = *wls;
*wc = *wls{CODE};
1;
MOD
close $wfh;
is(run_cl(<<PL),
use lib "$moddir";
use My::GlobAlias;
print wl { 1 } qr{x}i, "desc";
print "\\n";
print wc { 2 } "s", "d2";
print "\\n";
PL
   "wls 1 (?^i:x) desc\nwls 2 s d2\n",
   "a use'd module's *wl = *wls / *wc = *wls{CODE} carry wls's (&\$;\$) prototype");

# ── 7. Same-file BEGIN whole-glob alias: a block-form target and a `($)`
# named-unary target (perl: `(o1 "a", "b")` is a TWO-element list) ──────────
is(run_cl(<<'PL'),
sub wls (&$;$) { my ($c, $re, $d) = @_; return "wls " . $c->() . " $re $d" }
sub one ($) { "one(@_)" }
BEGIN { *wb = *wls; *o1 = *one; }
print wb { 3 } "r", "d3";
print "\n";
my @l = (o1 "a", "b");
print scalar(@l), " @l\n";
PL
   "wls 3 r d3\n2 one(a) b\n",
   'BEGIN { *wb = *wls; *o1 = *one } carries the (&$;$) and ($) prototypes');

# ── 8. A LIST assignment to typeglobs stores through the glob assignment the
# scalar spelling uses, one slot per glob (#4442, s536f: it stored NOTHING --
# p-list-='s element store wrote into a fresh glob object).  Static, dynamic
# `*{"P::x"}` and qualified globs; ref, code, array and glob-to-glob values; a
# glob beside a scalar; the count and the list value.  FAILS on c8886b61. ──
is(run_cl(<<'PL'),
no strict 'refs';
my $caller = "main";
our ($x, $y) = ("x0", "y0");
(*{"${caller}::x"}, *{"${caller}::y"}) = (\"x1", \"y1"); print "1 $x $y\n";
(*x, *y) = (\"x2", \"y2"); print "2 $x $y\n";
sub f { "f" } our @arr = (1, 2);
(*g, *h) = (\&f, \@arr); print "3 ", g(), " @h\n";
our ($c, @c) = ("c", 7); our ($d, @d) = ("d", 8);
(*a, *b) = (*c, *d); print "4 $a @a $b @b\n";
(*z) = \*c; print "5 $z\n";
my $s; ($s, *q) = (1, \"qq"); print "6 $s $q\n";
my $n = () = (*m1, *m2) = (\"m1", \"m2"); print "7 $n $m1 $m2\n";
our $p = "p"; (*P::p) = (\$p); print "8 $P::p\n";
my @r = ((*r1, *r2) = (\"r1", \"r2")); print "9 ", scalar(@r), " $r1 $r2\n";
PL
   "1 x1 y1\n2 x2 y2\n3 f 1 2\n4 c 7 d 8\n5 c\n6 1 qq\n7 2 m1 m2\n8 p\n9 2 r1 r2\n",
   '(*x, *y) = LIST assigns each glob (#4442)');

# ── 9. s551a (#4793 member 2): the glob spelled with a LITERAL name in braces
# -- `*{"PKG::NAME"}` / `*{'NAME'}` -- is the same glob, so a BEGIN-time
# `= sub (PROTO) {...}` declares the prototype exactly as `*NAME = ...` does:
# the `()` constant takes no argument (`Y + 1` is 8, not Y(+1)), a closure
# constant too, `($)` takes ONE argument, `(&@)` a block, `(\@)` the array by
# reference, a qualified name lands in its own package, an unqualified one in
# the current package.  A COMPUTED name (`*{"main::$n"}`) stays unread (member
# 1's detector reports its call).  FAILS on 8d189b89: 7 / 1023 / one(a b) /
# a dropped block call / 0 0 / nothing (print's handle slot). ──
is(run_cl(<<'PL'),
BEGIN { no strict "refs"; *{"main::Y"} = sub () { 7 }; }
print Y, " ", Y + 1, "\n";
BEGIN { no strict "refs"; my $v = 1023; *{"main::mfe"} = sub () { $v }; }
print mfe+1, "\n";
BEGIN { no strict "refs"; *{"main::one"} = sub ($) { "one(@_)" } }
my @r = (one "a", "b"); print "@r\n";
BEGIN { no strict "refs"; *{'main::blk'} = sub (&@) { my $c = shift; join ",", map { $c->() } @_ } }
print blk { $_ * 2 } 1, 2, 3; print "\n";
BEGIN { no strict "refs"; *{"cnt"} = sub (\@) { scalar @{$_[0]} } }
my @a = (1, 2, 3); print cnt(@a), " ", (cnt @a), "\n";
package Foo;
BEGIN { no strict "refs"; *{"Bar::K"} = sub () { 5 }; *{'Z'} = sub () { 9 } }
print Z + 1, " ", Bar::K + 1, "\n";
PL
   "7 8\n1024\none(a) b\n2,4,6\n3 3\n10 6\n",
   'a literal braced glob name in BEGIN declares the assigned sub\'s prototype (#4793)');

# ── 10. s551a (review): the ORDER RULE -- a BEGIN-time glob alias and a named
# `sub NAME` of the same file are two facts of one name, and the one LATER in
# source order decides a call below both (ir-spec 5.2, #2871's "from its
# position" for the two kinds together; Environment::_sited_record keeps them
# as a source-order chain).  A named definition below the alias REDEFINES the
# sub at compile time, whether or not the alias ran (a list call v(1 x), `($)`
# b(1) x, `()` 10 x), both spellings of the glob; an alias below the
# definition redefines it (6 x); a later BODILESS `sub F;` does not displace
# the alias's `()` (perl keeps a defined sub's prototype).  FAILS on 17b7b5ba
# (the alias, registered after the named-sub pre-scan, replaced the record:
# 1 x / a dropped statement / 5 / 9 x). ──
is(run_cl(<<'PL'),
no warnings;
BEGIN { if (0) { *V = sub () { 5 } } }
sub V { "v(@_)" }
my @v = (V + 1, "x"); print "@v\n";
BEGIN { if (0) { *{"main::V2"} = sub () { 5 } } }
sub V2 { "v2(@_)" }
my @v2 = (V2 + 1, "x"); print "@v2\n";
BEGIN { *A = sub () { 5 } }
sub A { "a(@_)" }
my @a = (A + 1, "x"); print "@a\n";
BEGIN { *{"main::B"} = sub () { 5 } }
sub B ($) { "b(@_)" }
my @b = (B 1, "x"); print "@b\n";
sub W { "w(@_)" }
BEGIN { *W = sub () { 5 } }
my @w = (W + 1, "x"); print "@w\n";
sub W2 { "w2(@_)" }
BEGIN { *{"main::W2"} = sub () { 5 } }
my @w2 = (W2 + 1, "x"); print "@w2\n";
BEGIN { *{'F'} = sub () { 5 } }
sub F;
my @f = (F + 1, "x"); print "@f\n";
BEGIN { *G = sub ($) { $_[0] * 2 } }
sub G () { 9 }
my @g = (G + 1, "x"); print "@g\n";
PL
   "v(1 x)\nv2(1 x)\na(1 x)\nb(1) x\n6 x\n6 x\n6 x\n10 x\n",
   'a glob alias and a named sub of one name: the later in source order decides the call');

# ── 11. s551a (the gate after the review fix): a fact that perl COMPILES
# decides, one that only RUNS does not.  A BEGIN-time alias below a `use
# constant` redefines it (9 10; main gave 3 4).  A FILE-SCOPE `*R = sub () {
# 9 }` runs after the file is compiled: it is PCL's arity hint for a name
# nothing else declares and never displaces an earlier fact -- a named sub (R
# stays a list call), a forward declaration, a `use constant` (its fold, 4 x;
# &Q sees the new sub).  FAILS on 00e582f9 (the run-time glob was the later
# fact: 10 x three times) and on main e02c741e (3 4). ──
is(run_cl(<<'PL'),
no warnings;
use constant PI => 3;
BEGIN { *PI = sub () { 9 } }
my @p = (PI, PI + 1); print "@p\n";
sub R { 3 }
*R = sub () { 9 };
my @r = (R + 1, "x"); print "@r\n";
sub F;
*F = sub () { 9 };
my @f = (F + 1, "x"); print "@f\n";
use constant Q => 3;
*Q = sub () { 9 };
my @q = (Q + 1, "x", &Q); print "@q\n";
PL
   "9 10\n9\n9\n4 x 9\n",
   "a compiled fact decides, a run-time glob assignment never displaces an earlier fact");

# ── 12. s551e (#6503): a literal eval text of `sub NAME (PROTO) {...}`
# definitions in a BEGIN body declares each prototype to the parse below it,
# as the glob alias does (Pl::Parser::eval_text_sub_facts, read at
# begin_eval_literal's positions by glob_sub_alias_stmts' walk): `()` `($)`
# `(&@)` and none; '' / q{} / a here-document; several subs in one text; an
# INTERPOLATED body with a literal name and prototype (`(\$)` in a "" text is
# `($)`); both arms of an if/else agreeing; `unless defined &NAME` (and an
# earlier definition keeps its own prototype: the text never ran); a value
# READ (`or die`); a `use` line beside the subs; a qualified name; a bodiless
# forward declaration above the definition; a `package R;` inside the BEGIN body
# (the subs are R's; Q's own later `sub RK` is another sub).  run_cl merges stderr, so the row
# also says the detector stays QUIET.  FAILS on 143bb968 (1:1, one(4 5), a
# dropped block call, ... and an announcement per name). ──
is(run_cl(<<'PL'),
no warnings;
BEGIN { eval "sub HAS () { 1 }" }
my $h = HAS + 1; print "1:$h\n";
BEGIN { eval 'sub ONE ($) { "one(@_)" }' }
my @o = (ONE 4, 5); print "2:@o\n";
BEGIN { eval q{ sub BLK (&@) { my $c = shift; join ",", map { $c->($_) } @_ } } }
my $b = BLK { $_[0] * 2 } 1, 2, 3; print "3:$b\n";
BEGIN { eval q{ sub NOP { "nop(@_)" } } }
my @n = (NOP 1, 2); print "4:@n\n";
BEGIN { eval <<'END';
sub HD () { 10 }
END
}
my $hd = HD + 1; print "5:$hd\n";
BEGIN { eval q{ sub S1 () { 3 } sub S2 ($) { $_[0] * 7 } 1; } }
my @s = (S1 + 1, S2 2, 9); print "6:@s\n";
BEGIN { my $v = 42; eval "sub IV () { $v }" }
my $iv = IV + 1; print "7:$iv\n";
BEGIN { if ($] > 5) { eval "sub ARM () { 1 }" } else { eval "sub ARM () { 0 }" } }
my $arm = ARM + 1; print "8:$arm\n";
BEGIN { eval "sub GD () { 1 }" unless defined &GD; }
my $gd = GD + 1; print "9:$gd\n";
sub PRE () { 11 }
BEGIN { eval q{ sub PRE ($) { "pre(@_)" } } unless defined(&PRE) }
my @pre = (PRE + 1, 2); print "10:@pre\n";
BEGIN { eval "sub OK1 () { 4 }; 1" or die $@ }
my $ok1 = OK1 + 1; print "11:$ok1\n";
BEGIN { eval "use strict; sub UB (\$) { \"ub(\@_)\" }" }
my @ub = (UB 1, 2); print "12:@ub\n";
BEGIN { eval "sub Foo::Q () { 2 }" }
my $q = Foo::Q + 1; print "13:$q\n";
BEGIN { eval "sub FW (\$);" }
my @fw = (FW 1, 2); print "14:@fw\n";
sub FW { "fw(@_)" }
package Q;
BEGIN { package R; eval q{ sub RK ($) { "rk(@_)" } } }
my @c = (R::RK 1, 2); print "15:@c\n";
sub RK { "q(@_)" }
my @d = (RK 1, 2); print "16:@d\n";
PL
   "1:2\n2:one(4) 5\n3:2,4,6\n4:nop(1 2)\n5:11\n6:4 14 9\n7:43\n8:2\n9:2\n10:12 2\n11:5\n12:ub(1) 2\n13:3\n14:fw(1) 2\n15:rk(1) 2\n16:q(1 2)\n",
   'a literal eval text of sub definitions in BEGIN declares their prototypes (#6503)');
