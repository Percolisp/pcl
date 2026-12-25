#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# #2636's copy-back wraps a raw-slot scalar argument of an UNSEEN callee;
# a callee in one of perl's CORE namespaces (builtin::, utf8::, Internals::,
# CORE::) is the runtime's and is exempt unless it is a builtin that writes
# its argument (task #3348).  Rows 1-3 read the emission, row 4 runs vs perl.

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

sub run_perl {
    my ($code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return `perl $file 2>&1`;
}

# Transpile and run CL, return output
sub run_cl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;

    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});

    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;

    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s*Undefined.*\n//gm;
    $output =~ s/^-->.*\n//gm;
    $output =~ s/^==>.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub cl_of {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return PCLCore::transpile(qq{$pl2cl $pl_file});
}

# 1-3. #3348: a callee in a CORE namespace is not an unseen user sub -- no
#      copy-back box around its raw-slot argument; a module-qualified callee
#      still gets one (#2636).
my $cl = cl_of(<<'PERL');
my $x = 1; my $y = 2; my $z = 3;
my $t = builtin::reftype($x);
my $u = utf8::native_to_unicode($y);
my $v = Foo::bar($z);
print defined $t ? "d" : "u", " $u\n";
PERL
unlike($cl, qr/--pcl-cb--\d+ \$x\b/, 'builtin:: callee: no copy-back of a raw-slot argument');
unlike($cl, qr/--pcl-cb--\d+ \$y\b/, 'utf8:: callee: no copy-back of a raw-slot argument');
like($cl, qr/--pcl-cb--\d+ \$z\b/, 'a module-qualified callee is still an unseen callee (#2636)');

# 4. the core builtins that DO write their argument still do.
{
    my $code = <<'PERL';
my $s = "\x{e9}"; utf8::encode($s); print length($s), "\n";
my $b = "\xc3\xa9"; utf8::decode($b); print length($b), "\n";
my $n = 65; print utf8::native_to_unicode($n), " $n\n";
PERL
    is(run_cl($code), run_perl($code), 'utf8:: writers still write, readers still read');
}

# 5. #7420: the call inside an EMBEDDED BLOCK (eval / do / map / grep / sort, an
#    anonymous sub): the block is annotated as its own region, and the enclosing
#    region's raw slot is still copied back.  Every variable is declared once
#    per sub: a name declared twice in a region is boxed and hides the bug.
{
    my $code = <<'PERL';
package R; sub ap { $_[1] .= $_[2]; 1 } package main; my $r = bless {}, 'R'; sub fa { $_[0] .= "w"; 1 }
sub e1 { my $o = ""; eval { $r->ap($o, 'x'); 1 }; $o }
sub e2 { my $o = ""; my $m = 'ap'; eval { $r->$m($o, 'x'); 1 }; $o }
sub e3 { my $o = ""; my $c = \&fa; eval { $c->($o); &$c($o); main::fa($o); 1 }; $o }
sub e4 { my ($v) = @_; eval { $r->ap($v, 'x'); 1 }; $v }
sub s1 { my $o = ""; my $f = sub { $r->ap($o, 'x') }; $f->(); $f->(); $o }
sub s2 { my $o = ""; my $f = sub { fa($o) }; $f->(); $o }
sub s3 { my $o = ""; my $f = sub { my $g = sub { $r->ap($o, 'x') }; $g->() }; $f->(); $o }
sub s4 { my $o = ""; my $f = sub { my $o = "in"; $r->ap($o, 'x'); $o }; $f->() . "|$o" }
sub d1 { my $o = ""; do { $r->ap($o, 'x') }; $o }
sub m1 { my $o = ""; my @x = map { $r->ap($o, $_) } 1 .. 3; $o }
sub g1 { my $o = ""; my @x = grep { $r->ap($o, $_) } 1 .. 3; $o }
sub c1 { my $o = ""; my @x = sort { $r->ap($o, 's'); $a <=> $b } 2, 1; $o }
sub x1 { my $o = ""; (my $t = "a") =~ s/a/$r->ap($o, 'x')/e; "$t$o" }
sub b1 { my $o = ""; $o .= "abc"; my $f = sub { $r->ap($o, 'x') }; $f->(); $o .= "d"; $o }
print join(",", e1(), e2(), e3(), e4("p"), s1(), s2(), s3(), s4(), d1(), m1(), g1(), c1(), x1(), b1()), "\n";
PERL
    is(run_cl($code), run_perl($code), 'a write through $_[N] from inside an embedded block reaches the variable (#7420)');
}

# 6. #7420: a captured string buffer -- the closure's reads are classified by
#    nobody, so the slot is no str-buffer: `defined` saw a defined "", and a
#    returned buffer changed under its reader.
{
    my $code = <<'PERL';
sub u { my $s; my $f = sub { defined $s ? "def" : "undef" }; my $a = $f->(); $s .= "x"; $a . $f->() . $s }
sub v { my $s = ""; $s .= "a"; my $f = sub { return $s }; my $x = $f->(); $s .= "b"; $x }
print u(), " ", v(), "\n";
PERL
    is(run_cl($code), run_perl($code), 'a captured accumulator reads as perl reads it (#7420)');
}

# 7. #7640: the call as the TAIL of an eval / do block, whose value the block
#    returns (row 5's calls are followed by `; 1` or assigned).  Each variable
#    is declared once and read once: another use boxes it and hides the bug.
{
    my $code = <<'PERL';
sub M::set { $_[1] = $_[2] } my $o = bless {}, 'M'; my $q = '';
my $f = eval { $o->set($q, "one") }; print "[$q]\n";
my $q2 = ''; eval { $o->set($q2, "two") }; print "[$q2]\n";
my $q3 = ''; my $g = do { $o->set($q3, "three") }; print "[$q3]\n";
sub w1 { my $b1 = ''; my $r = eval { $_[0]->set($b1, 's1') }; $b1 } print w1($o), "\n";
sub w2 { my $b2 = ''; eval { return $_[0]->set($b2, 's2') }; $b2 } print w2($o), "\n";
sub w3 { my $b3 = ''; my $r = do { $_[0]->set($b3, 's3') }; $b3 } print w3($o), "\n";
PERL
    is(run_cl($code), run_perl($code), 'a write through $_[1] by the call that ends an eval / do block (#7640)');
}

# 8-9. #7620: a `for my $v (LIST)' variable handed to a callee that may write
#    `$_[N]': the write belongs to the list's ELEMENT, so the loop is no read-only
#    one (the copy-back above is a `my' slot's).
{
    my $code = <<'PERL';
package R; sub ap { $_[1] .= $_[2]; 1 } package main; my $r = bless {}, 'R'; sub fa { $_[0] .= "w"; 1 }
sub a1 { my @l = ('a','b'); for my $v (@l) { $r->ap($v, 'x') } "@l" }
sub a2 { my @l = ('a','b'); my $m = 'ap'; for my $v (@l) { $r->$m($v, 'x') } "@l" }
sub a3 { my @l = ('a','b'); my $c = \&fa; for my $v (@l) { $c->($v) } "@l" }
sub a4 { my @l = ('a','b'); my $c = \&fa; for my $v (@l) { &$c($v) } "@l" }
sub a5 { my @l = ('a','b'); for my $v (@l) { main::fa($v) } "@l" }
sub a6 { my @l = ('a','b'); for my $v (@l) { eval { $r->ap($v, 'x'); 1 } } "@l" }
sub a7 { my @l = ('a','b'); for my $v (@l) { my $f = sub { $r->ap($v, 'x') }; $f->() } "@l" }
sub a8 { my @l = ('a','b'); for my $v (@l) { my $f = sub { fa($v) }; $f->() } "@l" }
sub a9 { my @l = ('b','a'); for my $v (sort @l) { $r->ap(($v), 'x') } "@l" }
sub b1 { my $l = ['a','b']; for my $v (@$l) { $r->ap($v, 'x') } "@$l" }
sub b2 { my ($x, $y) = ("p", "q"); for my $v ($x, $y) { $r->ap($v, 'x') } "$x $y" }
print join("|", a1(), a2(), a3(), a4(), a5(), a6(), a7(), a8(), a9(), b1(), b2()), "\n";
PERL
    is(run_cl($code), run_perl($code), 'a write through $_[N] of a foreach variable reaches the element (#7620)');
    # The licence stays where nothing can write the element: an invocant, an
    # expression, a known reader of this file.
    my $out = cl_of('sub rd { my ($x) = @_; $x } sub h { my @l = (1,2); my @m = (3); my @n = (4); my $o = shift; '
      . 'for my $u (@l) { $u->run } for my $v (@m) { $o->m($v + 1, "$v") } for my $w (@n) { rd($w) } 1 }');
    is(scalar(() = $out =~ /\(p-foreach-raw /g), 3, 'an invocant, an expression, a known reader keep the read-only loop (#7620)');
}

# 10-11. #7621: an ALIASING list inside an anonymous sub -- foreach in both spellings,
#    map / grep, a call's substr argument -- writes the captured variable.
{
    my $code = <<'PERL';
sub w { $_[0] .= "w"; 1 }
sub c1 { my $o = "a"; my $f = sub { for ($o) { $_ .= "x" } 1 }; $f->(); $o }
sub c2 { my $o = " a "; my $f = sub { s/^\s+//, s/\s+$// for $o; 1 }; $f->(); "[$o]" }
sub c3 { my $o = "a"; my $f = sub { my @a = map { $_ .= "x" } $o; 1 }; $f->(); $o }
sub c4 { my $o = "a"; my $f = sub { my $c = shift; my @a = map({ $_ .= "x" } $o) if $c; 1 }; $f->(1); $o }
sub c5 { my $o = "abc"; my $f = sub { w(substr($o, 1, 1)); 1 }; $f->(); $o }
sub c6 { my $o = "abc"; my $c = \&w; my $f = sub { $c->(substr($o, 0, 1)); 1 }; $f->(); $o }
sub c7 { my ($o, $p) = ("a", "b"); my $f = sub { my $g = sub { $_ .= "x" for ($o, $p) }; $g->() }; $f->(); "$o $p" }
sub c8 { my ($o, $p) = ("a", "b"); my $f = sub { w($_[0] ? $o : $p) }; $f->(1); $f->(0); "$o $p" }
sub c9 { my $o = "a"; my $f = sub { my $x = $_[0] ? join("", map { $_ .= "x" } $o) : 1; $x }; $f->(1); $o }
sub d1 { my $o = "abc"; my $f = sub { substr($o, 0, 1, "") }; $f->() . $o }                 # #7811
sub d2 { my $o = 1; my $f = sub { my $p = \($o); $$p = 8 }; $f->(); $o }                     # #7811
sub d3 { my $o = "abc"; my $f = sub { substr $o, 0, 1, "Z" if $_[0]; 1 }; $f->(1); $o }
sub d4 { my $n = 0; my $c = '$n++'; my $s = "qq"; $s =~ s/q/$c/gee; "$s$n" }    # s///ee is a string eval
print join("|", c1(), c2(), c3(), c4(), c5(), c6(), c7(), c8(), c9(), d1(), d2(), d3(), d4()), "\n";
PERL
    is(run_cl($code), run_perl($code), 'an aliasing list in an anonymous sub writes the captured variable (#7621)');
    # A range, a comparison and a printed substr are no aliasing list: $n stays raw.
    my $out = cl_of('sub h { my $n = 3; my $f = sub { my $s = 0; for my $i (0 .. $n) { $s += $i } $s += $n if $n > 1; print substr($n, 0, 1); $s }; $f->() }');
    like($out, qr/\(\$n :scalar 3 :captured t\)/, 'a captured range bound stays a raw slot (#7621)');
}

done_testing();
