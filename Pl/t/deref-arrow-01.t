#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A leading run of SCALAR-DEREF casts binds WITH the arrow's target (#1620):
# `$$r->who` is `${$r}->who`, never `${ $r->who }`.  perl's sigil deref is
# part of the TERM, so `->` cannot get between them.
#
# Two arrow arms already had this reading privately — #305 for `$$r->(…)` and
# #211 for `$$r->{k}` / `$$r->[0]` (their rows are in transpile-test-10.t) —
# and the METHOD arms and the POSTFIX-DEREF arms did not, so `$$r->who` was
# parsed as a scalar deref OF THE METHOD CALL and died "Can't call method who
# on unblessed reference", and `$$ar->$#*` answered -1.  `Pl::PExpr::
# _arrow_invocant` is now the one reading every arrow arm asks.
#
# Every row's expectation is real perl's, compared row for row (test_transpile
# runs the same snippet under perl and under PCL).  The third row is the
# must-NOT-change side: `\` is an OPERATOR, not a cast, so `\$x->m` is
# `\($x->m)`; without an arrow the OUTERMOST cast picks the access kind
# (`$$r{k}` stays one level); and bare `$$` is still the PID.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl   = "$project_root/pl2cl";
my $runtime = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 9;

sub run_perl {
    my ($code) = @_;
    (my $sh_code = $code) =~ s/'/'\\''/g;
    return `perl -e '$sh_code' 2>&1`;
}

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
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

sub test_transpile {
    my ($name, $code) = @_;
    my $perl_out = run_perl($code);
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL: $cl_out");
}

sub transpile {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return PCLCore::transpile(qq{$pl2cl $pl_file});
}

my $pkg = '
package H;
sub new  { my $c = shift; return bless { k => "Kv", n => 7 }, $c }
sub who  { return "H::who" }
sub arg  { my ($s, $a) = @_; return "H::arg($a)" }
sub self { my $s = shift; return $s }
package main;
';

# ── the METHOD arms: name, name+args, qualified name, $variable name,
#    $variable name + args, computed ${\ …} name, a chain past the cast, and
#    two and three cast levels. ───────────────────────────────────────────────
test_transpile('#1620: every method spelling derefs the cast run FIRST', $pkg . '
sub who { return "main::who_sub" }
my $h = H->new; my $r = \$h; my $rr = \$r; my $m = "arg";
print "a=", $$r->who, "\n";
print "b=", $$r->arg(3), "\n";
print "c=", $$$rr->who, "\n";
print "d=", ${$r}->who, "\n";
print "e=", $$r->$m(4), "\n";
print "f=", $$r->${\ "who"}(), "\n";
print "g=", $$r->H::who, "\n";
print "h=", $$r->self->who, "\n";
print "i=", ($$r->can("who") ? "yes" : "no"), "\n";
print "j=", length($$r->who) + 1, "\n";
print "k=", who(), "\n";
');

# ── the POSTFIX-DEREF arms (perl 5.20+): ->@*, ->$#*, ->%*, ->@[…] — the
#    `$#*` one answered -1 on the old reading, a SILENT wrong. ───────────────
test_transpile('#1620: the postfix-deref arms too (->@*, ->$#*, ->%*, ->@[…])', '
my @a = (10, 11); my $ar = \@a; my $arr = \$ar;
my %h = (k => "Kv"); my $hr = \%h; my $hrr = \$hr;
print "a=", scalar($$arr->@*), "\n";
print "b=", $$arr->$#*, "\n";
print "c=", join(",", $$arr->@[0,1]), "\n";
my %c = $$hrr->%*;
print "d=", $c{k}, "\n";
print "e=", $$arr->[1], "\n";
');

# ── the must-NOT-change side: EVERY conjunct here answers the same on the
#    pre-fix tree (measured), so a regression in the other direction fails
#    this row alone.  `\` is an operator (a LOWER-precedence one), so it
#    stays outside the run; with no arrow the OUTERMOST cast is the access
#    kind (`$$hr{k}` is one level, `@$$arr[0,1]` a slice of the inner ref);
#    bare `$$` is the PID; and a non-`$` cast is not a deref level to fold.
#    (The "a method name that is also a sub in scope is still a method"
#    conjunct is row 1's `a=`, where `sub who` shadows nothing.) ────────────
test_transpile('#1620 inverse: \\ stays outside, no-arrow keeps its level, $$ is the PID', $pkg . '
sub who { return "main::who_sub" }
my $h = H->new; my $r = \$h;
my %hh = (a=>1, b=>2, k=>"Kv"); my $hr = \%hh; my $hrr = \$hr;
my @aa = (7, 8, 9); my $ar = \@aa; my $arr = \$ar;
print "a=", ref(\$h->self), "\n";
print "b=", ref(\ $$r), "\n";
print "c=", $$hr{k}, "\n";
print "d=", $$ar[1], "\n";
print "e=", join(",", @$$arr[0,1]), "\n";
print "f=", join(",", @$$hrr{qw(a b)}), "\n";
print "g=", ($$ > 0 ? "pid" : "bad"), "\n";
print "h=", who(), "\n";
print "i=", scalar(@$ar), "\n";
print "j=", $#{$ar}, "\n";
');

# ── the cast run reaches the arrow arms through every enclosing context the
#    term walker uses (a map block, a string concat, a hash key, a list). ────
test_transpile('#1620: the reading holds in every enclosing context', $pkg . '
my $h = H->new; my $r = \$h;
my $chain = [ { k => H->new } ]; my $cr = \$chain;
print "a=", join(",", map { $$r->who } (1,2)), "\n";
print "b=", "x" . $$r->who, "\n";
my %z = ($$r->who => 1);
print "c=", join(",", keys %z), "\n";
print "d=", join("|", ($$r->who, 2)), "\n";
print "e=", $$cr->[0]{k}->who, "\n";
print "f=", $$cr->[0]->{k}->who, "\n";
print "g=", (1 ? $$r->who : "no"), "\n";
');

# ── and as EMITTED: the cast belongs to the invocant, not to the call. ──────
{
    my $cl = transpile('my $h = bless {}, "H"; my $r = \$h; print $$r->who;');
    like($cl, qr/\(p-method-call \(p-cast-\$ \$r\) "who"\)/,
         '#1620: the cast run is emitted INSIDE the invocant');
    unlike($cl, qr/\(p-cast-\$ \([^)]*p-method-call \$r /,
         '#1620: … and never wraps the method call');
}

# ── #4481 (s536g): a postfix `->` after a DYNAMIC-name method call with
# arguments -- `$o->$m(1)->new(7)` -- continues the chain as the static
# `$o->cls(1)->new(7)` does.  The term fold took `(1)->new(7)` for a term of
# its own (the `( args )` after `-> $m` is still a raw list / <tree_val>, not
# a <funcall>), and the statement was DROPPED -- PPI's own Lexer.pm:715 is
# this shape. ─────────────────────────────────────────────────────────────
test_transpile('#4481 -> after $o->$m(ARGS), $o->$cref(ARGS), $o->${\ EXPR}(ARGS), Class->$m(ARGS)', <<'PL');
package P; sub cls { "Q" } sub arr { [7, 8] } sub h { {k => "v"} } sub self { $_[0] } sub n { $_[1] * 10 }
package Q; sub new { bless {v => $_[1]}, $_[0] } sub x { "x" . $_[0]{v} }
package main;
my $o = bless {}, "P"; my $m = "cls"; my $n = "n";
my $s = $o->$m(1)->new(7); print "1 ", ref($s), " ", $s->{v}, "\n";
my $m2 = "self"; print "2 ", ref($o->$m2->$m2), "\n";
my $ma = "arr"; print "3 ", $o->$ma(1)->[0], "\n";
my $mh = "h"; print "4 ", $o->$mh(1)->{k}, "\n";
my $cref = sub { "Q" }; my $t = $o->$cref(1)->new(9); print "5 ", ref($t), " ", $t->{v}, "\n";
my $u = $o->${\ "cls"}(1)->new(3); print "6 ", ref($u), " ", $u->{v}, "\n";
my $w = P->$m(1)->new(4); print "7 ", ref($w), " ", $w->{v}, "\n";
sub show { join("|", @_) }
print "8 ", show($o->$m(1)->new(7)->{v}, 2), " ", $o->$m (1)->new(5)->x, "\n";
my @l = ($o->$m(1)->new(3)->x, 4); my @k = ($o->$m, (1)); print "9 @l | @k | ", $o->$n(2) + 3, "\n";
PL

# ── #6977 = #6997 (s553h): the method name is perly.y's `scalar` -- `$name`,
# `$$name`, `$$$name`, `${ EXPR }` -- and its `( args )` and the chain after it
# belong to the call.  `-> $$name` was "Handle single node of unknown type":
# the statement was DROPPED (Sub::Exporter's generators, HTML::Tiny). ─────
test_transpile('#6977 $o->$$name(ARGS): as an operand, in a chain, in a list, on a class', <<'PL');
package P; sub new { my $c=shift; bless {v=>[@_], h=>{a=>5}}, ref $c||$c } sub br { my $s=shift; "br(@_)" } sub self { $_[0] } sub l { my $s=shift; wantarray ? (3,@_,1) : "s" } sub u {undef} sub cnt { scalar @_ }
package main; my $o=P->new(9); my $no=\"nope"; my $n='br'; my $m=\$n; my $nn='new'; my $mn=\$nn; my $l='l'; my $ml=\$l; my $u='u'; my $mu=\$u; my @a=(\$l); my %h=(m=>\$n); my $i=0; our $g=\'br'; my $cl = sub { "cl(@_[1..$#_])" }; my $rcl=\$cl;
print "1 ", defined $o->$$mu ? 1:0, "\n"; print "2 ", defined $o->$$m(1) ? 1:0, "\n"; print "3 ", length $o->$$m(1), "\n"; print "4 ", ref $o->$$mn(1), "\n"; print "5 ", uc $o->$$m(1) . "x", "\n";
print "6 ", join(",", $o->$$ml(7,8)), "\n"; print "7 ", join(",", sort $o->$$ml(7,8)), "\n"; my @r = reverse $o->$$ml; print "8 @r\n"; print "9 ", $o->$$mn(1)->$$m(2), "\n"; print "10 ", $o->$$mn(4,5)->{v}[1], "\n"; print "11 ", $o->$$mn(4,5)->{h}{a}, "\n"; print "12 ", $o->$$mn->new(7)->{v}->[0], "\n";
my ($x,$y) = $o->$$ml(2); print "13 $x $y\n"; my $s=$o->$$ml(2); print "14 $s\n"; push @r, $o->$$ml; print "15 @r\n"; print "16 ", scalar($o->$$ml), "\n"; print "17 ", $o->$$m(1) eq 'br(1)' ? 'y':'n', "\n"; print "18 ", !$o->$$mu ? 'y':'n', "\n";
print "19 ", $o->$$rcl(4), "\n"; print "20 ", $o->${$h{m}}(1), $o->${$a[0]}(1), "\n"; print "21 ", $o->$$g(3), "\n"; print "22 $$m\n"; print "23 @{[ $o->$$m(5) ]}\n"; print "24 ", exists $o->$$mn(1)->{v} ? 1 : 0, "\n"; return 1 if $o->$$mu; print "25 ", (map { $o->$$m($_) } 1,2), "\n"; my $str = join '|', map $o->$$m($_), 1,2; print "26 $str\n";
print "27 ", $o->$$m (1), "\n"; print "28 ", $o -> $$m( 1 ) , "\n"; print "29 ", $o->self->$$mn(1)->self->$$m(2), "\n"; my @z=($o->$$m, $o->$$m(1), $o->$$m); print "30 @z\n"; print "31 ", $o->$$m x 2, "\n"; print "32 ", $o->$$m . $o->$n . $o->br, "\n"; $h{k} = $o->$$m(2) if $o->$$m; print "33 $h{k}\n"; for my $e ($o->$$ml(1)) { print "34 $e\n" } print "35 ", $o->cnt($o->$$ml), "\n"; print "36 ", eval { $o->$$no; 1 } ? "" : $@ =~ /Can't locate object method "nope" via package "P"/ ? "die":"$@", "\n"; my $c='P'; print "37 ", (ref $c->$$mn), (ref P->$$mn), (ref 'P'->$$mn), "\n"; print "38 ", $o->$$m(1)=~/(\d)/ ? $1 : '-', "\n"; print "39 ", $o->${\"P::br"}(1), $o->${\ sub { "anon" }}, "\n"; my @oo=($o); print "40 ", $oo[0]->$$m(1), $oo[$i]->$$m, "\n"; delete $o->$$mn(1)->{v}; print STDOUT $o->$$m(3), "\n"; print {*STDOUT} $o->$$m(4), "\n"; local $_ = $o->$$m; print "$_\n";
PL

# ── #7520 (s555s): before a CALL arrow a `*` cast is a level of the target too,
# as it is before a subscript (#3340): `*{"n"}->(3)` calls the glob's code.  It
# called the string and made a glob of the answer (`*main::z(3)`). ──────────
test_transpile('#7520 *{EXPR}->(ARGS) and *$g->(ARGS) call the glob', <<'PL');
sub z { "z(@_)" } sub zz { "zz(@_)" } sub rh { return { a => [5, 6], c => \&z, s => "@_" } } sub w { $_[0] .= "w" }
our @z = (7, 8); our %z = (k => "vk"); my $g = \*z; my $n = "z"; my $gg = \$g;
print "1 ", *{"main::z"}->(3), " ", *$g->(4), " ", *{$g}->(5), " ", *$$gg->(6), "\n";
print "2 ", *{"main::$n"}->("a", "b"), " ", *z->(3), " ", &{*z}(3), "\n";
print "3 ", *$g->{k}, " ", *{"z"}->[0], " ", ref(\*{"z"}->(9)), "\n";
print "4 ", *{"rh"}->(1)->{a}[1], *{"rh"}->(1){s}, " ", *{"rh"}->(2)->{c}->("deep"), "\n";
print "5 ", join(",", map { *{"main::$_"}->($_) } qw(z zz)), " ", *{"z"}->(1) . "tail", "\n";
my $v = "a"; *{"w"}->($v); print "6 $v @{[ *{'z'}->(1) ]}\n";
my $r = \&z; my $rr = \$r; print "7 ", $$rr->(1), ${$rr}->(2), &$r(3), $r->(4), "\n";
our $z = "sz"; print "8 @{[ *$g->@* ]} ", *$g->$*, " ", join(",", *$g->@[0, 1], *{"z"}->%*), "\n";
PL
