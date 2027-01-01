#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# raw-slot-arg-01.t - a REFERENCE argument bound into a p-raw-params slot
# (task #3081).  A raw slot holds a raw value or a CONTAINER box; a ref value
# whose referent is a box (`\$x`, `\\[1]`, `$$v` of a ref-to-ref) is bound in a
# fresh container by %p-param-copy, else `$$v` read one level too deep:
# `d3(\\\\[2])` printed \\'2' where perl prints \\\\A.  Every row is perl's
# own output (run here), and the same programs under PCL_OPT=-raw-slot (the
# general @_ binding) must agree too.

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

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_cl {
    my ($pl_file) = @_;
    my $cl_code = PCLCore::transpile("$pl2cl $pl_file");
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# One program, three answers: perl, PCL, PCL with the raw-slot lever off.
sub both_ways {
    my ($name, $code) = @_;
    my $pl_file = write_pl($code);
    my $want = `$^X $pl_file 2>&1`;
    is(run_cl($pl_file), $want, "$name (perl: " . ($want =~ s/\n/\\n/gr) . ")");
    local $ENV{PCL_OPT} = '-raw-slot';
    is(run_cl($pl_file), $want, "$name, PCL_OPT=-raw-slot");
}

both_ways("#3081 recursion on \$\$v: both depths, tail and non-tail, element and other-callee", <<'PL');
sub d3 { my ($v) = @_; return "'$v'" if !ref $v; return 'A' if ref $v eq 'ARRAY'; return '\\' . d3($$v) }
print d3(\\[1]), "\n"; print d3(\\\\[2]), "\n"; print d3(\\\\\\[3]), "\n";
sub e3 { my ($v) = @_; return "'$v'" if !ref $v; return 'A' if ref $v eq 'ARRAY'; my $s = '\\' . e3($$v); return $s }
print e3(\\\\[2]), "\n";
sub g { my ($v) = @_; ref $v ? 'R' . g($$v) : "'$v'" } print g(\\\\5), "\n";
my @a = (\\\\[7]); print d3($a[0]), "\n";
sub h { my ($v) = @_; return ref $v ? 'H' : "'$v'" } sub k { my ($v) = @_; return '\\' . h($$v) } print k(\\[1]), "\n";
sub m4 { my ($v) = @_; return "'$v'" if !ref $v; return 'A' if ref $v eq 'ARRAY'; return '\\' . m4(${$v}) }
print m4(\\\\[2]), "\n";
sub c1 { my ($v) = @_; $v = 9; return $v } my $x = 3; my $rx = \$x; c1($$rx); print "x=$x\n";
my @n = (4); sub el { my ($v) = @_; $v + 1 } print el($n[0]), " $n[0]\n";
PL

both_ways("#3081 a literal ref-to-ref argument: ref(\$v) and ref(\$\$v) at every level", <<'PL');
sub t { my ($v) = @_; print ref($v), " ", ref($$v), "\n"; }
my $x = 5; t(\$x); t(\\$x); my $r = \\$x; t($r); t($$r); t(\\[1]);
sub u { my ($v) = @_; print ref($v), "|"; ref $v eq "REF" ? u($$v) : print "\n" }
u(\\\\$x); my $q=\\\\$x; u($q);
sub w { my ($v) = @_; print ref($v), "|"; if (ref $v eq "REF") { my $z = $$v; w($z) } else { print "\n" } }
w(\\\\$x);
PL

both_ways("#3081 a scalar-ref parameter still aliases its referent and keeps its identity", <<'PL');
use Scalar::Util qw(refaddr reftype blessed);
my $x = 5; my $rx = \$x;
sub w1 { my ($r) = @_; $$r = 7; return } w1(\$x); print "x=$x\n";
sub same { my ($r) = @_; return ($r == $rx ? "eq" : "ne") . " " . (refaddr($r) == refaddr($rx) ? "addr" : "noaddr") }
print same(\$x), "\n";
sub st { my ($r) = @_; return "$r" =~ /^SCALAR\(0x/ ? "str-ok" : "str-bad" } print st(\$x), "\n";
my $o = bless \(my $s = 3), 'Obj';
sub bl { my ($r) = @_; return ref($r) . " " . $$r . " " . (blessed($r) // 'u') }
print bl($o), " ", bl(bless \(my $t = 4), 'P'), "\n";
sub rt { my ($r) = @_; reftype($r) } print rt(\$x), " ", rt(\\$x), " ", rt(\[1]), " ", rt(\sub {1}), "\n";
sub inc { my ($r) = @_; $$r++ } inc(\$x); print "x=$x\n";
sub keep { my ($r) = @_; return $r } my $k = keep(\$x); $$k = 11; print "x=$x\n";
sub two { my ($a, $b) = @_; $$a . $$$b } print two(\"p", \\"q"), "\n";
sub cpy { my ($r) = @_; my $c = $r; $$c = 99 } cpy(\$x); print "x=$x\n";
my @l = (1,2); sub ar { my ($r) = @_; push @$r, 3; scalar @$r } print ar(\@l), " @l\n";
sub gl { my ($r) = @_; ref $r } print gl(\*STDOUT), "\n";
PL

# #3390 (s520a): the ELEMENT side of the same rule -- a hash value holding a
# reference to a reference is a container, so `${ $h{k} }` into an assignment
# reads one level, not two (it assigned the array's COUNT).  Array elements
# were already right; the hash read twin now keeps the box as they do.
both_ways("#3390 \${ \$h{k} } / \${ \$hr->{k} } of a ref-to-ref into an assignment", <<'PL');
my $r = [1]; my $x = \$r; my %h = (ref => $x); my $hr = \%h; my @a = ($x);
my $w = ${ $h{ref} }; my $w2 = ${ $hr->{ref} }; my $z = ${ $a[0] };
my %h2; $h2{ref} = $x; my $w3 = ${ $h2{ref} };
my %h4 = (rr => \$x); my $q = ${ ${ $h4{rr} } };
sub f { my $e = ${ $_[0]{ref} }; ref $e }
print join(" ", ref($w), ref($w2), ref($z), ref($w3), ref($q), f(\%h), ref(${ $hr->{ref} })), "\n";
${ $h{ref} } = [2]; print ref($r), " ", $r->[0], "\n";
my $n = 5; my %h6 = (n => \$n); my $nv = ${ $h6{n} }; ${ $h6{n} } = 6; print "$nv $n ", ref($h6{n}), "\n";
PL

# #7820: a body that looks at @_ after its prologue in a spelling other than
# `@_' / `$_[N]' keeps the binding: `$#_', a trailing `&name', `@{_}', `*_', an
# interpolation, `s///ee'.  A sub inside the body has its own @_.
{
    my $code = <<'PL';
sub cnt { scalar @_ } sub show { "[@_]" } my $code = \&show;
sub a1 { my ($x) = @_; return "usage" if $#_ < 2; "ok:$#_" }
sub a2 { my $x = shift; "last=$#_" }
sub a3 { my ($x) = @_; &show }
sub a4 { my $x = shift; return &show }
sub a5 { my ($x) = @_; my @r = (&show, 7); "@r" }
sub a6 { my ($x) = @_; &$code }
sub a7 { my ($x) = @_; $x ? &show : 0 }
sub a8 { my ($x) = @_; my %h = (k => &{$code}); $h{k} }
sub a9 { my $x = shift; my $n = $#{_} + 1; my $r = \@{_}; "$n+" . @$r . "+" . @{ *_{ARRAY} } }
sub b1 { my ($x) = @_; my $r = "s:@{[ &show ]}:@{[ shift ]}"; $r }
sub b2 { my ($x) = @_; my $s = "q"; my $t = '$#_'; $s =~ s/q/$t/ee; $s }
sub b3 { my ($x) = @_; "a2b" =~ /^a$_[1]b/ ? "m" : "n" }
sub b4 { my ($x) = @_; my $f = sub { my $y = shift; "$y$#_@_$x" }; $f->(7, 8) }
sub w { $_[0] = "W"; 0 } sub b5 { defined(&w || 0) ? 1 : 0 } sub b6 { my $v = "v"; b5($v); $v }   # it CALLS w
print join(" ", a1(1,2,3), a2(1,2,3), a3(1,2), a4(1,2), a5(1,2), a6(1,2), a7(1,2), a8(1,2), a9(1,2,3),
  b1(1,2), b2(1,2), b3(1,2), b4(1,2), b6()), "\n";
PL
    both_ways('#7820 $#_, a trailing &name and the other spellings of @_ after the prologue', $code);
    # The other direction: a nested sub's @_, `shift @$x', `\&name' and `defined &name'
    # are no look at this one, so the raw parameters stay.
    my $cl = PCLCore::transpile("$pl2cl " . write_pl('sub t { 1 } sub h { my ($x) = @_; my $f = sub { &t; shift; $#_ }; '
      . 'my $y = shift @$x; my $c = \&t; $f->($y, $c) if defined &t; 1 }'));
    like($cl, qr/\(p-sub pl-h\s+\([^)]*\)\s+\(:returns [^\n]*\n\s*\(p-raw-params \(\(\$x :scalar :deref t\)\)/,
         '#7820 a nested sub, shift @$x, \&name keep the raw parameters');
}

# #7810 #7303 #7812, the write-form table: every way perl WRITES a variable x a
# `my', a `my' a closure captured, and `$_[0]' seen from the caller (a
# variable of its own, and an element through a reference: only the callee's fact
# decides whether that one is passed as a place).  A way the
# compiler does not take for a write leaves the place a raw value and loses the
# store.  NAME | INIT | CODE, V = the place; the r_ rows only read it.
{
    my $code = <<'PL';
no strict; no warnings; use feature 'bitwise';
our ($c1, $rfh) = (1); our $cb = sub { $_[0] .= 'w'; 1 }; our $ct = sub { s/a/T/; 1 };
sub tt { s/a/T/; 1 } sub mtt { s/a/T/; 1 } our $gv; sub gvw { $gv = 'G' }
our $srt = sub { $_ = 'T'; $a <=> $b }; sub srtn { $_ = 'T'; $a <=> $b } sub croak { $_ = 'T'; 1 } sub confess { $_[0] = 'C'; 1 } our %hcb = (k => $cb, h => { k => $cb });
sub w { $_[0] .= 'w'; 1 } sub w2 { $_[1] .= 'w'; 1 } sub mw { $_[1] .= 'w'; 1 }
sub show { my ($v) = @_; my $r = ref($v); $r ? $r : defined $v ? "<$v>" : 'undef' }
sub cell {
  my ($n, @c) = @_; my @o;
  for my $c (@c) {
    close $rfh if $rfh; my $d = "hello"; open($rfh, '<', \$d);
    my $v = eval { $c->() }; my $e = $@; $e =~ s/ at .*//s;
    $v = "DIED $e" if !defined $v;
    if ($n eq 'gpos') { $v = 'x' }
    push @o, $v;
  }
  my $s = join('  ', @o); $s =~ s/\n/~/g; print "$n: $s\n";
}
PL
    my (@decl, @run);
    for (split /\n/, <<'FORMS') {
incgt    | 5     | my $t = ++V > 2 ? 1 : 0
incpow   | 5     | my $t = 1 / ++V ** 2
deceq    | 5     | --V == 0
incdot   | 5     | my $t = 'n' . ++V . 'z'
set      | 'a'   | V = 'n'
add      | 5     | V += 2
sub      | 5     | V -= 2
mul      | 5     | V *= 2
div      | 6     | V /= 2
mod      | 5     | V %= 3
pow      | 5     | V **= 2
rep      | 'ab'  | V x= 2
cat      | 'a'   | V .= 'x'
oror     | 0     | V ||= 7
andand   | 1     | V &&= 7
dor      | undef | V //= 7
shl      | 5     | V <<= 1
shr      | 5     | V >>= 1
band     | 7     | V &= 3
bor      | 4     | V |= 3
bxor     | 7     | V ^= 3
sband    | 'ab'  | V &.= '  '
sbor     | 'AB'  | V |.= '  '
sbxor    | 'ab'  | V ^.= '  '
l_one    | undef | (V) = 'paren'
l_split  | undef | (my $t, V) = split /,/, 'a,b'
l_undef  | undef | (undef, V) = (0, 'U')
l_first  | undef | (V, my $z) = (5, 6)
l_arr    | undef | my @k = (1, 2); (V, @k) = (9, 8)
l_nest   | undef | ((V)) = 7
l_swap   | 'p'   | my $o = 'q'; (V, $o) = ($o, V)
l_tern   | 1     | my $z = 1; ($c1 ? V : $z) = 5
tern     | 1     | my $z = 1; $c1 ? V : $z = 5
preinc   | 5     | ++V
postinc  | 5     | V++
postdec  | 5     | my $q = V--
s        | 'abc' | V =~ s/b/X/
s_paren  | 'abc' | (V) =~ s/b/X/
tr       | 'abc' | V =~ tr/a-c/A-C/
s_chain  | 'a'   | (V = 'tst') =~ tr/t/T/
rhs      | 'a'   | my $y = (V = 'rhs')
cond     | 'a'   | V = 'cond' if $c1
ref      | 'a'   | my $r = \V; $$r = 'R'
refp     | 'a'   | my $r = \(V); $$r = 'R'
refl     | 'a'   | my ($q, $r) = \(my $n, V); $$r = 'R'
refarr   | 'a'   | my $r = [\V]; ${ $r->[0] } = 'R'
refmap   | 'a'   | my ($r) = map { \$_ } V; $$r = 'R'
reftern  | 'a'   | my $r = \($c1 ? V : 0); $$r = 'R'
fe_blk   | 'a'   | for (V) { $_ .= 'x' }
fe_mod   | 'a'   | $_ .= 'x' for V
fe_modl  | 'a'   | $_ .= 'x' for 'q' x 0 ? 1 : V
fe_my    | 'a'   | for my $e (V) { $e = 'm' }
fe_list  | 'a'   | my $n = 1; for ($n, V) { $_ .= 'x' }
fe_s     | 'abc' | s/b/X/ for V
fe_tr    | 'abc' | for (V) { tr/a/A/ }
fe_chomp | "a\n" | chomp for V
fe_chblk | "a\n" | for (V) { chomp }
fe_chand | "a\n" | for (V) { chomp && 1 }
fe_chpar | "a\n" | for (V) { chomp() }
fe_nest  | 'a'   | for (V) { for my $e ($_) { $e = 'n' } }
fe_call  | 'a'   | for (V) { w($_) }
fe_rev   | 'a'   | $_ .= 'x' for reverse V
fe_grep  | 'a'   | $_ .= 'x' for grep { 1 } V
fe_sort  | 'a'   | $_ .= 'x' for sort V
fe_ref   | 'a'   | for (V) { my $r = \$_; $$r = 'R' }
map      | 'a'   | my @a = map { $_ .= 'x' } V
mape     | 'abc' | my @a = map(s/b/X/, V)
mapebare | 'abc' | my @a = map s/b/X/, V
mapp     | 'a'   | my @a = map({ $_ .= 'x' } V)
mapl     | 'a'   | my @a = map { $_ .= 'x' } (V)
grep     | 'a'   | my @a = grep { $_ = 'g' } V
chomp    | "a\n" | chomp V
chompp   | "a\n" | chomp(V)
chop     | 'ab'  | chop V
undef    | 'a'   | undef V
undefp   | 'a'   | undef(V)
read     | 'a'   | read($rfh, V, 2)
readb    | 'a'   | read $rfh, V, 2
ss_as    | 'abc' | substr(V, 0, 1) = 'Z'
ss_4     | 'abc' | substr(V, 0, 1, 'Z')
ss_4b    | 'abc' | substr V, 0, 1, 'Z'
ss_s     | 'abc' | substr(V, 0, 1) =~ s/a/Q/
ss_ref   | 'abc' | my $r = \substr(V, 0, 1); $$r = 'R'
ss_for   | 'abc' | for (substr(V, 0, 1)) { $_ = 'Q' }
ss_call  | 'abc' | w(substr(V, 0, 1))
vec      | 'abc' | vec(V, 0, 8) = 66
open     | undef | open(V, '<', '/dev/null'); V = ref(\V) . (defined(fileno(V)) ? 'fh' : 'no')
openr    | undef | open(V, '<', '/dev/null')
pipe1    | undef | pipe(V, my $w)
pipe2    | undef | pipe(my $r, V)
enc      | "\xe9" | utf8::encode(V)
call     | 'a'   | w(V)
callb    | 'a'   | w V
calltern | 'a'   | w($c1 ? V : 0)
callor   | 'a'   | w(V || 0)
callplus | 'a'   | w(+V)
callpp   | 'a'   | w((V))
callscal | 'a'   | w(scalar(V))
call2    | 'a'   | my $o = {a => 1}; w2($o->{a}, V)
call2b   | 'a'   | my $o = {a => 1}; w2 $o->{a}, V
call2lc  | 'a'   | w2 lc 'A', V
callfat  | 'a'   | w2 a => V
callfatp | 'a'   | w2(a => V)
callcode | 'a'   | $cb->(V)
callamp  | 'a'   | &$cb(V)
callampb | 'a'   | &{$cb}(V)
callampn | 'a'   | &w(V)
callelem | 'a'   | $hcb{k}->(V)
callelm2 | 'a'   | $hcb{h}{k}(V)
callmeth | 'a'   | main->mw(V)
callret  | 'a'   | my $q = 1 + w(V)
vivset   | undef | V->{k} = 1
vivpush  | undef | push @{ V }, 7
vivkeys  | undef | my @k = keys %{ V }
vivfor   | undef | for my $e (@{ V }) { 1 }
vivdeep  | undef | my $q = V->[0]{a}
interp   | 'a'   | my $s = "@{[ V = 5 ]}"
interp2  | 'a'   | my $s = "${\ (V = 5) }"
interps  | 'a'   | my $s = "@{[ w(V) ]}"
s_e      | 'a'   | (my $s = 'q') =~ s/q/V = 5/e
evalstr  | 'a'   | eval q{V = 'E'}
s_ee     | 'a'   | my $c = q{V = 'EE'}; (my $s = 'q') =~ s/q/$c/ee
dobl     | 'a'   | my $q = do { V = 'D' }
retn     | 'a'   | return V = 'ret'
gmatch   | 'aab' | V =~ /a/g; V .= pos(V)
gpos     | 'aab' | V =~ /a/g
tp_mod   | 'a'   | $ct->() for V
tp_blk   | 'a'   | for (V) { $ct->() }
tp_amp   | 'a'   | &tt for V
tp_name  | 'a'   | for (V) { tt() }
tp_meth  | 'a'   | for (V) { main->mtt }
tp_map   | 'a'   | my @r = map { $ct->() } V
tp_mape  | 'a'   | my @r = map $ct->(), V
tp_grep  | 'a'   | my @r = grep { $ct->() } V
tp_acc   | 'a'   | my $acc; for (1, V) { $acc = $ct->() }
tp_sev   | 'a'   | for (V) { eval 's/a/T/' }
tp_ntrp  | 'a'   | for (V) { my $s = "@{[ tt() ]}" }
tp_glob  | 'a'   | our $gv; for $gv (V) { gvw() }
tp_read  | 'a'   | for (V) { 1 while <$rfh> }
tp_sort  | 'a'   | for (V) { my @s = sort $srt 2, 1 }
tp_sortn | 'a'   | for (V) { my @s = sort srtn 2, 1 }
tp_crk   | 'a'   | for (V) { croak('x') }
own_cnf  | 'a'   | confess(V)
r_lex    | 'a'   | for my $e (V) { $ct->() }
r_copy   | 'abc' | (my $t = V) =~ s/b/X/
r_r      | 'abc' | my $t = V =~ s/b/X/r
r_match  | 'abc' | my $t = V =~ /b/ ? 1 : 0
r_substr | 'abc' | my $t = substr(V, 0, 1)
r_open   | '/dev/null' | open(my $fh, '<', V)
r_aref   | 'abc' | my $t = [V]; $t->[0] = 5
r_for    | 'abc' | my $n = 0; for (V) { $n++ if $_ eq 'a' }
FORMS
        my ($n, $init, $form) = split /\s*\|\s+/, $_, 3;
        $_ =~ s/\s+\z// for $n, $init, $form;
        (my $my  = $form) =~ s/\bV\b/\$x/g;
        (my $arg = $form) =~ s/\bV\b/\$_[0]/g;
        push @decl, "sub P_$n { my \$x = $init; $my; show(\$x) }",
                    "sub c_$n { my \$x = $init; my \$f = sub { $my; 1 }; \$f->(); show(\$x) }",
                    "sub a_$n { $arg; 1 } sub A_$n { my \$y = $init; a_$n(\$y); show(\$y) }",
                    "sub E_$n { my \$y = [$init]; a_$n(\$y->[0]); show(\$y->[0]) }";
        push @run, "cell('$n', \\&P_$n, \\&c_$n, \\&A_$n, \\&E_$n);";
    }
    both_ways('#7810 the write-form table (my, captured my, $_[0] of a variable, of an element)', join "\n", $code, @decl, @run, '');
}

# #7876: a sub that walks its @_ with the global topic and calls code: the callee
# writes the caller's variable through $_.
both_ways('#7876 the topic over @_ is the caller\'s variable for the code the body calls', <<'PL');
use strict; use warnings;
sub app(&@)  { my $c = shift; for (@_) { $c->() } return }
sub app2(&@) { my $c = shift; $c->() for @_; return }
sub app3(&@) { my $c = shift; my @r = map { $c->() } @_; return scalar @r }
sub app4(&@) { my $c = shift; my @r = grep { $c->() } @_; return scalar @r }
sub trim     { s/^\s+// }
sub app5     { for (@_) { trim() } return }
sub app6     { for (@_) { main->can('trim')->() } return }
sub app7     { for (@_) { eval 's/^\s+//' } return }
sub app8     { &trim for @_; return }
sub cnt      { my $n = 0; for (@_) { $n += length } return $n }
sub t1 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app { s/^\s+// } $x, $a[1], $h{k}; print "app: [$x] [$a[1]] [$h{k}]\n" }
sub t2 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app2 { s/^\s+// } $x, $a[1], $h{k}; print "app2: [$x] [$a[1]] [$h{k}]\n" }
sub t3 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app3 { s/^\s+// } $x, $a[1], $h{k}; print "app3: [$x] [$a[1]] [$h{k}]\n" }
sub t4 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app4 { s/^\s+// } $x, $a[1], $h{k}; print "app4: [$x] [$a[1]] [$h{k}]\n" }
sub t5 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app5($x, $a[1], $h{k}); print "app5: [$x] [$a[1]] [$h{k}]\n" }
sub t6 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app6($x, $a[1], $h{k}); print "app6: [$x] [$a[1]] [$h{k}]\n" }
sub t7 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app7($x, $a[1], $h{k}); print "app7: [$x] [$a[1]] [$h{k}]\n" }
sub t8 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); app8($x, $a[1], $h{k}); print "app8: [$x] [$a[1]] [$h{k}]\n" }
sub t9 { my $x = '  a'; my @a = ('  b', '  c'); my %h = (k => '  d'); my $n = cnt($x, $a[1], $h{k}); print "cnt: [$x] [$a[1]] [$h{k}] $n\n" }
t1(); t2(); t3(); t4(); t5(); t6(); t7(); t8(); t9();
{
  use List::Util qw(first any reduce reductions);   # first and any alias $_, reduce leaves the caller's
  my ($x, $y) = ('  a', '  b'); my $r = first { s{^\s+}{}; 0 } $x; $r = any { s{^\s+}{}; 0 } $y; print "[$x][$y]\n";
  ($x, $y) = ('  a', '  b'); { local $_ = ' T'; $r = reduce { s{^\s+}{}; 1 } $x, $y; my @r = reductions { $_ .= 'x'; 1 } $x, $y; print "[$x][$y][$_]\n" }
}
PL

# #7878: the topic inside reduce's block is the caller's own.
both_ways('#7878 the block of reduce and reductions sees the caller\'s topic', <<'PL');
use strict; use warnings; use List::Util qw(reduce reductions);
for (5, 6) { my $r = reduce { $a + $b * $_ } 1, 2, 3; print "$r\n" }
for (5, 6) { my @r = reductions { $a + $b * $_ } 1, 2, 3; print "@r\n" }
PL

# #7303: a glob assignment with a COMPUTED name may replace the subs its literal
# end can name, all of the file when it has none.
{
    my $code = <<'PL';
no strict 'refs'; no warnings;
my $p = 'main'; my $n = 'two'; my $w = sub { $_[0] = 'W'; 1 };
sub one   { my ($v) = @_; $v }  sub two_hex { my ($v) = @_; $v }  sub three { my ($v) = @_; $v }
sub four  { my ($v) = @_; $v }  sub five    { my ($v) = @_; $v }  sub six   { my ($v) = @_; $v }
sub keep  { my ($v) = @_; $v }  sub hex_no  { my ($v) = @_; $v }
*{$p . '::one'} = $w; *{"${n}_hex"} = $w; *{"$p\::three"} = $w; *{"${p}::fo\x75r"} = $w; *{__PACKAGE__ . '::five'} = $w;
sub t { my $a = 'a'; my $b = 'a'; my $c = 'a'; my $d = 'a'; my $e = 'a'; my $f = 'a'; my $g = 'a'; my $h = 'a';
  one($a); two_hex($b); three($c); four($d); five($e); { local *{"${p}::six"} = $w; six($f) } keep($g); hex_no($h);
  print "$a $b $c $d $e $f $g $h\n" }
t();
PL
    both_ways('#7303 a computed glob name with a literal end replaces that sub', $code);
    my $cl = PCLCore::transpile("$pl2cl " . write_pl($code));
    my %w = map { $_ => $cl =~ /\(p-sub pl-\Q$_\E\s[^\n]*\n[^\n]*\n?[^\n]*:writes-args (t|nil)/ ? $1 : '?' }
              qw(one two_hex three four five six keep hex_no);
    is(join(' ', map { "$_=$w{$_}" } sort keys %w), 'five=t four=t hex_no=nil keep=nil one=t six=t three=t two_hex=t',
       '#7303 ... and only the subs such an end can name are said to write @_');
}

# #7810 #3720, the LOWERING of a written place that is an element: handed on by
# `||' `&&' `//' `+' a ternary, reverse, sort; bound in parentheses; walked by
# keys / values / each, which create the hash.
both_ways('#7810 #3720 an element handed on stays the element; keys %{ELEM} creates it', <<'PL');
no warnings;
package T1; print 'kv_elem: '; { my %h; my @k = keys %{ $h{a} }; my @v = values %{ $h{b} }; my @e = each %{ $h{c} }; print join(",", map { "$_=" . ref $h{$_} } sort keys %h), "\n"; }
package T2; print 'kv_deep: '; { my $r = {}; for my $k (keys %{ $r->{x}{y} }) { print "never" } print join(",", keys %$r), ref $r->{x}{y}, "\n"; }
package T3; print 'kv_count: '; { my %h; my $n = keys %{ $h{a} }; print "$n ", exists $h{a} ? 1 : 0, "\n"; if (keys %{ $h{q} }) { print "no" } print exists $h{q} ? 1 : 0, "\n"; print "no\n" if !%{ $h{r} || {} }; print exists $h{r} ? 1 : 0, "\n"; }
package T4; print 'kv_postfix: '; { my %h; my @k = keys $h{a}->%*; print exists $h{a} ? 1 : 0, "\n"; my $x; my @j = keys $x->%*; print ref $x, "\n"; }
package T5; print 'kv_or: '; { my %h; my @k = keys %{ $h{a} || {} }; print exists $h{a} ? 1 : 0, "\n"; my @l = keys %{ $h{b} || $h{c} || { z => 1 } }; print "@l ", join(",", keys %h), "\n"; }
package T6; print 'kv_set: '; { my %h = (a => { p => 1, q => 2 }); my @k = sort keys %{ $h{a} }; my $s = 0; $s += $_ for values %{ $h{a} }; print "@k $s\n"; $_++ for values %{ $h{a} }; print join(",", map { $h{a}{$_} } @k), "\n"; while (my ($k, $v) = each %{ $h{a} }) { $s += $v } print "$s\n"; }
package T7; print 'kv_bad: '; { my %h = (a => 'str', b => [1]); eval { my @k = keys %{ $h{a} }; 1 } or print $@; eval { my @k = keys %{ $h{b} }; 1 } or print $@; print "$h{a}\n"; }
package T8; print 'kv_rv: '; { my %h; my @l = eval { %{ $h{a} } }; print exists $h{a} ? 1 : 0, "\n"; my $n = eval { scalar %{ $h{b} } }; print exists $h{b} ? 1 : 0, "\n"; }
package T9; print 'kv_call: '; { my %h = (k => 1); my $in; sub f { $in = \@_; return { a => 1 } } my @k = keys %{ f($h{zz}) }; print "@k ", join(",", keys %h), "\n"; }
package T10; print 'kv_cond: '; { my %h; my @k = keys %{ 1 ? $h{a} : $h{b} }; print join(",", keys %h), "\n"; }
package T11; print 'kv_nostrict: '; { my %h = (a => 'NN'); our %NN = (z => 1); my @k = keys %{ $h{a} }; print "@k $h{a}\n"; }
package T12; print 'kv_obj: '; { package O; sub new { bless { d => { x => 1 } }, shift } sub ks { my $s = shift; sort keys %{ $s->{d} } } sub ke { my $s = shift; scalar keys %{ $s->{e} } } package T12; my $o = O->new; print $o->ks, $o->ke, join(",", sort keys %$o), "\n"; }
package T13; print 'kv_exists: '; { my %h; print exists $h{a}{b} ? 1 : 0, keys %h, "\n"; my %g; delete $g{a}{b}; print keys %g, "\n"; }
package T14; print 'or_ways: '; { sub w { $_[0] .= 'w' } my %h = (a => 'a', z => 0); my @y = ('a', 0); w($h{a} || 'd'); w($h{z} || $y[0]); w($h{a} && $y[1]); w($h{q} // $h{z}); print join(",", map { "$_=$h{$_}" } sort keys %h), " @y\n"; }
package T15; print 'or_read: '; { sub r { my ($x) = @_; $x // 'U' } my %h = (a => 1); print r($h{q} || 7), r($h{a} || 7), r($h{q} && 1), r($h{q}{z} || 3), join(",", sort keys %h), "\n"; }
package T16; print 'or_deref: '; { sub w { $_[0] .= 'w' } my $r = { a => 'a' }; my @l = (['b']); w($r->{a} || 0); w($l[0][0] || 0); print "$r->{a} $l[0][0]\n"; }
package T17; print 'or_meth: '; { package M; sub new { bless {}, shift } sub w { $_[1] .= 'w' } package T17; my %h = (a => 'a'); M->new->w($h{a} || 0); my $c = sub { $_[0] .= 'c' }; $c->($h{a} || 0); &$c($h{a} || 1); print "$h{a}\n"; }
package T18; print 'or_list: '; { sub n { scalar @_ } my %h = (a => 'a'); my @a = (1, 2, 3); print n($h{a} || @a), n($h{q} || @a), n(@a || 1), n($h{a} && @a), n($h{a}, $h{q} || 2), "\n"; }
package T19; print 'or_tern: '; { sub w { $_[0] .= 'w' } my %h = (a => 'a', b => 'b'); w(1 ? $h{a} || 0 : 1); w(($h{b} || 0)); w((($h{b})) || 0); print "$h{a} $h{b}\n"; }
package T20; print 'or_nest: '; { sub w { $_[0] .= 'w' } my %h = (a => 0, b => 0, c => 'c'); w($h{a} || $h{b} || $h{c}); print "$h{a} $h{b} $h{c}\n"; }
package T21; print 'plus_ways: '; { sub w { $_[0] .= 'w' } my %h = (a => 'a'); my $r = ['r']; w(+$h{a}); w(+$r->[0]); w(+($h{a})); my $x = 'x'; w(+$x); w(+(+$x)); print "$h{a} $r->[0] $x\n"; print +(3 + 4), "\n"; }
package T22; print 'plus_num: '; { sub r { $_[0] } print r(+5), r(+"3a"), r(-$_ // 0), r(+{ a => 1 }->{a}), "\n" for 4; }
package T23; print 'fe_ways: '; { my %h = (a => 'a', b => 'b'); $_ .= 'x' for reverse $h{a}, $h{b}; $_ .= 'y' for sort $h{a}, $h{b}; for my $e (1 ? $h{a} : 0) { $e .= 'z' } for (0 || $h{b}) { $_ .= 'q' } print "$h{a} $h{b}\n"; }
package T24; print 'fe_sortcmp: '; { my %h = (a => 3, b => 1); for (sort { $a <=> $b } $h{a}, $h{b}) { $_ *= 2; print } print " $h{a} $h{b}\n"; }
package T25; print 'fe_revarr: '; { my @a = (1, 2, 3); $_ *= 2 for reverse @a; print "@a\n"; my @r = reverse $a[0], $a[1]; $r[0] = 9; print "@a @r\n"; }
package T26; print 'bind_paren: '; { my %h = (a => 'abc'); my @y = ('abc'); my $r = { k => 'abc' }; ($h{a}) =~ s/b/X/; ($y[0]) =~ tr/a-c/A-C/; ($r->{k}) =~ s/b/Y/; (($h{a})) =~ s/a/Z/; print "$h{a} $y[0] $r->{k}\n"; my ($n) = ($h{a}) =~ /(.)/; print "$n\n"; ($h{q}) =~ /x/; print exists $h{q} ? 1 : 0, "\n"; }
package T27; print 'bind_paren_g: '; { my %h = (a => 'aab'); ($h{a}) =~ /a/g; print pos($h{a}), "\n"; my @m = ($h{a}) =~ /a/g; print scalar(@m), "\n"; (my $t = $h{a}) =~ s/b/c/; print "$t $h{a}\n"; my $c = () = ($h{a}) =~ /a/g; print "$c\n"; }
package T28; print 'preinc: '; { sub inc { ++$_[0] > 2 ? 1 : 0 } sub cat { "n" . ++$_[0] . "z" } my $r = [1]; inc($r->[0]); cat($r->[0]); my %h = (n => 1); inc($h{n}); my $x = 1; inc($x); my $f = sub { print ++$x + 1, "\n" }; $f->(); print "$r->[0] $h{n} $x\n"; }
PL

# #7741 #2575: A PARAMETER IS A COPY, a reference like any other value.  The raw
# path bound the caller's own box when it held a reference, so the store into the
# table's entry changed what the closure calls (recursion without end), and a
# callee saw the caller's variable change.  $_[N] keeps aliasing (the last lines).
both_ways('#7741 wrapping an entry of a dispatch table', <<'PL');
sub wrap  { my $orig = shift; return sub { "<" . $orig->(@_) . ">" } }
sub wrap2 { my ($orig, $t) = @_; return sub { "$t(" . $orig->(@_) . ")" } }
my %h = (a => sub { "a@_" }, b => sub { "b@_" }); my @t = (sub { "t@_" });
$h{a} = wrap($h{a}); $h{b} = wrap2($h{b}, 'w'); $t[0] = wrap($t[0]);
print $h{a}->(1), $h{b}->(2), $t[0]->(3), "\n";
$h{$_} = wrap($h{$_}) for sort keys %h; print $h{a}->(4), $h{b}->(5), "\n";
PL

both_ways('#7741 wrapping an object\'s callback, a variable, each value of a hash', <<'PL');
package O; sub new { my ($c, %o) = @_; bless {%o}, $c }
sub wrap { my ($self, $cb) = @_; return sub { $self->{n} . $cb->(@_) } }
sub add { my $self = shift; $self->{cb} = $self->wrap($self->{cb}); return $self }
package main;
sub wrap { my $f = shift; return sub { "<" . $f->(@_) . ">" } }
my $o = O->new(n => 'n', cb => sub { "cb@_" }); print $o->add->add->{cb}->(1), "\n";
my $f = sub { "f@_" }; $f = wrap($f) for 1 .. 3; print $f->(2), "\n";
my %h = map { my $k = $_; ($k => sub { "$k@_" }) } qw(x y); $_ = wrap($_) for values %h;
print map({ $h{$_}->(3) } sort keys %h), "\n";
PL

both_ways('#2575 the caller stores into its variable or element while the callee holds the parameter', <<'PL');
my $g = [1]; sub f1 { my ($o) = @_; $g = undef; ref $o } print f1($g), "\n";
my $k = bless {}, 'K'; sub f2 { my $o = shift; $k = 5; ref $o } print f2($k), "\n";
my %h = (a => sub { 1 }); sub f3 { my ($o) = @_; $h{a} = 7; ref $o } print f3($h{a}), "\n";
sub keep { my $x = shift; return sub { $x } } my @s; my $c;
for my $i (1 .. 3) { $c = [$i]; push @s, keep($c) } print map({ $_->()->[0] } @s), "\n";
sub set { my ($x) = @_; $x = 5; $x } $h{r} = [1]; print set($h{r}), ref $h{r}, "\n";
sub alias { $_[0] = 5 } alias($h{r}); my $v = [1]; alias($v); alias($h{new}); print "$h{r}$v$h{new}\n";
PL

both_ways('#2573 a SIGNATURE sub that writes $_[N]: the caller has the value, with the optimisations and without', <<'PL');
use feature 'signatures'; no warnings;
sub ali ($x) { $_[0] = "changed" if @_; $x } my $w = "orig"; print ali($w), " $w\n";
sub two ($x, $y = 5) { $_[1] .= "!"; "$x$y" } my ($p, $q) = (1, 2); print two($p, $q), " $p $q\n";
sub inc ($x) { $_[0]++ } my $n = 0; inc($n) for 1 .. 5; print "$n\n";
sub meth ($self, $x) { $_[1] = "m" } main->meth($w); print "$w\n"; my $f = sub ($x) { $_[0] = "anon" }; $f->($w); print "$w\n";
sub outer ($s) { my $t = $s; ali($t); $t } print outer("q"), "\n"; sub rest ($x, @r) { $_[2] = "s" } my ($a1, $b1, $c1) = (1, 2, 3); rest($a1, $b1, $c1); print "$a1$b1$c1\n";
PL
