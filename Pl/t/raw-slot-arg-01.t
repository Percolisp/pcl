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

plan tests => 11;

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
    like($cl, qr/\(p-sub pl-h\s+\([^)]*\)\s+\(:returns [^\n]*\n\s*\(p-raw-params \(\(\$x :scalar\)\)/,
         '#7820 a nested sub, shift @$x, \&name keep the raw parameters');
}
