#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# raw-slot-undef-01.t - a raw slot the body DEREFERENCES never holds a bare
# undef (#8871, s557e; docs/raw-slot-verdict-design-s557.md, ir-spec 3.2c).
# perl vivifies through the variable: an undefined parameter is bound to a fresh
# box (`:deref t' on its p-raw-params entry), an undef a callee writes back comes
# back as one.  Here too: the deref-site marker by operand position, the one pin
# of a condition's `my' (#8772), every operand a builtin writes (#5120, #8982).
# Every program is run by perl, by PCL and by PCL with every scalar boxed
# (PCL_OPT=-raw-slot), and all three must print the same.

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

sub write_pl {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return $pl_file;
}

sub run_lisp {
    my ($cl_code) = @_;
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# One program, three answers: perl, PCL, PCL with every scalar boxed.
sub both_ways {
    my ($name, $code) = @_;
    my $pl_file = write_pl($code);
    my $want = `$^X $pl_file 2>&1`;
    is(run_lisp(PCLCore::transpile("$pl2cl $pl_file")), $want, $name);
    local $ENV{PCL_OPT} = '-raw-slot';
    is(run_lisp(PCLCore::transpile("$pl2cl $pl_file")), $want, "$name, PCL_OPT=-raw-slot");
}

my $SH = <<'PL';
sub sh { my ($v) = @_; my $r = ref $v; !defined $v ? "u" : $r eq "HASH" ? "{" . join(",", map { "$_=" . sh($v->{$_}) } sort keys %$v) . "}"
  : $r eq "ARRAY" ? "[" . join(",", map { sh($_) } @$v) . "]" : $r || $v }
PL

# ---- the value the parameter holds afterwards ------------------------------

both_ways('#8871 a cast of an undefined parameter vivifies the parameter', $SH . <<'PL');
sub add { my ($l, $x) = @_; push @$l, $x; return $l }
my $l = add(undef, 1); print defined $l ? "@$l" : "undef", "\n";
my %by; $by{$_ % 2} = add($by{$_ % 2}, $_) for 1 .. 5; print sh(\%by), "\n";
sub acc { my ($n, $acc) = @_; push @$acc, $n; return $n ? acc($n - 1, $acc) : $acc } print sh(acc(3)), "\n";
sub a1 { my ($o) = @_; unshift @{$o}, 1, 2; sh($o) }
sub a2 { my ($o) = @_; for (@$o[0,1]) { $_ = 3 } sh($o) }
sub a3 { my $o = shift; my $z = shift; splice @$o, 0, 0, $z; sh($o) }
sub a4 { my ($o) = @_; my $f = sub { push @{$o}, 7 }; $f->(); $f->(); sh($o) }
sub a5 { my ($o) = @_; $#$o = 1; sh($o) }
sub a6 { my ($o) = @_; $$o{a}{b}++; $o->{c} .= "x"; sh($o) }
sub a7 { my ($o) = @_; my $r = \@$o; push @$r, 4; sh($o) }
sub a8 { my ($o) = @_; $$o = 5; ref($o) . $$o }
sub a9 { my ($o) = @_; push $o->@*, 1; $o->$#* = 2; sh($o) }
sub b1 { my ($o) = @_; push @{1 ? $o : []}, 1; push @{($o)}, 2; sh($o) }
sub b2 { my $o = shift; my $s = "@{$o->{l}}"; sh($o) }
print join(" ", $_->(), $_->(undef), $_->(my $u)), "\n" for \&a1, \&a2, \&a3, \&a4, \&a5, \&a6, \&a7, \&a8, \&a9, \&b1, \&b2;
PL

both_ways('#8872 a read through an undefined parameter vivifies it; exists / delete under strict', "use strict;\n" . $SH . <<'PL');
sub id { 1 }
sub a1 { my ($o) = @_; my $v = $o->{k}; sh($o) }
sub a2 { my ($o) = @_; my $v = $o->[2] ? 1 : 0; sh($o) }
sub a3 { my ($o) = @_; my @v = @{ $o->{k} || [] }; sh($o) }
sub a4 { my ($o) = @_; id($o->{k}); sh($o) }
sub a5 { my ($o) = @_; my $e = exists $o->{k} ? 1 : 0; $e . sh($o) }
sub a6 { my ($o) = @_; delete $o->{k}; sh($o) }
sub a7 { my ($o) = @_; delete $o->[0]; sh($o) }
sub a8 { my ($o) = @_; my $n = 0; for (values %$o) { $n++ } $n . sh($o) }
sub a9 { my ($o) = @_; my @k = keys %$o; @k . sh($o) }
sub b1 { my ($o) = @_; my $s = "<" . ($o->{k} // "none") . ">"; $s . sh($o) }
sub b2 { my ($o) = @_; my $s = $$o; 1 }
sub b3 { my ($o) = @_; my @x = @$o; 1 }
print join(" ", $_->(), $_->(undef), $_->(my $u)), "\n" for \&a1, \&a2, \&a3, \&a4, \&a5, \&a6, \&a7, \&a8, \&a9, \&b1;
print eval { $_->(); 1 } ? "lived" : $@ =~ /^(Can't use an undefined value as \w+ \w+)/ ? $1 : "other: $@", "\n" for \&b2, \&b3;
PL

both_ways('#8871 an undef a callee writes back is vivified as well', $SH . <<'PL');
package M; sub new { bless {}, shift } sub clear { $_[1] = undef } sub seven { $_[1] = 7 } package main;
my $o = M->new;
sub t1 { my $r = 1 + 1; $o->clear($r); push @$r, 1; sh($r) }
sub t2 { my ($r) = @_; $o->clear($r); $r->{k} = 1; sh($r) }
sub t3 { my $r = ''; $o->clear($r); my $x = $r->{k}; (defined $r ? 1 : 0) . sh($r) }
sub t4 { my ($r) = @_; my @l = @{ $r || [] }; $o->clear($r); (defined $r ? 1 : 0) . sh($r) }
sub t5 { my ($r) = @_; if (0) { push @$r, 1 } $o->seven($r); $r + 1 }
print join(" ", t1(), t2(), t2([1]), t3(), t4(), t4([1]), t5(), t5(3)), "\n";
PL

both_ways('#8871 a lexical that is undef on the path taken, and a foreach element, vivify', $SH . <<'PL');
our @A; sub u { my $z; return $z }
sub a1 { my $o; if ($_[0]) { $o = 1 } push @$o, 5; sh($o) }
sub a2 { my $o; $o = 7 if $_[0]; $o->{k} = 1; sh($o) }
sub a3 { my $o = 5; $o = undef; for ($o->{k}) { $_ = 3 } sh($o) }
sub a4 { my $o = 1; $o = u(); push @{$o->{l}}, 1; sh($o) }
sub a5 { my $o; if ($_[0]) { $o = 2; $o++ } $$o[1] = 2; sh($o) }
sub a6 { my $o = 2; $o = $A[7]; my $x = $o->{a}{b}; sh($o) }
sub a7 { my @l = (undef, 1, undef); pop @l; pop @l; for my $o (@l) { push @$o, 1 } sh(\@l) }
sub a8 { my @l; $#l = 1; for my $o (@l) { my $x = $o->{k} } sh(\@l) }
sub a9 { my (@l, @m); $#l = 0; @m = (undef, [5]); for my $o (@l, @m) { for (@$o) { $_++ } } sh([\@l, \@m]) }
sub b1 { my $r = [undef, undef]; for my $o (@$r) { $o->{k} = 1 } sh($r) }
sub b2 { my %l = (a => undef); for my $o (values %l) { push @{$o->{l}}, 1 } sh(\%l) }
sub b3 { my @l = (undef); my $n = 0; for my $o (@l) { if (0) { push @$o, 1 } $n++ if !defined $o } $n . sh(\@l) }
print join(" ", map { $_->(0) } \&a1, \&a2, \&a3, \&a4, \&a5, \&a6, \&a7, \&a8, \&a9, \&b1, \&b2, \&b3), "\n";
PL

# ---- a box holding undef is undef to everything that reads it ---------------

both_ways('#8871 the never-vivified parameter is undef to every reader', "open STDERR, q(>), q(/dev/null); use Scalar::Util (); use Data::Dumper;\n" . $SH . <<'PL');
$Data::Dumper::Indent = 0; $Data::Dumper::Terse = 1;
sub raw { my ($z) = @_; defined $z ? 1 : 0 } sub al { defined $_[0] ? 1 : 0 } sub ret { my ($z) = @_; push @$z, 1 if 0; return $z }
sub tail { my ($z) = @_; push @$z, 1 if 0; $z }
my $i = 0; my @out;
for my $e (split /\n/, <<'Q') {
defined $o ? 1 : 0
$o // 5
ref($o) . "|"
ref $o eq "HASH" ? 1 : 2
!$o . "|"
$o || 6
"<$o>"
$o . "a"
$o + 1
$o == 0 ? 1 : 0
$o eq "" ? 1 : 0
length($o) // "U"
join "-", $o, 1
sprintf "%s|%d", $o, $o
pack("A3", $o) . "|"
"x" =~ /^$o/ ? 1 : 0
raw($o) . al($o) . main->can("raw")->($o)
sh(ret($o)) . sh(tail($o))
defined(ret($o)) ? 1 : 0
my @x = ret($o); @x . sh(\@x)
my ($x, $y) = ($o, 1); push @$x, 2; sh($x) . sh($o)
my @x = ($o, $o); $x[0] = 5; sh(\@x)
my %x = (a => $o, $o => 2); sh(\%x)
my $x = { a => $o }; $x->{a}{b} = 1; sh($x) . sh($o)
my @x; push @x, $o; unshift @x, $o; splice @x, 1, 0, $o; $x[0] = 1; sh(\@x)
my @x = sort { $a cmp $b } "b", $o; sh(\@x)
my @x = grep { !defined } $o, 1; @x
my @x = map { $_ // "U" } $o, 1; "@x"
my $x = "a"; $x .= $o; $x
my $x = 3; $x += $o; $x
my $x = $o; $x++; $x . sh($o)
my $x; $x //= $o; sh($x)
my $x = sub { $o }; sh($x->())
my $x = ""; for my $q ($o, 1) { $x .= sh($q) } $x
my $x = 1 ? $o : 2; sh($x)
Scalar::Util::blessed($o) // "U"
Scalar::Util::reftype($o) // "U"
Scalar::Util::looks_like_number($o) ? 1 : 0
Dumper($o, [$o], {a => $o})
open(my $f, "<", $o) ? 1 : 0
my $s = ""; open my $f, ">", \$s; print $f $o, 1; print {$f} "$o|"; close $f; $s
eval { bless $o, "X"; 1 } ? 1 : "D"
eval { $o->foo; 1 } ? 1 : $@ =~ /undefined value/ ? "U" : $@
local $_ = $o; defined() ? 1 : 0
return $o
return ($o, 1)
return wantarray ? $o : 1
Q
  my $n = 'x' . ++$i;
  # the statement before the last `;' runs, the last expression is the value
  eval "sub $n { my (\$o) = \@_; if (0) { push \@\$o, 1 } $e }; 1" or die "$e: $@";
  my $u; my $f = \&$n;
  print "$i ", join("/", map { my @r = $_->(); join ",", map { sh($_) } @r } sub { &$f() }, sub { &$f(undef) }, sub { &$f($u) }, sub { scalar &$f(undef) }), " ", sh($u), "\n";
}
PL

# ---- the deref-site marker ---------------------------------------------------

both_ways('#8871 push @x, @$o reads $o, push @$o vivifies it: the operand by position', $SH . <<'PL');
our (@X, $W); sub D { my ($c, $o) = @_; eval { $c->($o); 1 } ? "ok" : $@ =~ /^Can't use an undefined value as (an ARRAY|a HASH) ref/ ? "dies" : $@ }
sub a1 { my ($o) = @_; push @X, @$o; sh($o) }
sub a2 { my ($o) = @_; unshift @X, 1, (@$o); sh($o) }
sub a3 { my ($o) = @_; splice @X, 0, 0, @$o; sh($o) }
sub a4 { my ($o) = @_; push @X, %$o; sh($o) }
sub a5 { my ($o) = @_; local $_ = @$o; sh($o) }
sub a6 { my ($o) = @_; local @X = @$o; sh($o) }
sub a7 { my ($o) = @_; $o->@*; sh($o) }
sub a8 { my ($o) = @_; my @c = @$o; sh($o) }
sub b1 { my ($o) = @_; push @$o, 1; sh($o) }
sub b2 { my ($o) = @_; push @{$X[0]{l}}, @$o; sh($o) }
sub b3 { my ($o) = @_; push @X, map { $_ } @$o; sh($o) }
sub b4 { my ($o) = @_; for (@$o) { } sh($o) }
sub b5 { my ($o) = @_; splice @$o, 0, 0, 1; sh($o) }
print join(" ", map { @X = (); $_->() } \&a1, \&a2, \&a3, \&a4, \&a5, \&a6, \&a7, \&a8, \&b1, \&b2, \&b3, \&b4, \&b5), "\n";
use strict;
sub s1 { my ($o) = @_; push @X, @$o } sub s2 { my ($o) = @_; unshift @X, 1, (@$o) } sub s3 { my ($o) = @_; splice @X, 0, 0, @$o }
sub s4 { my ($o) = @_; local $_ = @$o; 1 } sub s5 { my ($o) = @_; local @X = @$o; 1 } sub s6 { my ($o) = @_; $o->@*; 1 }
sub s7 { my ($o) = @_; push @$o, 1 } sub s8 { my ($o) = @_; for (@$o) { } } sub s9 { my ($o) = @_; push @X, map { $_ } @$o }
print join(" ", map { D($_) . D($_, []) } \&s1, \&s2, \&s3, \&s4, \&s5, \&s6, \&s7, \&s8, \&s9), "\n";
PL

both_ways('#8871 which operand of a builtin, a block, a subscript reads through $o', <<'PL');
open STDERR, ">", "/dev/null"; no warnings; our @X; sub id { scalar @_ } my ($n, @t) = (0);
for my $t (split /\n/, <<'Q') {
my $x = pack("C*", @$o)
my $x = unlink(@$o)
my $x = lc(@$o)
my $x = ref(@$o)
my $x = substr("abc", @$o)
my $x = $X[@$o]
my @x = @X[@$o]
my $x = do { @$o }
my @x = eval { @$o }; die $@ if $@
my @x = sub { @$o }->()
my @x = sub { return (1, @$o) }->()
my $x = (@$o)[0]
id(do { @$o })
id(@$o || 1)
id(1 && @$o)
id(1 ? (0 || @$o) : 2)
id($X[9] || @$o)
id($n < 99 && ($X[9] || @$o))
for ($X[9] // @$o) { }
my @x = map { $_ } ($n < 99 && @$o)
id(scalar(@$o))
id(1 + scalar(@$o))
push @X, scalar(@$o)
id((@$o) x 2)
my $x = \((@$o) x 2)
id(scalar((@$o) x 2))
my $x = defined((@$o) x 2)
my $x = defined($n < 99 ? @$o : 1)
my $x = sprintf("%d", scalar(@$o))
my $x = sprintf("%s", @$o)
my $x = substr($$o, 0, 1)
my $x = "a" =~ $$o
my $x = -e $$o
my @x = map { $_ } (1, @$o)
my $x = @{$o}[0]
for (1 && @$o) { }
for (scalar(@$o)) { }
Q
  $n++; push @t, $t;
  for my $s ('no', 'use') { eval "$s strict; sub $s$n { my (\$o) = \@_; $t; ref(\$o) || 'u' } 1" or die "$t: $@" }
}
for my $i (1 .. $n) {
  my @r = map { my $f = "$_$i"; my $v = eval { &$f(undef) }; $v // ($@ =~ /undefined value as/ ? 'D' : "other $@") } 'no', 'use';
  print "$t[$i - 1]: @r\n";
}
PL

both_ways('#8871 #7072 an argument below a list, `x`, a ternary or a slice: the callee writes undef, the body dereferences', <<'PL');
use strict; no warnings; sub sh { my ($v) = @_; ref $v eq 'HASH' ? '{' . join(',', map { "$_=" . sh($v->{$_}) } sort keys %$v) . '}' : ref $v eq 'ARRAY' ? '[' . join(',', map { sh($_) } @$v) . ']' : $v // 'u' }
my $c = sub { $_[0] = undef; 1 }; my $d = sub { scalar @_ };
sub a1 { my ($o) = @_; $c->(($o, 1)); $o->{k}{l} = 1; sh($o) }
sub a2 { my ($o) = @_; $c->(($o) x 2); push @{$o->{k}}, 1; sh($o) }
sub a3 { my ($o, $x) = @_; $c->($x ? $o : 1); push @$o, 1; sh($o) }
sub a4 { my ($o) = @_; $c->(($o, 1)[0]); $o->{k}{l} = 1; sh($o) }
sub a5 { my ($o) = @_; my $n = $d->(do { $o->{k} }); "$n " . sh($o) }
sub a6 { my ($o) = @_; my $n = eval { $d->(do { $$o }) } // 'D'; "$n " . sh($o) }
sub a7 { my ($o) = @_; my $n = $d->((@$o, 1)); "$n " . sh($o) }
sub a8 { my ($o) = @_; my $s = "abc"; $c->((substr($s, $#$o + 1, 1), 1)); "$s " . sh($o) }
print join("\n", a1({ z => 1 }), a2({ z => 1 }), a3([5], 1), a4({ z => 1 }), a5(), a6(), a7(), a8()), "\n";
PL

# ---- a boxed `my' of a head, and the operands a builtin writes --------------

both_ways('#8772 a `my` of a loop or if condition is changed in the body', <<'PL');
sub a { my $n = 0; while (my $j = 2 - $n) { $j++; $n++ } $n }
sub b { my $n = 0; until (my $j = ($n > 2)) { $j++; $n++ } $n }
sub c { my $n = 2; my $r = ''; while (my $k = $n * 2) { $k = $k - 1; $n--; $r .= "$k " } $r }
sub d { my $n = 2; my $r = ''; while (my $k = $n . "x") { last if $n < 1; $k .= "y"; $n--; $r .= "$k " } $r }
sub e { my $done = 0; my $r = ''; while (my $left = 10 - $done) { if ($left > 4) { $left = 4 } $done += $left; $r .= "$left," } $r }
sub f { my $done = 0; my $r = ''; while (my $left = 10 - $done) { my $n = $left; while ($left > 0) { $left -= 1; $done++ } $r .= "$n," } $r }
sub g { my $n = 3; my $r = ''; while (my $s = $n - 1) { my $f = sub { $s++ }; $f->(); $r .= $s; $n-- } $r }
sub h { my $n = 3; my $r = ''; if ((my $s = $n . "q") gt "1") { $s .= "y"; $r = $s } elsif ((my $q = 4 - $n) > 0) { $q++; $r = $q } $r }
sub i { my $n = 3; my $r = ''; for (; my $s = $n - 1; $n--) { $s++; $r .= $s; $s .= "k"; $r .= $s } $r }
sub j { my $i = 0; my $c = 0; until (my $i = ($i > 2)) { $i++; last if $c++ > 5 } "$i $c" }
for my $n ('a' .. 'j') { print "$n ", eval { &$n() } // "D $@", "\n" }
PL

both_ways('#5120 #8982 pipe, socketpair and select write every handle and mask', <<'PL');
use Socket;
{ my $r; my $w; pipe $r, $w or die "pipe"; print $w "x\n"; close $w; print scalar <$r>; }
sub p { my $a1; my $b1; socketpair($a1, $b1, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die; syswrite $b1, "sp\n"; sysread $a1, my $l, 3; $l } print p();
sub s4 { pipe(my $R, my $W); my $n = chr(1 << fileno $R) . ""; my $e = $n . ""; my $k = select($n, undef, $e, 0); $k . unpack('b*', $n) . unpack('b*', $e) } print s4(), "\n";
sub so { my $h; open $h, '<', $0 or die; my $l = <$h>; length($l) > 3 ? "open\n" : "no\n" } print so();
PL

# ---- the IR -------------------------------------------------------------------

{
    # Every spelling of a dereference, one sub each: the entry says so.
    my @spell = ('$o->{k}', '$o->[0]', '@$o', '%$o', '@{$o}', '%{$o}', '$$o{k}', '$$o[0]', '${$o}{k}', '$#$o', '$#{$o}', '$$o',
      '$o->@*', '$o->%*', '$o->$#*', '$o->$*', '$o->@[0,1]', '$o->@{qw(a b)}', '$o->%{a}', '$o->%[0]', '@$o[0,1]', '@$o{qw(a b)}', '%$o{a}', '%$o[0]',
      '($o)->[0]', '@{1 ? $o : []}', 'sub { push @$o, 1 }', 'sub { $o->{k} }', 'sub { $$o{k} }', 'sub { $o->@* }',
      '"@{$o}"', '"@$o"', '"$o->{k}"', '"$$o{k}"', '"$$o[0]"', '"$#$o"', '"$o->@*"', '/$o->{k}/', 'sub { "$o->[0]" }');
    my $src = "use feature qw(postderef postderef_qq);\n"
            . join('', map { "sub d$_ { my (\$o) = \@_; my \$v = $spell[$_]; 1 }\n" } 0 .. $#spell)
            . "sub n1 { my (\$o) = \@_; my \$v = \$o + 1; 1 }\nsub n2 { my (\$o) = \@_; \$o->() }\nsub n3 { my (\$o) = \@_; \$o->m(1) }\n"
            . "sub two { my (\$a1, \$o) = \@_; return \$o->{\$a1} }\n"
            . "sub back { my (\$o, \$p, \$q) = \@_; \$o->clear(\$p, \$q); push \@\$p, 1; \$q }\n";
    my $cl = PCLCore::transpile("$pl2cl " . write_pl($src));
    my %entry = $cl =~ /\(p-sub (?:\S+::)?pl-(\w+)\s.*?\(p-raw-params \(((?:\((?:[^()]|\([^()]*\))*\)\s*)*)\)/gs;
    my @bad = grep { ($entry{"d$_"} // 'no raw parameters') !~ /^\(\$o :scalar(?: :captured t)? :deref t\)\s*\z/ } 0 .. $#spell;
    is(join(' | ', map { "$spell[$_]: " . ($entry{"d$_"} // '-') } @bad), '',
       '#8871 a parameter dereferenced in any spelling carries :deref t, and stays raw');
    is(join(' ', map { $entry{$_} // '-' } qw(n1 n2 n3 two)),
       '($o :scalar) ($o :scalar) ($o :scalar) ($a1 :scalar) ($o :scalar :deref t)',
       '#8871 ... and one that is not (arithmetic, a code call, a method call) does not');
    like($cl, qr/\(p-copy-back \(\(--pcl-cb--0 \$p :deref t\) \(--pcl-cb--1 \$q\)\)/,
         '#8871 a copy-back says it of the variable it writes');

    my $lx = PCLCore::transpile("$pl2cl " . write_pl(<<'PL'));
sub a { my $o; if ($_[0]) { $o = 1 } push @$o, 5; $o } sub b { my $p; if ($_[0]) { $p = 1 } $p }
sub c { my ($l) = @_; for my $r (@$l) { print $r->{k} } for my $q (@$l) { print $q } }
PL
    like($lx, qr/\(\$o :scalar \(%p-viv-ready \(p-undef\)\)\).*?\(setf \$o \(%p-viv-ready 1\)\)/s,
         '#8871 a raw lexical that is dereferenced is never given a bare undef');
    like($lx, qr/\(\$p :scalar \(p-undef\)\).*?\(setf \$p 1\)/s, '... one that is not keeps its plain store');
    like($lx, qr/\(p-foreach-raw \(\$r [^\n]*\)\s+:deref\s+t\s+:my/, '#8871 a dereferenced loop variable stays raw and says :deref t');
    like($lx, qr/\(p-foreach-raw \(\$q [^\n]*\)\s+:my/, '... one that is not does not');
}

is(run_lisp(<<'LISP'), "t t t t T\n", '#8871 :deref binds undef as a box holding undef and everything else as it is');
(in-package :pcl)
(let ((%_args (list *p-undef* *p-undef* 5)))
  (p-raw-params (($a :scalar :deref t) ($b :scalar) ($c :scalar :deref t) ($d :scalar :deref t))
    (format t "~A ~A ~A ~A"
            (and (p-box-p $a) (eq (p-box-value $a) *p-undef*))
            (eq $b *p-undef*) (eql $c 5) (and (p-box-p $d) (not (eq $a $d))))))
(format t " ~A~%" (if (nth-value 1 (ignore-errors (macroexpand-1 '(p-copy-back ((--b $x :colour t)) body)))) "T" "F"))
LISP

done_testing();
