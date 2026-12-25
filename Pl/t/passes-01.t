#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# passes-01.t — the optimization registry (Pl::Passes, PCL_OPT; task #383,
# docs/plan-one-compiler-s411.md Phase R).  Three properties, each of which
# would break QUIETLY:
#
#   1. every Kind-A name actually gates its emission — `-name` removes the
#      fast shape and the general form appears (a gate that reads a name
#      nobody wired is "always on", which is what the registry exists to
#      make impossible);
#   2. the flag is not a correctness switch — the SAME program prints the
#      same thing under every setting (one SBCL run per setting; the sweep
#      under PCL_OPT=none is the population-wide version of this row);
#   3. a typo dies naming the known list, and a Kind-B pass registers, runs
#      in order, and obeys the flag (in-process, no SBCL).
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
my $pl2cl = "$project_root/pl2cl";
my $runtime = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt = PCLCore::sbcl_prefix($runtime);
plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found" unless `which sbcl 2>/dev/null`;
plan tests => 42;

# One program that exercises the Kind-A transforms: a raw let slot with a
# counting loop (raw-slot + foreach-range), an append-only string
# (str-buffer), a B-regime numeric freeze (raw-numeric), and a read-only
# foreach over an ARRAY (foreach-raw, task #862 ARM A).
my $PROG = <<'PERL';
my $n = 0; for my $i (1..10) { $n += $i } print "$n\n";
my $s = ""; for my $j (1..3) { $s .= "x" } print "$s\n";
my $c = shift // 5; $c = $c * 2; print $c + 1, "\n";
my @a = (7, 8); my $t = 0; for my $x (@a) { $t += $x } print "$t\n";
PERL
my ($pfh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
print $pfh $PROG;
close $pfh;

sub transpile_with {
    my ($opt) = @_;
    local $ENV{PCL_OPT} = $opt if defined $opt;
    delete local $ENV{PCL_OPT} unless defined $opt;
    return PCLCore::transpile(qq{$pl2cl $pl_file});
}
sub run_with {
    my (%env) = @_;
    local @ENV{keys %env} = values %env;
    my $cl = PCLCore::transpile(qq{$pl2cl $pl_file});
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    # the runtime's source-load chatter (same strip as transpile-test-10.t)
    $output =~ s/^;.*\n//gm;
    $output =~ s/^caught .*\n//gm;
    $output =~ s/^compilation unit.*\n//gm;
    $output =~ s/^\s*Undefined.*\n//gm;
    $output =~ s/^-->.*\n//gm;
    $output =~ s/^==>.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# --- 1. each name gates its emission -----------------------------------
my $def = transpile_with(undef);
like($def, qr/\(p-let \(\(\$n :scalar 0\)\)/,          'default: raw let slot');
like($def, qr/p-foreach-range-raw/,           'default: counting loop, raw var');
like($def, qr/%pcl-str-append/,               'default: str-buffer append');
like($def, qr/%pcl-to-number-strict/,         'default: raw-numeric freeze');
like($def, qr/\(p-foreach-raw \(\$x \(vector \@a\)\)\s+:arrays\s+t\b/s,
                                              'default: read-only foreach-LIST takes the raw arm (and, since #1409, the single-array run)');

my $none = transpile_with('none');
like($none,   qr/\(p-let \(\(\$n :box \(make-p-box nil\)\)\)/, 'none: the slot is a box');
unlike($none, qr/p-foreach-range/,            'none: no counting loop');
like($none,   qr/\(p-foreach \(\$i \(p-\.\. 1 10\)\)/, 'none: general p-foreach over the range');
unlike($none, qr/%pcl-str-(?:append|buffer)/, 'none: no str-buffer');
unlike($none, qr/%pcl-to-number-strict/,      'none: no freeze');
unlike($none, qr/p-foreach-raw/,              'none: no raw foreach arm');
like($none,   qr/\(p-foreach \(\$x \@a\)/,    'none: the general aliasing p-foreach over the array');

my $no_slot = transpile_with('-raw-slot');
like($no_slot, qr/\(p-let \(\(\$n :box \(make-p-box nil\)\)\)/, '-raw-slot: boxed');
like($no_slot, qr/\(p-foreach-range \(\$i 1 10\)/, '-raw-slot: the counting loop keeps its BOXED variant');

my $no_num = transpile_with('-raw-numeric');
unlike($no_num, qr/%pcl-to-number-strict/,    '-raw-numeric: no freeze');
like($no_num,   qr/p-foreach-range-raw/,      '-raw-numeric: other transforms untouched');

my $alias = do { local $ENV{PCL_NO_RAW_VERDICT} = 1; transpile_with(undef) };
is($alias, $no_num, 'PCL_NO_RAW_VERDICT=1 is exactly -raw-numeric');

my $no_buf = transpile_with('-str-buffer');
unlike($no_buf, qr/%pcl-str-append/,          '-str-buffer: no buffer append');
like($no_buf,   qr/\(p-\.=-raw \$s "x"\)/,    '-str-buffer: the raw slot keeps a plain raw append');

my $no_range = transpile_with('-foreach-range');
like(PCLCore::strip_loc($no_range), qr/\(p-foreach \(\$i \(p-\.\. 1 10\)\) :my t \(p-incf-raw \$n \$i\)\)/,
     '-foreach-range: general loop over a materialized range, slot still raw');

my $no_fe = transpile_with('-foreach-raw');
like(PCLCore::strip_loc($no_fe),   qr/\(p-foreach \(\$x \@a\) :my t \(p-incf-raw \$t \$x\)\)/,
     '-foreach-raw: the aliasing loop is back, the accumulator slot still raw');
like($no_fe,   qr/p-foreach-range-raw/,       '-foreach-raw: other transforms untouched');

# Phase A names (folded from the deleted ExprToCL2): a call to a context-
# INSENSITIVE user sub gets no *wantarray* bind; `$h{k} = V` on a let-bound
# hash writes through CL setf.
{
    my ($afh, $a_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $afh <<'PERL';
sub ins { my ($x) = @_; return $x + 1 }
sub sens { return wantarray ? "L" : "S" }
my %h = (k => 1); my @a = (1, 2);
$h{k} = ins(2); $a[1] = 7; my $s = sens();
print "$h{k} $a[1] $s\n";
PERL
    close $afh;
    my $t = sub { my ($opt) = @_; local $ENV{PCL_OPT} = $opt if defined $opt; delete local $ENV{PCL_OPT} unless defined $opt; PCLCore::transpile(qq{$pl2cl $a_file}) };
    my $d = $t->(undef);
    like($d,   qr/\(setf \(p-gethash %h "k"\) \(p-insensitive-call nil \(pl-ins 2\)\)\)/, 'default: elem-setf + no bind around the insensitive call (a guard site, #6560)');
    like($d,   qr/\(p-scalar-ctx \(pl-sens\)\)/,   'default: a context-SENSITIVE sub keeps its bind');
    my $ni = $t->('-insensitive-call');
    like($ni,  qr/\(setf \(p-gethash %h "k"\) \(p-scalar-ctx \(pl-ins 2\)\)\)/, '-insensitive-call: the bind is back, setf stays');
    my $ne = $t->('-elem-setf');
    like($ne,  qr/\(p-setf \(p-gethash %h "k"\) \(p-insensitive-call nil \(pl-ins 2\)\)\)/, '-elem-setf: p-setf is back, no bind stays');
    like($ne,  qr/\(p-setf \(p-aref \@a 1\) 7\)/,           '-elem-setf: the array element too');
}

# #6560 (s551d): THE GUARD.  An insensitive site is (p-insensitive-call CTX
# CALL) (above); its no-bind arm runs while pcl:*p-insensitive-intact* holds,
# and the guard flips only when a name a p-sub install proved is left holding
# another body (ir-spec section 4).  Read at exit.  The INVERSE row is the
# lever's: a program that imports, defines, AUTOLOADs a fresh name and
# redefines a proven sub with another proven body replaces nothing a site
# relies on, so every site still runs without the bind.  Both rows fail on
# 143bb968 (no guard there: `guard=none`, and the mock saw V for S and L).
{
    my $guard_of = sub {
        my ($prog) = @_;
        my ($fh, $f) = tempfile(SUFFIX => '.pl', UNLINK => 1);
        print $fh $prog;
        close $fh;
        my $cl = PCLCore::transpile(qq{$pl2cl $f})
               . qq{\n(format t "~&guard=~A~%" (symbol-value (find-symbol "*P-INSENSITIVE-INTACT*" "PCL")))\n};
        my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
        print $cfh $cl;
        close $cfh;
        my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
        my ($g) = $out =~ /^guard=(\S+)$/m;
        return join('|', grep { /^OUT / } split /\n/, $out) . ' guard=' . ($g // 'none');
    };
    is($guard_of->(<<'PERL'), 'OUT 7 4|OUT 3 3 guard=t',
use List::Util qw(max);
sub ins { my ($x) = @_; return $x + 1 }
package A; our $AUTOLOAD;
sub AUTOLOAD { my $n = $AUTOLOAD; $n =~ s/.*:://; return if $n eq 'DESTROY';
  no strict 'refs'; *{$AUTOLOAD} = sub { 3 }; goto &$AUTOLOAD }
package main;
my $a = ins(max(2, 6)); my @b = ins(3); print "OUT $a @b\n";
eval 'no warnings "redefine"; sub ins { my ($x) = @_; return $x * 1 } 1' or die $@;
my $c = A::made(); my $d = ins(3); print "OUT $c $d\n";
PERL
       '#6560 inverse: no proven sub replaced (imports, AUTOLOAD, a proven redefinition) -- the guard stays intact');
    is($guard_of->(<<'PERL'), 'OUT 2 3|OUT S L guard=nil',
sub ins { my ($x) = @_; return $x + 1 }
sub use_ins { my $r = ins(1); my @r = ins(2); return "$r @r" }
print "OUT ", use_ins(), "\n";
{ no warnings 'redefine'; *ins = sub { defined wantarray ? wantarray ? "L" : "S" : "V" } }
print "OUT ", use_ins(), "\n";
PERL
       '#6560: a glob assignment over a proven sub flips the guard; the sites bind their context');
}

# #6641 (s552b): the raw-topic licence (#761) is REFUSED when the body CALLS
# code it cannot see -- a METHOD, whatever its name (`$o->next`, `->print`:
# words on the licence's allowlist), a computed one (`->$m`), a call inside an
# interpolation (`"@{[ $o->next ]}"`) -- or reads a line (`while (<$fh>)`
# assigns $_: #6660), or spells a call `&f` (one Symbol token: #7856, s555w; rows F).  The callee's `$_ = 'w'` must reach the loop's $_.  The
# INVERSE is the lever's: a call-free body (a subscript, a postfix deref, an
# interpolated hash key) keeps the raw binding.  Mechanism + behaviour fail on
# bb622291; the inverse passes on both.
{
    my $src_file = sub {
        my ($prog) = @_;
        my ($fh, $f) = tempfile(SUFFIX => '.pl', UNLINK => 1);
        print $fh $prog;
        close $fh;
        return $f;
    };
    my $calls = $src_file->(<<'PERL');
package Q; sub new { bless {}, shift } sub next { $_ = 'w'; "next:$_" } sub other { $_ = 'w'; "other:$_" }
package main; my $o = Q->new; my $m = 'other';
for (1 .. 1) { print "A ", $o->next, " topic=$_\n" }
for (1 .. 1) { print "B ", $o->$m(), " topic=$_\n" }
for (1 .. 1) { print "C @{[ $o->next ]} topic=$_\n" }
print "D ", $o->next, " topic=$_\n" for 1 .. 1;
my $data = "x\ny\n"; open my $fh, "<", \$data or die; my $n = 0;
for (1 .. 1) { while (<$fh>) { last if ++$n > 9 } print "E n=$n\n" }
sub f { $_ = "w"; 1 }
for (1 .. 1) { &f; print "F topic=$_\n" } for (1 .. 1) { &main::f(1); print "F topic=$_\n" } &f, print "F topic=$_\n" for 1 .. 1;
PERL
    my $cl = PCLCore::transpile(qq{$pl2cl $calls});
    unlike($cl, qr/p-foreach-range-raw/,
           '#6641 #7856: a body that calls a method (->next, ->$m, in an interpolation) or `&f` binds $_ boxed');
    my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cfh $cl;
    close $cfh;
    my $out = join '', grep { /^[A-F] / } `sbcl @sbcl_rt --load $cl_file 2>&1`;
    is($out, "A next:w topic=w\nB other:w topic=w\nC next:w topic=w\nD next:w topic=w\nE n=2\n" . "F topic=w\n" x 3,
       "#6641: the method's \$_ = 'w' reaches the loop's \$_ (perl 5.40.3)");
    my $free = $src_file->(<<'PERL');
my %h = (name => 1); my $ar = [1, 2]; my $s = 0;
for (1 .. 3) { $s += scalar($ar->@*) + $ar->[0] + $h{name} + $_ }
for (1 .. 2) { print "$h{name} $_ $ar->[1]\n" }
PERL
    my $fcl = PCLCore::transpile(qq{$pl2cl $free});
    my @raw = $fcl =~ /p-foreach-range-raw/g;
    is(scalar(@raw), 2, '#6641 inverse: a call-free body (subscript, postfix deref, interpolated key) keeps the raw binding');
}

# --- 2. not a correctness switch: same output under every setting --------
my $out_def  = run_with();
my $out_none = run_with(PCL_OPT => 'none');
is($out_def, "55\nxxx\n11\n15\n", 'default setting runs to the expected output');
is($out_none, $out_def, 'PCL_OPT=none runs to the SAME output (general forms are correct)');

# --- 2b. `outline-exits' (#6642): the switch removes the mechanism whole --
{
    my $evals = join '', map { "  eval { \$t += \$h->{v} * $_; die \"odd $_\\n\" if $_ % 7 == 3; 1 } or \$t .= length \$\@;\n" } 1 .. 20;
    my ($h, $f) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $h "use strict; sub many { my (\$h) = \@_; my \$t = 0;\n$evals  return \$t }\nprint many({ v => 2 }), \"\\n\";\n"
        . "my \$h = { v => 3 }; my \$t = 1;\n${evals}print \"\$t\\n\";\n";
    close $h;
    my %cl;
    for my $opt ('', 'none', '-outline-exits') {
        local $ENV{PCL_OPT} = $opt;
        $cl{$opt} = PCLCore::transpile(qq{$pl2cl $f});
    }
    is(scalar(() = $cl{''} =~ /outline-exits/g), 2, 'outline-exits: a sub and a run form of 20 evals each are marked');
    is(scalar(() = $cl{none} =~ /outline-exits/g), 2, 'outline-exits: PCL_OPT=none keeps it (without it a program can exhaust the heap)');
    unlike($cl{'-outline-exits'}, qr/outline-exits/, 'outline-exits: PCL_OPT=-outline-exits emits neither the fact nor the wrapper');
    my $perl = `$^X $f`;
    for my $opt ('', '-outline-exits') {
        my ($cfh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
        print $cfh $cl{$opt};
        close $cfh;
        is(`sbcl @sbcl_rt --load $cl_file 2>/dev/null`, $perl, "outline-exits: PCL_OPT='$opt' runs as perl");
    }
}

# --- 3. the registry itself: typo dies; Kind-B passes -------------------
{
    my (undef, $err, $rc) = PCLCore::transpile_raw(qq{PCL_OPT=bogus $pl2cl $pl_file});
    ok($rc != 0 && $err =~ /unknown optimization name\(s\) in PCL_OPT: bogus/
        && $err =~ /known: .*raw-numeric.*str-buffer/,
       'an unknown name in PCL_OPT dies naming the known list');
}
{
    # In-process: register two passes, check order and the flag, with the
    # environment set BEFORE the module loads (it is read once, at load).
    local $ENV{PCL_OPT} = '-second';
    require Pl::Passes;
    Pl::Passes::register_pass('first',  sub { my ($f) = @_; ref $f && $f->[0] eq 'p-print' ? ['p-say', @{$f}[1 .. $#$f]] : $f });
    Pl::Passes::register_pass('second', sub { my ($f) = @_; ref $f && $f->[0] eq 'p-say' ? ['p-shout', @{$f}[1 .. $#$f]] : $f });
    my $got = Pl::Passes::run(['p-print', '"x"']);
    is_deeply($got, ['p-say', '"x"'], 'Kind-B: the first pass ran; the second is switched off by PCL_OPT=-second');
    ok(Pl::Passes::enabled('first') && !Pl::Passes::enabled('second') && Pl::Passes::enabled('raw-slot'),
       'enabled() answers per name; an unmentioned name is on');
}
