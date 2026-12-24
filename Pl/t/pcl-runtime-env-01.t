#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-runtime-env-01.t — $ENV{_PCL_RUNTIME_}, the one honest "am I running
# under PCL?" signal (USER ask s476, task #1529).
#
# There is no other: `$^V`/`$]` answer 5.30.0 on purpose, `$^X` DELIBERATELY
# points at real perl so a spawned subprocess runs perl, and `$^O` is the OS.
#
# THESE ARE NOT ORACLE-COMPARED ROWS.  Real perl prints undef for every one of
# them BY DESIGN — that is the whole point of the variable — so each row states
# its expectation explicitly.
#
# The load-bearing row is the CHILD one: the entry is SYNTHETIC, living at the
# %ENV read layer and NOT in the process environment, because `$^X` is real
# perl and a perl child that inherited it would believe it runs under PCL.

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

plan tests => 16;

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

# ── (1) it is TRUE, and its value is `pcl --version`'s version string ───────
# The version comes from the SAME source `pcl --version` reads: an installed
# tree's VERSION file, else `git describe` — so the row compares against that
# command rather than restating the rule.
my $want_version = do {
    my $v = `$project_root/pcl --version 2>/dev/null`;
    ($v // '') =~ /^pcl \(PCL\) (.+)$/m ? $1 : undef;
};

SKIP: {
    skip "pcl --version did not answer", 1 unless defined $want_version;
    test_cl('$ENV{_PCL_RUNTIME_} is `pcl --version`\'s version string',
        'print $ENV{_PCL_RUNTIME_}, "\n";', "$want_version\n");
}

test_cl('$ENV{_PCL_RUNTIME_} is TRUE',
    'print +($ENV{_PCL_RUNTIME_} ? "yes" : "no"), "\n";', "yes\n");

# ── (2) exists / keys / each / a %ENV copy all see it ───────────────────────
test_cl('exists, keys, each and a %ENV copy all see it',
    'my %e = %ENV; my $each = "";'
  . 'while (my ($k,$v) = each %ENV) { $each = "yes" if $k eq "_PCL_RUNTIME_" }'
  . 'print join(",", (exists $ENV{_PCL_RUNTIME_} ? "yes" : "no"),'
  . '  (scalar(grep { $_ eq "_PCL_RUNTIME_" } keys %ENV) ? "yes" : "no"),'
  . '  ($e{_PCL_RUNTIME_} ? "yes" : "no"), ($each || "no")), "\n";',
    "yes,yes,yes,yes\n");

# `values` walks the environment separately from `keys`, so the two lists must
# stay the same length and the synthetic value must sit at its key's index.
test_cl('keys and values stay aligned',
    'my @k = keys %ENV; my @v = values %ENV;'
  . 'my ($i) = grep { $k[$_] eq "_PCL_RUNTIME_" } 0..$#k;'
  . 'print join(",", (@k == @v ? "same" : "DIFFERENT"),'
  . '  ((defined $i && $v[$i] eq $ENV{_PCL_RUNTIME_}) ? "aligned" : "MISALIGNED")), "\n";',
    "same,aligned\n");

# ── (3) A REAL PERL CHILD DOES NOT SEE IT — the row the design exists for ───
test_cl('a real-perl child does NOT inherit it',
    'my $rc = system($^X, "-e", q{exit(exists $ENV{_PCL_RUNTIME_} ? 1 : 0)});'
  . 'print +($rc >> 8), "\n";', "0\n");

test_cl('…and it is absent from `env` output too',
    'my $out = `env`; print +(($out =~ /_PCL_RUNTIME_/) ? "leaked" : "clean"), "\n";',
    "clean\n");

# ── (4) A PCL CHILD SETS ITS OWN ───────────────────────────────────────────
{
    my ($cfh, $child) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $cfh qq{print(((\$ENV{_PCL_RUNTIME_} // "NONE") ne "NONE") ? "yes" : "no");\n};
    close $cfh;
    test_cl('a PCL child sets its OWN',
        qq{my \$out = `$project_root/runpcl $child 2>/dev/null`;\n}
      . qq{\$out =~ s/\\s+\\z//; print "\$out\\n";},
        "yes\n");
}

# ── (5) delete removes it for the process; assignment is an ordinary write ──
test_cl('delete removes it for the rest of the process',
    'delete $ENV{_PCL_RUNTIME_};'
  . 'print join(",", (defined $ENV{_PCL_RUNTIME_} ? "still" : "gone"),'
  . '  (exists $ENV{_PCL_RUNTIME_} ? "still" : "gone"),'
  . '  (scalar(grep { $_ eq "_PCL_RUNTIME_" } keys %ENV) ? "still" : "gone")), "\n";',
    "gone,gone,gone\n");

# An assignment goes through the ordinary %ENV write, so the value reads back
# AND — like every other %ENV write in perl — a child does inherit that one.
test_cl('assignment is an ordinary %ENV write, and a child inherits THAT',
    '$ENV{_PCL_RUNTIME_} = "custom";'
  . 'my $rc = system($^X, "-e", q{exit((($ENV{_PCL_RUNTIME_} // "") eq "custom") ? 1 : 0)});'
  . 'print join(",", $ENV{_PCL_RUNTIME_}, ($rc >> 8)), "\n";',
    "custom,1\n");

# ── scalar(%ENV) is the key COUNT (task #1392, s473h) ──────────────────────
# The MARKER *is* the hash for %ENV / %INC (task #736), and p-scalar had no arm
# for it, so the symbol fell to the catch-all and `scalar(%ENV)` printed
# HASH(0x1) where perl prints the count.  PRE-EXISTING; found while wiring
# #1529, and it is the same accessor family.

test_cl('scalar(%ENV) is the key count, and agrees with keys',
    'my $k = scalar(keys %ENV); my $s = scalar(%ENV);'
  . 'print +($k == $s ? "same" : "DIFFERENT($k/$s)"), "\n";',
    "same\n");

test_cl('scalar(%INC) is the key count too',
    'require Cwd; my $k = scalar(keys %INC); my $s = scalar(%INC);'
  . 'print +($k == $s && $k > 0 ? "same" : "DIFFERENT($k/$s)"), "\n";',
    "same\n");

test_cl('scalar(\\%ENV) is still the REFERENCE, not a count',
    'my $r = \%ENV; print ref(scalar($r)), "\n";', "HASH\n");

# ── PCL_GC_LOG=FILE (task #6520, s551c; docs/soak-test.md "The GC log") ───
# With the variable set the runtime appends one row per garbage collection
# (and a summary line at exit) and the program's own output is untouched;
# unset, NOTHING is installed (no after-GC hook, no state); a value that
# reads as a switch dies naming what the variable takes, exit status 2.
{
    my ($gfh, $glog) = tempfile(SUFFIX => '.tsv', UNLINK => 1);
    close $gfh;
    unlink $glog;
    my $out;
    {
        local $ENV{PCL_GC_LOG} = $glog;
        $out = run_cl('my @a; for my $i (1 .. 1000000) { push @a, "x$i"; @a = () if @a > 20000 } print "done\n";');
    }
    my $log = '';
    if (open my $g, '<', $glog) { local $/; $log = <$g>; close $g }
    ok($out eq "done\n"
       && $log =~ /^# pcl-gc-log pid=\d+ start_epoch=[\d.]+ /m
       && $log =~ /^t_s\tgcs\tpause_ms\tcpu_ms\tgen\tconsed_bytes\tdynamic_bytes$/m
       && $log =~ /^[\d.]+\t[1-9]\d*\t[\d.]+\t[\d.]+\t(?:\d|-)\t\d+\t\d+$/m
       && $log =~ /^# summary pid=\d+ seconds=[\d.]+ rows=[1-9]\d* gcs=[1-9]\d* pause_total_ms=[\d.]+ pause_max_ms=[\d.]+ pause_p99_ms=[\d.]+ cpu_total_ms=[\d.]+$/m,
       'PCL_GC_LOG=FILE: one row per collection and an exit summary; the output is untouched')
        or diag("output: $out\nlog:\n$log");
}
{
    local $ENV{PCL_GC_LOG};
    delete $ENV{PCL_GC_LOG};
    my $off = `sbcl @sbcl_rt --eval '(progn (format t "hooks=~S state=~S~%" sb-ext:*after-gc-hooks* pcl::**p-gc-log**) (finish-output))' 2>&1`;
    local $ENV{PCL_GC_LOG} = 'on';
    my $typo = `sbcl @sbcl_rt --eval '(princ "ran")' 2>&1`;
    my $rc = $? >> 8;
    ok($off =~ /^hooks=NIL state=NIL$/mi && $typo =~ /^PCL: PCL_GC_LOG=on: the value is the FILE /m
       && $typo !~ /ran/ && $rc == 2,
       'PCL_GC_LOG unset installs nothing; a switch-like value dies naming what it takes (exit 2)')
        or diag("unset: $off\ntypo (rc $rc): $typo");
}

# ── %ENV (and any %hash) in the operand of EVERY list operator (#6994, s553f) ──
# %ENV is a marker at run time; `{ %ENV }', push, splice, join, foreach, sprintf,
# scalar reverse, `map { %h }' and the truth of an emptied %ENV each tested for
# a real table only.  The rows are perl's answers.  INVERSE: base differs in 13
# of the 14 lines.
test_cl('#6994: %ENV spreads to its pairs for every list consumer',
    q{no warnings; $ENV{PCLA} = 'a1'; my %h = (K => 'v');
sub c { scalar grep { $_ eq 'PCLA' || $_ eq 'a1' } @_ }
print "1 $_->{PCLA}\n" for ({ %ENV }, { Z => 1, %ENV });
sub ret { return { %ENV } } my $r = \%ENV; print "2 ", ret()->{PCLA}, {%$r}->{PCLA}, (bless {%ENV}, 'O')->{PCLA}, "\n";
my (@p, @u); push @p, %ENV; unshift @u, %ENV; my @s = (1, 2, 3); splice @s, 1, 1, %ENV; print "3 ", c(@p), c(@u), c(@s), "\n";
my @t = (1, 2, 3); splice @t, 1, 1, %h; print "4 @t\n";
print "5 ", join('|', '', %ENV, '') =~ /\|PCLA\|a1\|/ ? 1 : 0, "\n";
my $n = 0; for (%ENV) { $n++ if $_ eq 'PCLA' || $_ eq 'a1' } print "6 $n\n";
print "7 ", c(map { %ENV } 1), scalar(my @m = map { %h } 1, 2), scalar(map { %h } 1), "\n";
print "8 ", sprintf('%s-%s', %h), " ", scalar(reverse %h), "\n";
print "9 ", scalar(my @q = \(%ENV)) == 2 * keys(%ENV) ? 1 : 0, "\n";
{ local %ENV = %{ { %ENV, M5 => 8 } }; print "10 ", `echo \$M5\$PCLA` }
print "11 ", scalar(grep { /strict/ } %{ { %INC, 'strict.pm' => 1 } }), "\n";
%ENV = (PATH => $ENV{PATH}); print "12 ", join(',', %ENV) eq "PATH,$ENV{PATH}" ? 1 : 0, "\n";
%ENV = (); print "13 ", (%ENV ? 't' : 'f'), scalar(keys %{ { %ENV } }), "\n";},
    "1 a1\n1 a1\n2 a1a1a1\n3 222\n4 1 K v 3\n5 1\n6 2\n7 242\n8 K-v vK\n9 1\n10 8a1\n11 1\n12 1\n13 f0\n");

# ── the WRITERS of %ENV / %INC / %SIG (#6995, s553i) ──
# A slice delete handed the marker to GETHASH (a raw Lisp type error), an
# element of %INC as an lvalue was a detached box, chomp / chop of an %ENV slice
# edited copies and `chomp(%h)` did nothing.  Every line asks a CHILD process.
# The rows are perl's answers.  INVERSE: on the base a73a4de95 lines 1-4 die
# and the program stops at line 7.
test_cl('#6995: every writer of %ENV reaches the environment, %INC and %SIG likewise',
    <<'PL', <<'OUT');
no warnings; sub ch { `/bin/sh -c 'echo "\${PA-n}\${PB-n}\${PC-n}"'` =~ s/\n//r }
sub t { my ($n, $c) = @_; @ENV{qw(PA PB)} = qw(a b); delete $ENV{PC}; my $r = eval { $c->() }; print "$n ", $@ ? "DIED " . ($@ =~ s/\s+/ /gr) : defined $r ? $r : 'undef', ' ', ch(), "\n" }
t(1, sub { join ',', map { $_ // 'u' } delete @ENV{qw(PA PC)} });
t(2, sub { join ',', delete %ENV{'PA'} });
t(3, sub { my $e = \%ENV; delete @$e{qw(PB)}; delete $e->@{'PA'} });
t(4, sub { my @o = delete local @ENV{qw(PA PB)}; "@o" . ch() });
t(5, sub { $ENV{PA} = "x\n"; my $n = chomp(@ENV{qw(PA PB)}); $n . chop(@ENV{'PB'}) });
t(6, sub { local @ENV{qw(PA PC)} = (1, 2); ch() });
$INC{PA} = "a\n"; $INC{PB} = 'b'; my $r = \$INC{PB}; $$r .= 'c'; chomp $INC{PA}; $INC{PC}++; s/^/q/ for @INC{qw(PA)}; sub al { $_[0] = 'al' } al($INC{PD}); al((\%INC)->{PF}); undef $INC{PE};
print "7 @INC{qw(PA PB PC PD PF)} ", exists $INC{PE} ? 1 : 0, defined $INC{PE} ? 1 : 0, " ", join(',', delete @INC{qw(PA PB PC PD PE)}) eq 'qa,bc,1,al,' ? 1 : 0, exists $INC{PA} ? 1 : 0, "\n";
$SIG{USR1} = sub { }; my @s = delete @SIG{qw(USR1)}; print "8 ", ref $s[0], defined $SIG{USR1} ? 1 : 0, "\n";
my %h = (a => "x\n", b => "yy\n"); my $c = chomp(%h); chop(%h); print "9 $c $h{a}|$h{b}\n";
eval q[sub ob { print "7b ", ref($_[0]), " ", (eval { $_[0]->m } // "die"), ($_[0] == $_[1] ? 1 : 0), "\n" } 1] or die; sub Ob::m { "m" } my $ob = bless [], "Ob"; $INC{PO} = $ob; ob($INC{PO}, $ob); delete $INC{PO};
{ package Td; require Tie::Hash; our @ISA = 'Tie::StdHash'; sub DELETE { "D$_[1]" } } tie my %t, 'Td'; print "10 ", join(',', delete @t{qw(p q)}), " ", join(',', delete %t{p}), "\n";
PL
1 a,u nbn
2 PA,a nbn
3 a nnn
4 a bnnn abn
5 1b xn
6 1b2 abn
7 qa bc 1 al al 10 10
8 CODE0
9 2 |y
7b Ob m1
10 Dp,Dq p,Dp
OUT
