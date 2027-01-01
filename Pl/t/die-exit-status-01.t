#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# die-exit-status-01.t — THE EXIT STATUS OF AN UNCAUGHT die (task #1247 (b)).
#
# perlfunc: "the exit value is $!, or $? >> 8 if $! is 0, else 255".  PCL let
# the condition reach SBCL's toplevel, which exits 1 for every one of them and
# prints a fifteen-frame BACKTRACE where perl prints one line — so a program
# that runs another and checks $? read a status PCL never produced, and the
# ir-conform corpus carried four rows for it (120-io, 288-loops-exits and,
# through the same handler, 022-refs).
#
# The hook is armed IN p-die and not at load, because SBCL processes
# `--non-interactive` while parsing its command line — after *init-hooks* and
# after a saved core has restored whatever the runtime set (measured: the hook
# was installed and SBCL's DEBUGGER-DISABLED-HOOK still ran).
#
# ONLY A PERL DIE IS RESHAPED.  An internal CL condition is a PCL BUG and its
# backtrace is the diagnosis the sweep's crash triage reads.  Rows 10-11 were
# that boundary for a method call on undef until s495f made that one a p-die
# (#2051); they now assert perl's number for it.  The census of the other
# sites (#1427, s557y; docs/uncaught-errors.md) is the LAST section of this file.
#
# perl 5.40.3 IS the oracle: every row runs the same program both ways.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use FindBin qw($RealBin);
use lib $RealBin;
use PCLCore;

my $project_root = "$RealBin/../..";
my $pl2cl        = "$project_root/pl2cl";
my $runtime      = "$project_root/cl/pcl-runtime.lisp";
my @sbcl_rt      = PCLCore::sbcl_prefix($runtime);

plan skip_all => "pl2cl not found" unless -x $pl2cl;
plan skip_all => "sbcl not found"  unless `which sbcl 2>/dev/null`;

plan tests => 49;

my $workdir = tempdir(CLEANUP => 1);

# The status of the SAME program under perl and under PCL.
sub status_of {
    my ($tag, $body) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    system("$^X $src >/dev/null 2>&1");
    my $perl = $? >> 8;
    my $cl_code = `$pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    system("sbcl @sbcl_rt --load $cl_file >/dev/null 2>&1");
    my $pcl = $? >> 8;
    return ($perl, $pcl);
}

my @cases = (
  ['01-errno-2',   'open(my $f, "<", "/nonexistent-pcl-xyz"); die "boom\n";'],
  ['02-errno-0',   '$! = 0; die "boom\n";'],
  ['03-child-3',   '$! = 0; system("/bin/sh", "-c", "exit 3"); die "boom\n";'],
  ['04-both-0',    '$! = 0; $? = 0; die "boom\n";'],
  ['05-errno-13',  '$! = 13; die "boom\n";'],
  ['06-errno-wins','$! = 5; system("/bin/sh","-c","exit 7"); die "boom\n";'],
  ['07-require',   'print "before\n"; require "./no-such-pcl-file.pl";'],
  ['08-exit-0',    'print "x\n"; exit 0;'],
  ['09-exit-7',    'exit 7;'],
);

for my $c (@cases) {
    my ($perl, $pcl) = status_of(@$c);
    is($pcl, $perl, "uncaught-die exit status $c->[0] is perl's ($perl)");
}

# THE BOUNDARY this row guarded CLOSED FOR ITS SHAPE (s495f, task #2051): a
# method call on undef used to be a bare CL `error` -- backtrace, exit 1 -- and
# p-method-call's three "Can't call method" errors are p-die now, so the
# uncaught one takes perl's one line and perl's 255.  The rest of #1427 (the
# census of the OTHER bare-`error` sites) stays open; this row now asserts
# perl's answer for the shape that was fixed.
{
    my ($perl, $pcl) = status_of('10-cl-error',
        '$! = 0; $? = 0; my $x; $x->method_that_is_not_there();');
    is($perl, 255, 'perl exits 255 for its own runtime error (oracle)');
    is($pcl, $perl, 'a method call on undef is a perl die: 255, like perl (#2051, s495f)');
}

# `$? = N` STICKS since s495f ($? is a magic box, tasks #1426/#2031/#2009), so
# the `$? >> 8` branch of the uncaught-die status is reachable from the
# program's own assignment, not only from a real child's status.
{
    my ($perl, $pcl) = status_of('11-set-child',
        '$! = 0; $? = 256; die "boom\n";');
    is($perl, 1, 'perl uses $? >> 8 when $! is 0 (oracle)');
    is($pcl, $perl, 'an explicit `$? = N` is stored, so die exits $? >> 8 like perl (#1426)');
}

# THE END PHASE AND $? (task #2009, #2031; s495f).  perl: END blocks see in $?
# the status the program is leaving with (exit N / an uncaught die's / 0 at the
# natural end, even after a failed system), an END may ASSIGN $? and the next
# (LIFO) block sees it, and the process then exits with $? & 255.  `$? = N`
# sticks everywhere (compound, list assignment, through a sub, through \$?) and
# stores an INTEGER.  Each row compares STDOUT and exit status with perl's.
# INVERSE GUARDS: exit in END ends only that block, POSIX::_exit skips END,
# and a natural end after `system("false")` still reads 0 in END.
sub out_and_status {
    my ($tag, $body) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $perl_out = `$^X $src 2>/dev/null`;
    my $perl = $? >> 8;
    my $cl_code = `$pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    my $pcl_out = `sbcl @sbcl_rt --load $cl_file 2>/dev/null`;
    my $pcl = $? >> 8;
    return ("$perl_out|rc=$perl", "$pcl_out|rc=$pcl");
}
my @end_cases = (
  ['e1-exit3',    'END { print "end=$?\n" } exit 3;'],
  ['e2-endset',   'END { $? = 5 } exit 3;'],
  ['e3-mask',     'END { $? = 300 } exit 0;'],
  ['e4-natural',  'system("false"); print "sys=$?\n"; END { print "end=$?\n" }'],
  ['e5-die',      '$! = 2; END { print "end=$?\n" } die "boom\n";'],
  ['e6-lifo',     'END { print "A=$?\n" } END { print "B=$?\n"; $? = 4 } exit 2;'],
  ['e7-exit-end', 'END { print "second=$?\n" } END { exit 7 } print "x\n";'],
  ['e8-assign',   '$? = 5; $? += 1; $? |= 8; print "a=$?\n"; ($?) = (4); print "b=$?\n"; sub s9 { $? = 9 } s9(); print "c=$?\n"; $? = "7abc"; print "d=$?\n"; $? = 3.7; print "e=$?\n"; my $r = \$?; $$r = 2; print "f=$?\n";'],
  ['e9-local',    '$? = 14; { local $? = 3; print "in=$?\n"; system("false"); print "sys=$?\n" } print "out=$?\n";'],
  ['e10-posix',   'use POSIX (); END { print "end\n" } POSIX::_exit(6);'],
);
for my $c (@end_cases) {
    my ($perl, $pcl) = out_and_status(@$c);
    is($pcl, $perl, "END phase / \$? $c->[0] matches perl");
}

# AN UNCAUGHT OBJECT DIE PRINTS THE OBJECT'S PERL STRINGIFICATION (task
# #2108 (a), s494g): `HASH(0x…)`, `Class=HASH(0x…)`, or its `""` overload —
# with NO newline added, as perl — where PCL printed the Lisp printer's
# eight-line `#S(p-box …)`.  An overload that itself dies prints that die.
# Addresses are normalised; stderr AND status must agree with perl.
sub stderr_status_of {
    my ($tag, $body) = @_;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $perl = `$^X $src 2>&1 >/dev/null`; my $ps = $? >> 8;
    my $cl_code = `$pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    my $pcl = `sbcl @sbcl_rt --load $cl_file 2>&1 >/dev/null`; my $cs = $? >> 8;
    s/0x[0-9a-f]+/0xADDR/g for $perl, $pcl;
    # A plain `--load` prefixes SBCL's loader context (#1595 / #1970, not this
    # row's subject); tools/pclperl-for-tests strips the same two pieces.
    $pcl =~ s/^While evaluating the form starting at line[^\n]*\n//;
    $pcl =~ s/^\s+of #P"[^"]*"://;
    return ("$ps|$perl", "$cs|$pcl");
}
for my $c (['12-die-hashref', 'die { code => 42 };'],
           ['13-die-overload', 'package E; use overload q{""} => sub { "E: custom failure" }; package main; die bless {}, "E";'],
           ['14-die-plain-obj', 'die bless [], "Plain";'],
           ['15-die-overload-dies', 'package E; use overload q{""} => sub { die "inner\n" }; package main; die bless {}, "E";'],
           ['16-die-coderef', 'die sub { 1 };']) {
    my ($perl, $pcl) = stderr_status_of(@$c);
    is($pcl, $perl, "uncaught object die $c->[0]: stderr text and status are perl's");
}

# A STACK THAT RUNS OUT IS ONE LINE (task #2556, s551d).  perl has no recursion
# limit: a runaway recursion grows until it is out of memory (probed 5.40.3
# under `ulimit -v`: "Out of memory in perl:util:safesysrealloc", `eval {}` does
# not trap it, the END blocks run and read $? = 1, exit 1).  PCL's limit is
# SBCL's fixed 1 MB binding stack -- about 15,000 nested named calls,
# docs/not-supported.md ns-deep-recursion -- and its death was SBCL's: a
# guard-page note, a "proceed with caution" line and a ~1,000-line backtrace.
# Now it is SBCL's one C-runtime note (printed by its signal handler before any
# Lisp runs; cl/pcl-runtime.lisp says why it stays), then ONE PCL line naming
# the stack and the running statement's FILE line N, and perl's exit: status 1,
# through the END phase, not trapped by `eval {}` or a string eval.  perl is not
# run here -- its side of a runaway is out of memory by design -- so each row
# asserts the form: STDOUT, the status, the count of SBCL notes, the rest.
sub stack_death_of {
    my ($tag, $body, @prefix) = @_;
    @prefix = @sbcl_rt unless @prefix;
    my $src = "$workdir/$tag.pl";
    open(my $s, '>', $src) or die; print {$s} $body; close $s;
    my $cl_code = `$pl2cl $src 2>/dev/null`;
    my $cl_file = "$workdir/$tag.lisp";
    open(my $c, '>', $cl_file) or die; print {$c} $cl_code; close $c;
    my $out = `sbcl @prefix --load $cl_file 2>$workdir/$tag.err`;
    my $rc = $? >> 8;
    open(my $e, '<', "$workdir/$tag.err") or die; my @err = <$e>; close $e;
    my $note = qr/^INFO: (?:Binding|Control) stack guard page unprotected$/;
    my $notes = grep { /$note/ } @err;
    my $rest = join '', grep { !/$note/ } @err;
    return ("$out|rc=$rc|notes=$notes|$rest", $src);
}
my $down = 'sub down { my $n = shift; $n ? 1 + down($n - 1) : 0 }';
my $line = sub { "PCL: recursion too deep (the $_[0] stack is exhausted) at $_[1] line $_[2].\n" };
{
    my ($got, $src) = stack_death_of('s1-named',
        "\$| = 1; print \"before\\n\";\n$down\nprint down(100000), \"\\n\"; print \"after\\n\";\n");
    is($got, "before\n|rc=1|notes=1|" . $line->('binding', $src, 2),
       'a runaway named recursion dies in ONE PCL line + SBCL\'s note, exit 1 (#2556)');
}
{
    my ($got, $src) = stack_death_of('s2-eval-block',
        "$down\nmy \$r = eval { down(100000) };\nprint \"trapped: [\$@]\\n\";\n");
    is($got, "|rc=1|notes=1|" . $line->('binding', $src, 1),
       'eval {} does NOT trap a stack that ran out (perl does not trap it either)');
}
{
    my ($got, $src) = stack_death_of('s3-string-eval',
        "$down\nmy \$r = eval 'down(100000); 1';\nprint \"trapped: [\$@]\\n\";\n");
    is($got, "|rc=1|notes=1|" . $line->('binding', $src, 1),
       'nor does a string eval: one line, exit 1');
}
{
    my ($got, $src) = stack_death_of('s4-end',
        "END { print \"END ran, status \$?\\n\" }\n$down\ndown(100000);\n");
    is($got, "END ran, status 1\n|rc=1|notes=1|" . $line->('binding', $src, 2),
       'the END blocks run after it and read $? = 1, perl\'s out-of-memory exit');
}
{
    my ($got, $src) = stack_death_of('s5-anon',
        "my \$f; \$f = sub { my \$n = shift; \$n ? 1 + \$f->(\$n - 1) : 0 };\nprint \$f->(100000), \"\\n\";\n");
    is($got, "|rc=1|notes=1|" . $line->('binding', $src, 1),
       'an anonymous recursive closure (no call frame) dies the same way');
}
{
    # A 2 MB control stack runs out before the binding stack (160 bytes of
    # control stack a frame against 64 of binding stack): the CONTROL stack's
    # death takes the same one line.
    my @small = @sbcl_rt;
    for my $i (0 .. $#small - 1) {
        $small[$i + 1] = 2 if $small[$i] eq "--control-stack-size";
    }
    my ($got, $src) = stack_death_of('s6-control', "$down\nprint down(14000), \"\\n\";\n", @small);
    is($got, "|rc=1|notes=1|" . $line->('control', $src, 1),
       'a control stack that runs out is one line too');
}

# AN ALLOCATION THAT DOES NOT FIT THE HEAP IS ONE LINE TOO (task #5518;
# docs/caching.md 1c), after the report SBCL's C runtime prints
# itself: the limit, the variable that sets it, perl's exit 1 for `Out of
# memory!', the END blocks.  Nothing is allocated: the request alone (4 GB) is
# larger than the 512 MB heap this row asks for.
{
    my @prefix = map { $_ eq '--noinform' ? ('--dynamic-space-size', 512, $_) : $_ } @sbcl_rt;
    my ($got, $src) = stack_death_of('h1-heap',
        "END { print \"END ran, status \$?\\n\" }\nmy \$n = 1_000_000_000;\nmy \$s = 'x' x \$n;\nprint length(\$s), \"\\n\";\n", @prefix);
    my $want = "PCL: the heap of 512 MB is full (PCL_DYNAMIC_SPACE_MB sets its size) at $src line 3.\n";
    ok($got =~ /\AEND ran, status 1\n\|rc=1\|notes=0\|Heap exhausted during allocation: .*\n   bytes_consed_between_gcs = \d+\n\Q$want\E\z/s,
       'an allocation larger than the heap dies in ONE PCL line after SBCL\'s own report, exit 1 through END (#5518)')
        or diag($got);
}

# TOO MANY PACKAGE VARIABLES IS ONE LINE (task #6704, s552e;
# docs/not-supported.md ns-tls-slots).  SBCL halts the image when its
# thread-local slots run out (a fatal internal error: no Lisp condition, a C
# backtrace, no END).  Since s552e a package variable takes no slot -- only a
# really-bound special does, `$a` / `$b` in a package with a general sort
# block -- and the three code loaders (a module's fasl or text, a string eval)
# read the counter first and DIE perl-shaped once the image is within a
# sixteenth of its limit.  The limit is lowered here (--tls-limit, what
# PCL_TLS_LIMIT sets) to the core's own slots + 230, and 100 sort packages
# take 200 more: past the margin, short of the halt.  The death is a plain
# die's: a string eval traps it (and the next one dies again), a `require'
# does not -- perl's "Compilation failed in require" -- and the END blocks run
# and read the status perl gives a plain `die' with $! = 0 (the oracle).
{
    my ($u) = `sbcl @sbcl_rt --eval '(progn (format t "~D~%" (pcl::p-tls-slots)) (finish-output))' 2>/dev/null` =~ /^(\d+)$/m;
    my $limit = ($u // 0) + 230;
    # The shared prefix with ONE option changed, named @prefix as in
    # stack_death_of above (gate-cost-01.t: a gate file's sbcl command is
    # built from the shared builder and named so).
    my @prefix = @sbcl_rt;
    for my $i (0 .. $#prefix - 1) {
        $prefix[$i + 1] = $limit if $prefix[$i] eq "--tls-limit";
    }
    open(my $m, '>', "$workdir/Tm.pm") or die; print {$m} "package Tm; 1;\n"; close $m;
    my $src = "$workdir/tls-slots.pl";
    open(my $s, '>', $src) or die;
    print {$s} "END { print \"END ran, status \$?\\n\" }\nuse lib '$workdir';\n\$| = 1;\n";
    print {$s} "package P$_; sub s { my \@s = sort { lc(\$a) cmp lc(\$b) } \@_; \$s[0] }\n" for 1 .. 100;
    print {$s} "package main;\nmy \$r = eval \"2 + 3\";\nprint 'eval: [', defined \$r ? \$r : 'undef', \"] [\$@]\";\n",
               "eval \"4\";\nprint \"again: [\$@]\";\n\$! = 0;\nrequire Tm;\nprint \"not reached\\n\";\n";
    close $s;
    my $cl_file = "$workdir/tls-slots.lisp";
    system("$pl2cl $src > $cl_file 2>/dev/null");
    my $out = `sbcl @prefix --load $cl_file 2>$workdir/tls-slots.err`;
    my $rc = $? >> 8;
    open(my $e, '<', "$workdir/tls-slots.err") or die; my $err = join '', <$e>; close $e;
    $err =~ s/^While evaluating the form starting at line[^\n]*\n//;   # plain --load's herald
    $err =~ s/^\s+of #P"[^"]*"://;
    my $plain = `$^X -e 'END { print "END ran, status \$?\\n" } \$! = 0; die "x\\n"' 2>/dev/null`;
    my $ps = $? >> 8;
    my $msg = qr/PCL: too many package variables \((\d+) thread-local slots of \Q$limit\E used\)/;
    my $ok = $out =~ /\Aeval: \[undef\] \[$msg at \(eval 1\) line 1\.\n\]again: \[$msg at \(eval 2\) line 1\.\n\]\Q$plain\E\z/
          && $1 > $limit - int($limit / 16) && $1 < $limit
          && $err =~ /\A$msg at \Q$src\E line 110\.\nCompilation failed in require at \Q$src\E line 110\.\n\z/
          && $rc == $ps && $plain eq "END ran, status 255\n";
    ok($ok, 'too many package variables: ONE perl-shaped die at the next load -- an eval traps it (twice), a require does not, END runs with a plain die\'s status (#6704)')
        or diag("limit=$limit\nout=[$out]\nerr=[$err]\nrc=$rc perl=$ps [$plain]");
}

# PERL'S FATALS THAT THE RUNTIME RAISED AS BARE LISP ERRORS (task #1427, s557y;
# the census is docs/uncaught-errors.md).  Each one reached the user as an SBCL
# backtrace and exit 1 -- or, for an open mode and a tie constructor, as a
# WARNING after which the program went on.  The text, the location and the
# status are perl's here; `loc' is the location half alone: a fatal that was
# already a perl die printed no ` at FILE line N.' when nothing caught it.
for my $c (
    ['f1-open-mode',  'open(my $f, "zz", "/nonexistent-pcl"); print STDERR "alive\n";'],
    ['f2-open-mem',   'my $s = "x"; open(my $f, "zz", \$s); print STDERR "alive\n";'],
    ['f3-tie-noclass','tie my $x, "NoSuchClassX"; print STDERR "alive\n";'],
    ['f4-deref-undef',"use strict; sub u { undef }\n" . '${ u() } = 5;'],
    ['f5-lastindex',  'my $r = {}; $#{$r} = 3;'],
    ['f6-local-elem', 'my $r = []; local $r->{a} = 1;'],
    ['f7-require',    'my $u; require $u;'],
    ['f8-loc',        "my \$r = [];\n\nmy \$x = \$\$r;"]) {
    my ($perl, $pcl) = stderr_status_of($c->[0], "\$! = 0; $c->[1]\n");
    is($pcl, $perl, "uncaught perl fatal $c->[0]: one line, stderr and status are perl's (#1427)");
}

# The text is PCL's own where perl's names something PCL does not have: the
# operator of a bad overload handler, a codec SBCL lacks, the parser's reason.
# The SHAPE is asserted: status 255, the lines counted, the location, no Lisp.
for my $c (
    ['g1-overload', 'package O; use overload "+" => 5; package main; print bless([], "O") + 1;',
     qr/\ACan't resolve method "\?\?\?" overloading in package "O" at \S+ line 1\.\n\z/],
    ['g2-refusal',  'open(my $f, "<:encoding(cp1047)", "/etc/passwd");',
     qr/\APCL: open layer: :encoding\(cp1047\) is not implemented [^\n]* at \S+ line 1\.\n\z/],
    ['g3-nocompile', "require '$workdir/Bad.pl';",
     qr/^Failed to transpile \S+Bad\.pl\nCompilation failed in require at \S+ line 1\.\n\z/m]) {
    open(my $b, '>', "$workdir/Bad.pl") or die; print {$b} "my \$x = ;\n1;\n"; close $b;
    my (undef, $pcl) = stderr_status_of($c->[0], "\$! = 0; $c->[1]\n");
    my ($status, $err) = split /\|/, $pcl, 2;
    $err =~ s{^While evaluating the form starting at line[^\n]*\n\s+of #P"[^"]*":}{}m;   # the herald (#1595) after the parser's own line
    ok($status == 255 && $err =~ $c->[2] && $err !~ /Backtrace|Unhandled|debugger|#S\(/,
       "uncaught $c->[0]: tidy, located, status 255 (#1427)") or diag("status=$status\n$err");
}

# THE EVAL FORM of the same sites: $@ and what $SIG{__DIE__} saw (a bare Lisp
# error never called it), `eval {} or do {}', and the neighbours that must not
# die -- an undef to vivify, a real tie, a hash element, a numeric require.
{
    my ($perl, $pcl) = out_and_status('f-eval', <<'PL');
my $H; $SIG{__DIE__} = sub { $H = $_[0] };
sub t { my ($n, $c) = @_; $H = ''; eval { $c->(); 1 } ? print "$n: lived\n" : do { my $e = $@; print "$n: ", $H eq $e ? '' : "HOOK[$H] ", $e } }
sub u { undef } sub a { [] }
package T1 { sub new { 1 } } package T2 { sub TIESCALAR { die "ctor\n" } }
package T3 { sub TIESCALAR { my $v = $_[1]; bless \$v } sub FETCH { ${$_[0]} . '!' } }
t(mode => sub { open(my $f, "zz", "/nonexistent-pcl") });
t(layer => sub { open(my $f, ":utf8", "/nonexistent-pcl") });
t(mem => sub { my $s = 'x'; open(my $f, "zz", \$s) });
t(tie1 => sub { tie my $x, "T1" });
t(tie2 => sub { tie my $x, "T2" });
t(tie3 => sub { tie my $x, "T3", 5; print "$x\n" });
t(tiee => sub { my %h; tie $h{a}, "NoSuchClassX" });
t(wu => sub { ${ u() } = 5 });
t(wa => sub { ${ a() } = 5 });
t(len => sub { my $r = {}; $#{$r} = 3 });
t(lenr => sub { my $r = \5; $#$r = 3 });
t(lenu => sub { my $r; $#{$r} = 3; print scalar(@$r), "\n" });
t(loc => sub { my $r = []; local $r->{a} = 1 });
t(loc2 => sub { my $r = []; local $r->{a}; 1 });
t(loc4 => sub { my $r = {}; local $r->[0] = 1 });
t(loc5 => sub { my $r = [7]; { local $r->[0] = 2; print $r->[0] } print $r->[0], "\n" });
t(loc3 => sub { my $r = { a => 1 }; { local $r->{a} = 2; print $r->{a} } print $r->{a}, "\n" });
t(req0 => sub { require "" });
t(requ => sub { my $u; require $u });
t(reqn => sub { require 5; 1 });
{ local $@ = 'kept'; eval { my $r = {}; $#{$r} = 1 }; } print "[$@]\n";
PL
    is($pcl, $perl, 'the same fatals inside eval: $@, $SIG{__DIE__}, local $@, and the neighbours that live (#1427)');
}

# sysopen's access mode 3 is no POSIX mode, but perl hands it to open(2): the
# open succeeds and each read and write is EBADF (it died in PCL).
{
    open(my $s3, '>', "$workdir/m3") or die; print {$s3} "ab\n"; close $s3;
    my ($perl, $pcl) = out_and_status('f-sysopen3',
        "my \$ok = sysopen(my \$f, '$workdir/m3', 3); print \$ok ? 'open' : 'no', \"\\n\";\n"
        . '$! = 0; my $r = sysread($f, my $b, 3); print defined $r ? "read" : "undef", " ", $!+0, "\n";'
        . '$! = 0; my $w = syswrite($f, "x"); print defined $w ? "wrote" : "undef", " ", $!+0, "\n"; exit 0;');
    if ($perl =~ /\Aopen\n/) { is($pcl, $perl, 'sysopen with access mode 3 is open(2)\'s answer (#1427)') }
    else { SKIP: { skip 'this system refuses open(2) with access mode 3', 1 } }
}
