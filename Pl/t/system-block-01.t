#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# system-block-01.t: indirect-object block form  system { PROG } LIST  /
# exec { PROG } LIST, in both the bare and paren-wrapped shapes.
#
# Perl's `system { PROG } argv0, args...` runs PROG with the LIST as argv (so
# argv[0] can differ from PROG).  PCL marks the call (p-system :program PROG
# LIST) and runs PROG with LIST[1..] as its arguments, never through the shell
# (#2082; before s501b LIST[0] was passed as an extra ARGUMENT -- the rows
# below said "echo hello world" where perl prints "hello world").  The argv[0]
# override itself is not expressible through SBCL's spawn.  Before the first
# fix the leading brace block fell through the parser with "Missing case: [".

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
plan skip_all => "no /bin/echo"    unless -x "/bin/echo";

sub transpile {
    my ($code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    return scalar PCLCore::transpile(qq{$pl2cl $pl_file});
}

sub run_cl {
    my ($code) = @_;
    my $cl_code = transpile($code);
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $out = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $out =~ s/^;.*\n//gm;
    $out =~ s/^PCL Runtime loaded\n//gm;
    $out =~ s/^\s*\n//gm;
    return $out;
}

plan tests => 53;

# --- transpile (codegen) checks: the block lowers to a plain program arg ---
like transpile('system { "/bin/echo" } "argv0", "x";'),
     qr/\(p-system :program "\/bin\/echo" "argv0" "x"\)/,
     'bare block form lowers to (p-system :program PROG LIST)';

like transpile('my $rc = system({ "/bin/echo" } "argv0", "x");'),
     qr/\(p-system :program "\/bin\/echo" "argv0" "x"\)/,
     'paren block form lowers to (p-system :program PROG LIST)';

unlike transpile('system { "/bin/echo" } "a";'),
       qr/PARSE ERROR/,
       'bare block form does not parse-error';

# --- runtime: the program actually runs and prints its arguments ---
is run_cl('system { "/bin/echo" } "echo", "hello", "world"; print "done\n";'),
   "hello world\ndone\n",
   'bare block form runs /bin/echo with LIST as argv (LIST[0] is argv[0], not an argument; perl-probed)';

is run_cl('my $rc = system({ "/bin/echo" } "p", "a", "b"); print "rc=$rc\n";'),
   "a b\nrc=0\n",
   'paren block form runs and returns 0';

# ── #369: every qx spelling is the same term as the backtick form ────────────
# PPI gives `…` its own token class and hands EVERY qx spelling a
# PPI::Token::QuoteLike::Command, and the term walker's primary set accepted
# only the first — so `my $c = qx{echo hi}` had no primary at all and the
# statement was DROPPED (8 drops over perl's own t/, and $c silently undef in
# any program using the shape).  The delimiter decides interpolation exactly as
# it does for q// vs qq//: qx'…' is literal, everything else interpolates.
is run_cl('my $c = qx{/bin/echo hi}; print "c=$c";'), "c=hi\n",
   'qx{} runs the command';
is run_cl('my $c = qx(/bin/echo ho); print "c=$c";'), "c=ho\n",
   'qx() runs the command';
is run_cl('my $c = qx[/bin/echo he]; print "c=$c";'), "c=he\n",
   'qx[] runs the command';
is run_cl('my $c = qx!/bin/echo ha!; print "c=$c";'), "c=ha\n",
   'qx!! runs the command';
is run_cl('my $w = "yes"; my $c = qx{/bin/echo $w}; print "c=$c";'), "c=yes\n",
   'qx{} interpolates like the backtick form';
is run_cl(q{my $w = "yes"; my $c = qx'/bin/echo $w'; print "c=$c";}), "c=\n",
   q{qx'' does NOT interpolate (perl-probed: the shell sees a literal $w)};

# ── #702: a COMMAND heredoc (<<`TAG`) is RUN, not returned as text ───────────
# `<<`TAG`` is readpipe with a heredoc body: the text interpolates like
# <<"TAG" and is then executed, and the value is the child's stdout.  PCL's
# heredoc arm never looked at the terminator's QUOTING, so every spelling
# lowered exactly like <<"TAG" and the COMMAND LINE came back as the value --
# silently (perl-probed 5.40.3: `<<`H`` with body `echo hi $w` is "hi world",
# PCL gave "echo hi world").  heredoc_is_command is the sibling predicate of
# heredoc_is_raw and carries the same spelling latitude (#301): `~` and
# whitespace may sit between `<<` and the quoted terminator.
my $HD_PLAIN = <<'PL';
my $w = "hi";
print "A=[", <<`H`, "]";
/bin/echo $w
H
PL
is run_cl($HD_PLAIN), "A=[hi\n]", '<<`TAG` runs the command and returns its output';

my $HD_TILDE = <<'PL';
my $w = "ti";
print "A=[", <<~`H`, "]";
    /bin/echo $w
    H
PL
is run_cl($HD_TILDE), "A=[ti\n]", '<<~`TAG` (indented) runs the command';

my $HD_SPACED = <<'PL';
my $w = "sp";
print "A=[", << `H`, "]";
/bin/echo $w
H
PL
is run_cl($HD_SPACED), "A=[sp\n]", '<< `TAG` (spaced) runs the command';

like transpile($HD_PLAIN), qr/\(p-backtick\b/,
     '<<`TAG` lowers to the same p-backtick node as ``/qx';

# The inverses: an ordinary heredoc must NOT gain an execution.
my $HD_DQ = <<'PL';
my $w = "dq";
print "A=[", <<"H", "]";
/bin/echo $w
H
PL
is run_cl($HD_DQ), "A=[/bin/echo dq\n]", '<<"TAG" is still plain interpolated text';

my $HD_SQ = <<'PL';
my $w = "sq";
print "A=[", <<'H', "]";
/bin/echo $w
H
PL
is run_cl($HD_SQ), 'A=[/bin/echo $w' . "\n]", "<<'TAG' is still raw text";

# ── #703: `use subs "readpipe"` displaces the builtin for ``/qx/<<`` ─────────
# perl spells every command capture `readpipe EXPR`, and readpipe is one of the
# builtins a package may displace with a compile-time PREDECLARATION
# ([perl #115330] / [perl #119827], t/op/exec.t rows 31-32).  PCL always ran the
# shell.  Probed 5.40.3: the override is PACKAGE-scoped, not lexical -- a later
# `package Other;` in the same scope stops seeing it -- and a plain
# `sub readpipe {...}` with NO `use subs` does NOT override.
is run_cl(q{package o; use subs "readpipe"; sub readpipe { "OVR:" . pop }}
        . q{ print "r=[", `simple`, "]";}),
   "r=[OVR:simple]",
   'use subs "readpipe" makes `` call the sub';

is run_cl(q{package o; use subs "readpipe"; sub readpipe { "OVR:" . pop }}
        . q{ my $v = "iv"; print "r=[", qx{q$v}, "]";}),
   "r=[OVR:qiv]",
   'the overridden call still gets the INTERPOLATED command string';

my $HD_OVR = <<'PL';
package o;
use subs "readpipe";
sub readpipe { "OVR:" . pop }
my $v = "hv";
print "r=[", <<`H`, "]";
cmd $v
H
PL
is run_cl($HD_OVR), "r=[OVR:cmd hv\n]", '<<`TAG` respects the readpipe override';

is run_cl(q{package o; use subs "readpipe"; sub readpipe { "OVR:" . pop }}
        . q{ package other; print "r=[", `/bin/echo shell`, "]";}),
   "r=[shell\n]",
   'a SECOND package in the same file still runs the shell';

is run_cl(q{package n; sub readpipe { "OVR:" . pop }}
        . q{ print "r=[", `/bin/echo noverride`, "]";}),
   "r=[noverride\n]",
   'a plain `sub readpipe` without `use subs` does NOT override (perl-probed)';

# The override is recorded in a PRE-PASS keyed on SOURCE POSITION, because a
# named sub's BODY is lowered before the in-stream `use` statement is reached
# (recording it at the statement made this row run the shell) — and because
# perl decides at each use site's parse, so a backtick BEFORE the `use subs`
# is still the builtin.  Both halves probed against 5.40.3.
is run_cl(q{package z; use subs "readpipe"; sub readpipe { "OVR:" . pop }}
        . q{ sub g { return `/bin/echo insub` } print "r=[", g(), "]";}),
   "r=[OVR:/bin/echo insub]",
   'the override reaches a backtick inside a named SUB body';

is run_cl(q{package z; print "b=[", `/bin/echo pre`, "]";}
        . q{ use subs "readpipe"; sub readpipe { "OVR:" . pop }}
        . q{ print "a=[", `/bin/echo post`, "]";}),
   "b=[pre\n]a=[OVR:/bin/echo post]",
   'a backtick BEFORE the `use subs` is still the builtin (perl-probed)';

# ── #731: a command capture is WANTARRAY-SENSITIVE ──────────────────────────
# perl's readpipe is the pipe-shaped twin of readline: LIST context splits the
# captured output into $/ records, each keeping its separator; scalar context
# gives the whole output as one string.  p-backtick answered the string in
# every context, so `for my $l (`cmd`)` iterated ONCE over everything and
# `my @a = `cmd`` was a one-element list — silent wrong, and the value flows
# on.  Every expected string below is perl 5.40.3's own output.

is run_cl(q{my @a = `printf 'x\ny\n'`; my $s = `printf 'x\ny\n'`;}
        . q{ my @b = qx{printf 'p\nq\n'};}
        . q{ print "a=", scalar(@a), ":", join("|",@a), " s=", length($s), " b=", scalar(@b), "\n";}),
   "a=2:x\n|y\n s=4 b=2\n",
   '#731 backticks and qx split into $/ records in list context';

is run_cl(q{my $n = 0; $n++ for `printf 'l1\nl2\nl3\n'`;}
        . q{ my @e = `true`; my $es = `true`;}
        . q{ my @nt = `printf 'no-newline'`;}
        . q{ print "n=$n e=", scalar(@e), " es=", length($es), " nt=", scalar(@nt), ":$nt[0]\n";}),
   "n=3 e=0 es=0 nt=1:no-newline\n",
   '#731 foreach iterates per record; empty output is the empty list';

# The $/ rule is ONE rule — the same one readline uses, including slurp,
# paragraph mode and a custom separator.
is run_cl(q[{ local $/ = undef; my @c = `printf 'a\nb\n'`; print "slurp=", scalar(@c), " "; }]
        . q[{ local $/ = ""; my @d = `printf 'a\n\n\nb\nc\n'`; print "para=", scalar(@d), " "; }]
        . q[{ local $/ = "X"; my @e = `printf 'aXbXc'`; print "cust=", scalar(@e), ":", join("|",@e), "\n"; }]),
   "slurp=1 para=2 cust=3:aX|bX|c\n",
   '#731 $/ = undef / "" / a custom string all apply';

# ── #734: `readpipe` as a NAME ──────────────────────────────────────────────
# perl spells every command capture `readpipe EXPR`, and the named form is a
# first-class builtin (t/op/exec.t rows 21-26).  PCL knew only the term
# spellings, so the name was an undefined sub — and, where a `sub readpipe`
# existed anywhere in the file, the bare form silently became the STRING
# "readpipe".  It routes to the same p-backtick, so #731 applies to it too.

is run_cl(q{my @c = readpipe("printf 'm\nn\n'"); my $s = readpipe("printf 'm\nn\n'");}
        . q{ my @d = readpipe "printf 'p\nq\n'";}
        . q{ print "c=", scalar(@c), " s=", length($s), " d=", scalar(@d), "\n";}),
   "c=2 s=4 d=2\n",
   '#734 readpipe(EXPR) and readpipe EXPR run the command, list-split';

is run_cl(q{local $_ = "printf 'f\n'";}
        . q{ print "s=[", scalar(readpipe), "] j=[", join(",", "a", readpipe, "c"), "]\n";}),
   "s=[f\n] j=[a,f\n,c]\n",
   '#734 bare readpipe defaults to $_ in both contexts';

# The argument is a `$` prototype slot: SCALAR context even when the readpipe
# itself is in list context (t/op/exec.t "readpipe argument context in list
# context").  And a `sub readpipe` elsewhere in the file must not disturb the
# bare form — that is what used to strip the $_ default off it.
is run_cl(q{sub rpechocxt { my $c = wantarray ? "list" : defined(wantarray) ? "scalar" : "void"; return "printf '$c\n'" }}
        . q{ print "l=[", join(",", "a", readpipe(rpechocxt()), "b"), "]\n";}
        . q{ package o { use subs "readpipe"; sub readpipe { pop } }}),
   "l=[a,scalar\n,b]\n",
   '#734 the argument is scalar context, and a sibling `sub readpipe` does not disturb it';

# INVERSE — an overriding package still wins for the NAMED form, exactly as
# it already does for the term spellings (#703), and main:: still runs the shell.
is run_cl(q{package O; use subs "readpipe"; sub readpipe { "OVR:$_[0]" }}
        . q{ my $n = readpipe("named"); my @l = readpipe("namedlist");}
        . q{ package main; my $c = readpipe("/bin/echo core");}
        . q{ print "n=$n l=", scalar(@l), ":$l[0] c=$c";}),
   "n=OVR:named l=1:OVR:namedlist c=core\n",
   '#734 inverse: `use subs "readpipe"` wins for the named form too';

# ── s492c, tasks #2101 + #2094: the command capture sets `$?`, and a forked
# ── child gets its OWN `$$` ─────────────────────────────────────────────────
# `` `cmd` `` never touched `$?`, so `my $out = `cmd`; die if $?;` — the way
# nearly every script that shells out detects failure — read whatever an
# earlier `system` had left there, and with no earlier `system` a FAILING
# command looked like success.  `system`, pipe-close and wait already stored
# the status; this is the fourth path, in both contexts.  Expectations probed
# against perl 5.40.3.
is run_cl('system("sh", "-c", "exit 3"); `true`; print "$?\n";'),
   "0\n",
   '#2101: a backtick command REPLACES the status a previous system left';

is run_cl('my $f = `sh -c "exit 2"`; print $? >> 8, "\n";'),
   "2\n",
   '... scalar context sees the commands own exit code';

is run_cl('my @l = `sh -c "echo a; echo b; exit 5"`; print scalar(@l), " ", $? >> 8, "\n";'),
   "2 5\n",
   '... and so does LIST context, without disturbing the records';

is run_cl('my $g = qx{sh -c "exit 7"}; my $h = readpipe(q{sh -c "exit 1"});'
          . ' print $? >> 8, "\n";'),
   "1\n",
   '... every spelling shares the one path (qx then readpipe)';

# `$$` is refreshed in a forked child: `kill SIG, $$` in the child must not
# signal the PARENT, and "/tmp/x.$$" must not collide between the two.
is run_cl('$| = 1; my $parent = $$; my $p = fork(); die "no fork" if !defined $p;'
          . ' if (!$p) { print +($$ == $parent ? "STALE" : "fresh"), " ",'
          . '            (getppid() == $parent ? "ppid-ok" : "ppid-bad"), "\n"; exit 0 }'
          . ' waitpid($p, 0); print +($$ == $parent ? "parent-same" : "parent-CHANGED"), "\n";'),
   "fresh ppid-ok\nparent-same\n",
   '#2094: fork refreshes $$ in the child and leaves the parents alone';


# ── s495 (task #2062): a PERL DEATH raised while a child runs is not a host
# ── failure ────────────────────────────────────────────────────────────────
# `local $SIG{ALRM} = sub { die }; alarm 3; system(...)` is the everyday
# timeout idiom.  The child-process wrappers guarded themselves against a HOST
# error with a blanket `(error () -1)` — #1920's "a child that cannot be
# started is a value, never a death" — and that guard also swallowed the
# handler's die: the caller's eval saw an EMPTY `$@` and carried on, where
# perl unwinds.  All four spellings share one macro now (%p-child-host-error),
# and the last line proves the #1920 path is untouched.  Every expectation was
# probed against perl 5.40.3, which prints this line byte for byte.
my $HD_ALRM = <<'PL';
my @r;
{ local $SIG{ALRM} = sub { die "A\n" }; eval { alarm 1; system("sleep 2"); alarm 0 };
  push @r, "sys=" . ($@ eq "A\n" ? "die" : "LOST") }
{ local $SIG{ALRM} = sub { die "A\n" }; eval { alarm 1; my $x = `sleep 2`; alarm 0 };
  push @r, "qx=" . ($@ eq "A\n" ? "die" : "LOST") }
{ local $SIG{ALRM} = sub { die "A\n" }; my $p = fork(); if (!$p) { sleep 2; exit 0 }
  eval { alarm 1; waitpid($p, 0); alarm 0 };
  push @r, "wpid=" . ($@ eq "A\n" ? "die" : "LOST"); kill "KILL", $p; waitpid($p, 0) }
my $rc = system("pcl-no-such-prog-xyz", "a");
push @r, "start=" . ($rc == -1 ? "minus1" : $rc) . ($! ? ":errno" : ":noerrno");
print join(" ", @r), "\n";
PL

is run_cl($HD_ALRM),
   "sys=die qx=die wpid=die start=minus1:errno\n",
   '#2062: an ALRM handler that dies during system / qx / waitpid unwinds, and a child that cannot START is still -1 with $!';


# ── s501b (task #2082): exec/system LIST, open's LIST, the forced-main glob ──
# IPC::Open2/Open3 with a LIST command printed a /bin/sh syntax error: four
# runtime gaps on one path, each probed against perl 5.40.3.  (1) exec/system
# did not FLATTEN (`exec @_` ran the array's stringification through the
# shell); (2) open's arguments after MODE are a LIST (`open $_[0], $_[1],
# @_[2..$#_]`); (3) `\*STDIN` in a non-main package is *main::STDIN (gv.c's
# forced-main names), so re-opening it re-points descriptor 0; (4) an
# emulated exec must release every descriptor, and pipe() gives its ends
# FD_CLOEXEC like every other opener — else the parent's read on the
# exec-status pipe never sees EOF.
my $OPEN23 = <<'PL';
use strict; use warnings; use IPC::Open2; use IPC::Open3; use Symbol qw(gensym);
my $pid = open2(my $out, my $in, "tr", "a-z", "A-Z"); print $in "hello\n"; close $in; my $up = <$out>; waitpid($pid, 0); chomp $up;
my $err = gensym; my $pid3 = open3(my $w, my $r, $err, "sh", "-c", "echo out; echo err 1>&2; exit 4"); close $w; my $o = <$r>; my $e = <$err>; waitpid($pid3, 0); chomp($o, $e); print "$up $o $e rc=", $? >> 8, "\n";
PL
is run_cl($OPEN23), "HELLO out err rc=4\n",
   '#2082: open2/open3 with a LIST command (both output streams, the exit status)';

is run_cl('my @a = ("/bin/echo", "x(y"); system @a; my $p = fork; if (!$p) { exec @a; exit 9 } waitpid($p, 0); print "rc=$?\n";'),
   "x(y\nx(y\nrc=0\n",
   '#2082: system @a / exec @a flatten the array; two elements never use the shell';

is run_cl(q{system { "/bin/sh" } "zzz", "-c", "echo ok"; print "done\n";}),
   "ok\ndone\n",
   '#2082: system { PROG } LIST passes LIST[1..] as the arguments, no shell';

is run_cl('my $r = system("exit 3"); print "a=$r\n"; $r = system("exit 3;"); print "b=", $r >> 8, "\n"; system("/bin/echo   a   b");'),
   "a=-1\nb=3\na b\n",
   '#2082: one string without metacharacters is split and exec\'d directly (perl: -1 for "exit 3"), with one it goes to /bin/sh';

is run_cl(q{my $f = "/tmp/pcl-s501b-$$"; open(my $o, ">", $f) or die; print $o "slice\n"; close $o;
sub xo { open $_[0], $_[1], @_[2..$#_] or die "xo: $!" } xo(my $h, "<", $f); print scalar <$h>; unlink $f;}),
   "slice\n",
   '#2082: open FH, MODE, LIST flattens an array slice after MODE';

# #6262 (s550f): perl counts open's arguments AFTER the LIST flattens, so an
# EMPTY list is the TWO-argument open of MODE's text -- IPC::Open3's child
# dups STDERR onto STDOUT with `xopen \*STDERR, ">&STDOUT"` through `open
# $_[0], $_[1], @_[2..$#_]`.  PCL took it as a three-argument open of undef
# (ENOENT; "+>" an anonymous temp file).  Expectations probed vs perl 5.40.3.
is run_cl(q{$| = 1; my @none; sub xo { open $_[0], $_[1], @_[2..$#_] }
print "a ", (xo(\*G, ">&STDOUT") ? "ok" : "fail"), "\n"; print G "b via dup\n"; close G;
print "c ", (open(my $r, "<", @none) ? "ok" : "fail $!"), "\n";
print "d ", (open(my $t, "+>", @none) ? "ok" : "fail $!"), "\n";
print "e ", (open(my $u, "+>", undef) ? "anon" : "fail"), "\n";}),
   "a ok\nb via dup\nc fail No such file or directory\nd fail No such file or directory\ne anon\n",
   '#6262: open FH, MODE, @empty is the two-argument open of MODE (a dup works; "<" / "+>" alone fail ENOENT)';
is run_cl(q{use IPC::Open3; my $pid = open3(my $in, my $out, undef, "sh", "-c", "echo one; echo two 1>&2; echo three");
my @l = <$out>; waitpid($pid, 0); print scalar(@l), " ", join("", @l) =~ s/\n/ /gr, "\n";}),
   "3 one two three \n",
   '#6262: open3 with an undef error handle merges the child\'s STDERR into its STDOUT';

is run_cl('package Foo; print *STDIN, " ", *STDERR, "\n";'),
   "*main::STDIN *main::STDERR\n",
   '#2082: *STDIN in a non-main package is *main::STDIN (forced-main name)';

is run_cl('use Fcntl; pipe(R, W) or die; print((fcntl(R, F_GETFD, 0) & FD_CLOEXEC) ? "cx" : "no", "\n");'),
   "cx\n",
   '#2082: pipe() ends carry FD_CLOEXEC like every other descriptor perl opens';

is run_cl(q{my $pid = fork(); if (!$pid) { exec { "sh" } "n11", "-c", q{echo in; exit 4} or die } waitpid($pid, 0); print "rc ", $? >> 8, "\n";}),
   "in\nrc 4\n",
   '#2082: exec { PROG } LIST or die -- the argument list ends before the low-precedence or (was: or die inside argv)';

# #3556 (s531d): every word of exec / system / a pipe open's LIST is the
# STRING of the value, so an object's '""' overload runs (perl's SvPV); PCL
# stringified the unboxed referent (ARRAY(0x1)) -- Path::Tiny's
# `system($^X, $path)` ran a script named ARRAY(0x2).  Expected = perl 5.40.3.
is run_cl(q{package Q; use overload '""' => sub { $_[0][0] }, fallback => 1;
package main; $| = 1; my $a = bless [ "hello" ], 'Q';
system("/bin/echo", "sys", $a);
system { "/bin/echo" } "echo", "blk", $a;
open my $p, '-|', "/bin/echo", "pipe", $a or die; print scalar <$p>; close $p;
my $pid = fork; if (!$pid) { exec "/bin/echo", "exec", $a; exit 9 } waitpid($pid, 0);
system(bless(["/bin/echo one"], 'Q'));
system { bless(["/bin/echo"], 'Q') } "echo", "prog";}),
   "sys hello\nblk hello\npipe hello\nexec hello\none\nprog\n",
   '#3556: an overloaded object in exec / system / pipe-open LIST is stringified through its "" overload';

# #4224 (s536h): wait / waitpid store into $? whatever the wait answered --
# -1 when nothing was reaped (no child: -1 + ECHILD; a WNOHANG poll of a child
# still running: 0), the child's status when one was.  PCL kept $? as it was,
# and stored an uninitialised word for the poll.  Expected = perl 5.40.3.
is run_cl(q{use POSIX ":sys_wait_h";
$? = 42; $! = 0; my $r = wait(); print "1 r=$r st=$? err=", 0+$!, "\n";
$? = 42; $r = waitpid(-1, 0); print "2 r=$r st=$?\n";
$? = 42; $r = waitpid(1, 0); print "3 r=$r st=$?\n";
$? = 42; $r = waitpid(-1, WNOHANG); print "4 r=$r st=$?\n";
my $pid = fork(); if (!$pid) { sleep 2; exit 3 }
$? = 42; $r = waitpid($pid, WNOHANG); print "5 r=$r st=$?\n";
$? = 42; $r = waitpid($pid, 0); print "6 ", ($r == $pid ? "pid" : $r), " st=", $? >> 8, "\n";
$? = 42; $r = waitpid($pid, 0); print "7 r=$r st=$?\n";}),
   "1 r=-1 st=-1 err=10\n2 r=-1 st=-1\n3 r=-1 st=-1\n4 r=-1 st=-1\n5 r=0 st=-1\n6 pid st=3\n7 r=-1 st=-1\n",
   '#4224: wait / waitpid set $? = -1 when no child was reaped (no child, a WNOHANG poll)';

# #2555 (s543e): a system / qx child INHERITS the program's STDIN (and a qx
# child its STDERR) -- `:input nil` gave every child /dev/null and qx threw the
# command's error text away.  Each row FEEDS ITS OWN STDIN from a file (never
# the gate's), and compares PCL with perl run on the same program and input.
# A STDIN that is a FILE gives back what the program read ahead before a child
# runs (perl's PerlIOBuf_flush seeks descriptor 0 to the logical position).
sub stdin_agree {
    my ($code, $input, $desc) = @_;
    my ($pfh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $pfh $code; close $pfh;
    my ($ifh, $in_file) = tempfile(SUFFIX => '.in', UNLINK => 1);
    print $ifh $input; close $ifh;
    my ($ofh, $other) = tempfile(SUFFIX => '.other', UNLINK => 1);
    print $ofh "other\n"; close $ofh;
    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file});
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code; close $cl_fh;
    local $ENV{T_OTHER} = $other;
    my $perl = `perl $pl_file < $in_file 2>&1`;
    my $pcl  = `sbcl @sbcl_rt --load $cl_file < $in_file 2>&1`;
    for ($perl, $pcl) { s/^;.*\n//gm; s/^PCL Runtime loaded\n//gm; s/^\s*\n//gm; }
    is($pcl, $perl, "$desc (perl: " . ($perl =~ s/\n/\\n/gr) . ")");
}
stdin_agree(q{$| = 1; system("cat"); print "1 rc=$?\n"; system("cat", "-"); print "2 rc=$?\n";},
            "hi\nthere\n", '#2555: system("cat") reads the program\'s STDIN; a second child sees its end');
stdin_agree(q{$| = 1; my $l = <STDIN>; print "1 [$l]"; my $x = qx(cat); print "2 qx=[$x] rc=$?\n";
my @y = qx(cat); print "3 n=", scalar(@y), "\n"; open STDIN, "<", $ENV{T_OTHER} or die; system("cat | tr a-z A-Z"); print "4 rc=$?\n";},
            "hi\nthere\nyou\n", '#2555: qx(cat) gets what the program did not read (a FILE stdin); a re-opened STDIN is the child\'s');
stdin_agree(q{$| = 1; my $x = qx(sh -c 'echo to-stderr 1>&2; echo out'); print "1 qx=[$x]";
my ($f) = $ENV{T_OTHER} . ".err"; open STDERR, ">", $f or die; my $y = qx(sh -c 'echo to-file 1>&2; echo o2');
close STDERR; open my $e, "<", $f or die; my $c = <$e>; close $e; unlink $f; print "2 qx=[$y] file=[", ($c // ''), "]\n";
my $z = qx(sh -c 'echo e 1>&2; echo o' 2>&1); print "3 [", join("|", split /\n/, $z), "]\n";
system("sh -c 'echo o4; echo e4 1>&2' 2>&1"); print "4 rc=$?\n";},
            "", '#2555: a qx child writes its STDERR to the program\'s STDERR (a re-opened one: the file); system runs after close STDERR');

# #2594 (s543n): a piped open's `close` -- and a waitpid on a child that
# exec'd -- reports the program's WAIT STATUS: a program KILLED BY A SIGNAL is
# the signal number in `$? & 127`, an exit code is `$? >> 8`.  PCL's emulated
# exec (%p-exec-become) exited with the code SBCL reports for a signal death,
# which IS the signal number, so every one read `0/SIG`.  Expectations probed
# against perl 5.40.3 (a: `|-` INT; b: `-|` LIST TERM, KILL, exit 3; c: `yes`
# killed by PIPE when the reader closes; d: fork + exec + waitpid).
is run_cl(q{$SIG{PIPE} = "DEFAULT";   # the row asserts a child killed by PIPE: a parent that IGNORES it (a CI runner) hands that on, and `yes` then exits 1 in perl too
sub st { ($? & 127) . "/" . ($? >> 8) }
open(my $w, "|-", "perl") or die; print $w '$SIG{INT} = "DEFAULT"; kill "INT", $$; sleep 1;'; close $w; print "a ", st(), "\n";
for my $s (["sh", "-c", 'kill -TERM $$'], ["sh", "-c", 'kill -KILL $$'], ["sh", "-c", "exit 3"]) { open(my $f, "-|", @$s) or die; my @x = <$f>; close $f; print "b ", st(), "\n"; }
open(my $y, "-|", "yes") or die; my $one = <$y>; close $y; print "c ", st(), "\n";
my $pid = fork; if (!$pid) { exec "sh", "-c", 'kill -TERM $$' } waitpid($pid, 0); print "d ", st(), "\n";}),
   "a 2/0\nb 15/0\nb 9/0\nb 0/3\nc 13/0\nd 15/0\n",
   '#2594: close of a piped open (and waitpid after exec) reports a signal death as the signal, not an exit code';
