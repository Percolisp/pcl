#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Tests for lexical filehandle I/O (open/read/write/close/eof with $fh).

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
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^WARNING:.*\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}

# Create a temp file with known content, return its path.
# The path is embedded as a literal string in the generated Perl code.
sub make_temp_data_file {
    my (@lines) = @_;
    my ($fh, $path) = tempfile(SUFFIX => '.txt', UNLINK => 1);
    print $fh join('', @lines);
    close $fh;
    return $path;
}

sub test_io {
    my ($name, $code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $perl_out = `perl $file 2>&1`;
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: $perl_out\nCL:   $cl_out");
}

plan tests => 59;

# --- Test 1: Bareword write + read (baseline) ---
{
    my $tmpfile = make_temp_data_file();
    test_io('bareword fh: write and read back', <<"PERL");
open(F, '>', '$tmpfile') or die "open: \$!";
print F "line1\n";
print F "line2\n";
close F;
open(F, '<', '$tmpfile') or die "open: \$!";
while (my \$line = <F>) {
    print \$line;
}
close F;
PERL
}

# --- Test 2: Lexical \$fh write + read ---
{
    my $tmpfile = make_temp_data_file();
    test_io('lexical fh: write and read back', <<"PERL");
open(my \$fh, '>', '$tmpfile') or die "open: \$!";
print \$fh "hello\n";
print \$fh "world\n";
close \$fh;
open(my \$fh2, '<', '$tmpfile') or die "open: \$!";
while (my \$line = <\$fh2>) {
    print \$line;
}
close \$fh2;
PERL
}

# --- Test 3: eof on lexical handle ---
{
    my $tmpfile = make_temp_data_file("alpha\n", "beta\n", "gamma\n");
    test_io('lexical fh: eof detection in while loop', <<"PERL");
open(my \$fh, '<', '$tmpfile') or die;
my \@lines;
while (!eof(\$fh)) {
    my \$line = <\$fh>;
    chomp \$line;
    push \@lines, \$line;
}
close \$fh;
print join(',', \@lines), "\n";
PERL
}

# --- Test 4: <\$var> where \$var is undef (not a filehandle) ---
test_io('readline on undef handle returns undef gracefully', <<'PERL');
no warnings;
my $fh;   # not opened
my $result = readline($fh);
if (!defined($result)) {
    print "undef\n";
} else {
    print "got: $result\n";
}
PERL

# --- Test 5: Read all lines into array from lexical handle ---
{
    my $tmpfile = make_temp_data_file("one\n", "two\n", "three\n");
    test_io('lexical fh: read all lines into array via while loop', <<"PERL");
open(my \$fh, '<', '$tmpfile') or die;
my \@lines;
while (my \$line = <\$fh>) {
    chomp \$line;
    push \@lines, \$line;
}
close \$fh;
print scalar(\@lines), "\\n";
print join(':', \@lines), "\\n";
PERL
}

# --- Test 6: tell/seek on lexical handle ---
{
    my $tmpfile = make_temp_data_file("ABCDE\nFGHIJ\n");
    test_io('lexical fh: tell and seek', <<"PERL");
open(my \$fh, '<', '$tmpfile') or die;
my \$line1 = <\$fh>;
my \$pos = tell(\$fh);
my \$line2 = <\$fh>;
seek(\$fh, \$pos, 0);
my \$line2again = <\$fh>;
close \$fh;
chomp \$line1; chomp \$line2; chomp \$line2again;
print "\$line1\n";
print "\$line2\n";
print "\$line2again\n";
print \$line2 eq \$line2again ? "same\n" : "different\n";
PERL
}

# --- Test 7: binmode on lexical handle (must not crash) ---
{
    my $tmpfile = make_temp_data_file("data\n");
    test_io('lexical fh: binmode does not crash', <<"PERL");
open(my \$fh, '<', '$tmpfile') or die;
binmode(\$fh);
my \$line = <\$fh>;
close \$fh;
chomp \$line;
print "\$line\n";
PERL
}

# --- Test 8: lexical fh with 2-arg open ---
{
    my $tmpfile = make_temp_data_file("twoline\n");
    test_io('lexical fh: 2-arg open for reading', <<"PERL");
open(my \$fh, '<$tmpfile') or die;
my \$line = <\$fh>;
close \$fh;
chomp \$line;
print "\$line\n";
PERL
}

# --- Test 9: Reuse lexical \$fh variable for multiple opens ---
{
    my $tmpfile = make_temp_data_file("first\n");
    my $tmpfile2 = make_temp_data_file("second\n");
    test_io('lexical fh: reuse variable for second open', <<"PERL");
open(my \$fh, '<', '$tmpfile') or die;
my \$a = <\$fh>;
close \$fh;
open(\$fh, '<', '$tmpfile2') or die;
my \$b = <\$fh>;
close \$fh;
chomp \$a; chomp \$b;
print "\$a \$b\n";
PERL
}

# --- Test 10: pipe + syswrite + readline roundtrip ---
{
    test_io('pipe: syswrite then readline', <<'PERL');
my ($in, $out);
pipe $in, $out;
syswrite $out, "once\n";
my $line = readline $in;
print $line;
PERL
}

# --- Test 11: pipe + .= append of readline result ---
{
    test_io('pipe: $line .= readline', <<'PERL');
my $line = 'ascii';
my ($in, $out);
pipe $in, $out;
syswrite $out, "...\n";
$line .= readline $in;
print $line;
PERL
}

# --- Test 12: alarm fires $SIG{ALRM} and interrupts a blocking readline ---
# The idiom's contract (perlfunc alarm): the handler's die LEAVES the read and
# the eval, $@ is the die, nothing after the read in the eval runs.  s543l
# (#2260 / #5380, the ruling of 2026-11-24): this row used to print the
# TARGET (`line=$line`) and passed only because the die was SWALLOWED (the
# read went on, undef printed like perl's ""); it now asserts the control
# flow and $@, and the target's half is the canary row 12b below (#5383).
{
    test_io('alarm interrupts blocking readline via $SIG{ALRM}', <<'PERL');
my ($in, $out);
pipe $in, $out;
my $timed_out = 0;
my $after = 0;
my $line = 'untouched';
eval {
    local $SIG{ALRM} = sub { $timed_out = 1; die "abort\n" };
    alarm 1;
    $line = readline $in;   # blocks forever; SIGALRM aborts it
    $after = 1;
    alarm 0;
};
print "timed_out=$timed_out after=$after err=$@";
print "alarm-left=", alarm(0), "\n";
PERL
}

# --- Test 12b: CANARY (#5383, rare) -- the read's TARGET after the timeout ---
# perl's pp_readline has set the target to "" before the handler's die, so
# perl prints `line=[]`; PCL never reaches the assignment and the target
# keeps its old value.  This row asserts TODAY's answer: it FAILS the day the
# target half is fixed (option (c) of #2260: a readline that knows its
# target) -- then put `line=` back into row 12 and delete this row.
{
    my $code = <<'PERL';
my ($in, $out);
pipe $in, $out;
my $line = 'untouched';
eval { local $SIG{ALRM} = sub { die "abort\n" }; alarm 1; $line = readline $in; alarm 0 };
print "line=[$line]\n";
PERL
    is(run_cl($code), "line=[untouched]\n", 'CANARY #5383: a timed-out readline leaves its target as it was (perl: line=[])');
}

# --- Test 13: system() sets $? to the child's wait status ---
# Differential vs. real perl.  $? packs the exit code in the high byte
# ($? >> 8) and the signal in the low byte.  (Not exercised elsewhere as a
# runtime test — magic-vars-01.t only checks $? string interpolation; magic.t's
# own $? rows shell out to a './perl' that doesn't exist outside Perl's tree.)
{
    test_io('system() exit code is reported via $? >> 8', <<'PERL');
system("/bin/sh", "-c", "exit 0");
print "zero: ", ($? >> 8), " raw ", $?, "\n";
system("/bin/sh", "-c", "exit 3");
print "three: ", ($? >> 8), " raw ", $?, "\n";
system("/bin/sh", "-c", "exit 42");
print "fortytwo: ", ($? >> 8), "\n";
PERL
}

# --- Test 14: paren-form print/printf/say with a leading filehandle ---
# print($fh LIST) puts the filehandle *inside* the parens (no comma before
# the first argument).  Both the no-paren and paren forms must agree.
{
    test_io('paren-form print/printf/say(FH ...) routes to the filehandle', <<'PERL');
use feature "say";
my $buf = '';
open(my $fh, '>', \$buf) or die "open: $!";
print($fh "alpha\n");
printf($fh "n=%d\n", 7);
say($fh "omega");
close $fh;
print $buf;
PERL
}

# --- Test 15: in-memory scalar handle seek/tell, zero-fill, +< read+write ---
# Exercises the PerlIO ":scalar" position semantics: tell() after open, a
# forward seek that zero-fills with NUL, overwrite-in-place, SEEK_END append,
# and a "+<" handle that both reads and writes the same scalar.
{
    test_io('in-memory scalar: seek/tell, zero-fill, overwrite, +< read+write', <<'PERL');
use Fcntl qw(SEEK_SET SEEK_END);
my $foo;
open(my $w, '>', \$foo) or die "open: $!";
print "tell0=", tell($w), "\n";
seek($w, 5, SEEK_SET);
print $w "x";
printf "len=%d zerofill=%d\n", length($foo), ($foo =~ /^\0{5}x$/ ? 1 : 0);
seek($w, 0, SEEK_SET);
print $w "AB";                       # overwrite first two bytes in place
(my $shown = $foo) =~ s/\0/./g;
print "overwrite=[$shown]\n";
close $w;

my $rw = "hello world";
open(my $rwh, '+<', \$rw) or die "open: $!";
my $first = <$rwh>;                  # read the whole record
seek($rwh, 0, SEEK_END);
print $rwh "!";                      # append at end
print "readback=[$first] rw=[$rw]\n";
close $rwh;
PERL
}

# --- Test 16: read(FH, BUF, LEN [, OFFSET]) writes BUF and returns the count ---
# Regression: read() used to ignore its buffer and return the read STRING (so
# $n got "hello" and $buf stayed empty).  It must fill BUF in place, return the
# byte count, NUL-pad/append at a positive OFFSET, and report EBADF on an
# unopened handle.
{
    test_io('read fills buffer, returns count, honours OFFSET', <<'PERL');
my $path = "/tmp/pcl_read_test_$$.dat";
open(my $w, '>', $path) or die "open: $!";
print $w "abcdef";
close $w;

open(my $in, '<', $path) or die "open: $!";
my $buf = "";
my $n = read($in, $buf, 3);
print "n=$n buf=[$buf]\n";
# read 2 more at offset 5 — chars 0..2 kept, gap NUL-filled to offset 5
my $n2 = read($in, $buf, 2, 5);
(my $shown = $buf) =~ s/\0/./g;
print "n2=$n2 buf2=[$shown]\n";
close $in;
unlink $path;
PERL
}

# --- Test 17: print/say with no list argument default to $_ ---
# Regression: bare `print;` / `say;` / `print STDOUT;` used to emit nothing.
{
    test_io('print/say with no args default to $_', <<'PERL');
use feature "say";
$_ = "deefolt";
say;
say STDOUT;
print;
print "\n";
print STDOUT;
print "\n";
PERL
}

# --- Test 18: print/say to an unopened handle fails with EBADF, prints nothing ---
# Regression: an unresolved filehandle silently fell through to STDOUT (CL's
# (princ x nil) writes to *standard-output*).  Now it must set $!=EBADF and emit
# nothing.  Also: a string/scalar holding a handle NAME ('STDOUT') resolves.
{
    test_io('print to unopened handle = EBADF + no output; named handle resolves', <<'PERL');
use feature "say";
no warnings 'unopened';
$! = 0;
print NOPE "should-not-appear\n";
print "ebadf=", ($! ? "yes" : "no"), "\n";
my $h = "STDOUT";
print $h "via-string-handle\n";   # scalar holding a handle name
say {"STDOUT"} "via-block-string"; # block string handle
PERL
}

# --- Test 19: open(FH, ">-") / open(FH, "<-") use STDOUT/STDIN ---
# The magic filename "-" is a standard stream (Perl dups it), not a file named
# "-".  Previously PCL created a literal file called "-".
{
    test_io('open(FH, ">-") writes to STDOUT', <<'PERL');
open(FOO, ">-") or die "open: $!";
print FOO "to-stdout-via-dash\n";
open(my $bar, ">-") or die "open: $!";
print $bar "to-stdout-via-dash-lexical\n";
PERL
}

# --- Test 20: $/ = \N — fixed-length record mode ---
# Regression: get-input-record-separator returned nil (slurp) for a ref, so
# $/ = \N read the whole file instead of N-char records.
{
    test_io('$/ = \N reads fixed-length records', <<'PERL');
open(my $w, '>', "/tmp/pcl_rec_$$.dat") or die; print $w "abcdefgh"; close $w;
open(my $in, '<', "/tmp/pcl_rec_$$.dat") or die;
local $/ = \3;
my @recs;
while (my $r = <$in>) { push @recs, $r; }
print "n=", scalar(@recs), " recs=", join('|', @recs), "\n";
close $in;
unlink "/tmp/pcl_rec_$$.dat";
PERL
}

# --- Test 21: paragraph mode keeps the file's final newline state ---
# Regression: paragraph mode ($/ = "") always appended a trailing \n at EOF,
# inventing one for a file whose last line had none.
{
    test_io('paragraph mode does not invent a trailing newline at EOF', <<'PERL');
open(my $w, '>', "/tmp/pcl_para_$$.dat") or die;
print $w "a1\na2\n\nb1\nb2";   # last record "b1\nb2" has NO trailing newline
close $w;
open(my $in, '<', "/tmp/pcl_para_$$.dat") or die;
local $/ = "";
while (my $r = <$in>) {
    (my $s = $r) =~ s/\n/N/g;
    print "rec=[$s] len=", length($r), "\n";
}
close $in;
unlink "/tmp/pcl_para_$$.dat";
PERL
}

# --- Test 21b (#3832): `local $/;` is SLURP mode, never paragraph mode ---
# Regression: `local $/;` binds a fresh EMPTY box, and get-input-record-
# separator read its NIL value as "" -- PARAGRAPH mode -- so the slurp idiom
# split a file at its blank lines (TestML::Tiny read 185 of 397 characters;
# YAML-Tiny's tml tests ran no rows).  `local $/ = undef` was right.
{
    test_io('local $/ with no value slurps a file that has blank lines (#3832)', <<'PERL');
open(my $w, '>', "/tmp/pcl_slurp_$$.dat") or die;
print $w "a\n\nb\n\nc\n";
close $w;
sub slurp { open my $fh, "<", $_[0] or die; local $/; <$fh> }
my @l = slurp("/tmp/pcl_slurp_$$.dat");
my $s = slurp("/tmp/pcl_slurp_$$.dat");
open(my $in, '<', "/tmp/pcl_slurp_$$.dat") or die;
my @d = do { local $/; <$in> };
print scalar(@l), " ", length($s), " ", scalar(@d), " ", (defined $/ ? "rs-restored" : "rs-LEAKED"), "\n";
unlink "/tmp/pcl_slurp_$$.dat";
PERL
}

# --- Test 21c (#660): slurp mode at END OF FILE answers "" ONCE per handle ---
# perl's IOf_NOLINE: a scalar-context `<$fh>` with $/ undef on a handle that
# has answered no record since its OPEN is the defined empty string; a repeat
# read, a handle that answered a line, a list-context read and a read failure
# are undef / the empty list; a seek does not reset it, a reopen or a dup does;
# <> opens each @ARGV file, so an empty one in the middle is "" once.
# PCL answered undef for the first read (Path-Tiny's ->slurp died "Error read").
{
    test_io('slurp at EOF: "" once per handle, seek keeps it, open / dup / <> file reset it (#660)', <<'PERL');
my $d = "/tmp/pcl_660_$$"; mkdir $d or die;
sub mk { my ($n, $c) = @_; open my $o, ">", "$d/$n" or die; print $o $c; close $o; "$d/$n" }
my $e = mk("e", ""); my $f = mk("f", "ab\ncd\n");
sub sh { print $_[0], "=", (defined $_[1] ? "def" . length($_[1]) : "undef"), " " }
{ local $/; open my $h, "<", $e or die; sh("e1", scalar <$h>); sh("e2", scalar <$h>); print "dot=$. ";
  seek($h, 0, 0); sh("seek", scalar <$h>); }
{ local $/; open my $h, "<", $f or die; sh("f1", scalar <$h>); sh("f2", scalar <$h>); }
{ open my $h, "<", $f or die; my $l = <$h>; local $/; sh("line+slurp", scalar <$h>); sh("again", scalar <$h>); }
{ local $/; open my $h, "<", $e or die; my @l = <$h>; print "list=", scalar(@l), " "; sh("then", scalar <$h>); }
{ local $/; open my $h, "<", $e or die; my $b; read($h, $b, 9); getc($h); eof($h); sh("after-read-getc-eof", scalar <$h>); }
{ local $/; open my $h, "<", $e or die; my $t = eof($h); $. = 0; sh("dot-assigned", scalar <$h>); }
{ local $/; open my $s, "<", $f or die; my $x = <$s>; open(my $u, "<&=" . fileno($s)) or die; sh("fdopen", scalar <$u>); }
{ local $/; my $str = ""; open my $m, "<", \$str or die; sh("mem", scalar <$m>); sh("mem2", scalar <$m>); }
{ local $/; open my $h, "<", $e or die; my $c = 0; while (<$h>) { last if ++$c > 3 } print "while=$c "; }
{ local $/; open my $h, "<", "." or die; sh("dir", scalar <$h>); }
print "\n";
{ local $/; local @ARGV = ($f, $e, $f); my @g; while (<>) { push @g, length($_) . ":$." } print "argv: @g\n"; }
{ local $/; local @ARGV = ($e, $e); my @l = <>; print "argv-list: ", scalar(@l), "\n"; }
system("rm", "-rf", $d);
PERL
}

# --- Test 21d (#660): the same rule on PIPES, and the locked-append shape ---
# A pipe is a handle like any other: an empty child's output (exited or not),
# `read` to EOF then a slurp, an empty `pipe()` are "" once, then undef; a
# slurp loop ends; a child still running is waited for.  Then Path::Tiny's
# locked append written out (sysopen + flock + truncate + print + close) and an
# empty file's slurp.  Every lock is NON-blocking: a held lock reports instead
# of hanging the row (the s539 review's ask -- the Path-Tiny input_output hang
# was a lock held by a RETURNED handle, #2006 PART 2, not a pipe read).
{
    test_io('slurp at EOF on pipes + the locked-append shape (#660)', <<'PERL');
use Fcntl qw(:flock O_WRONLY O_CREAT);
sub sh { print $_[0], "=", (defined $_[1] ? "'$_[1]'" : "undef"), " " }
{ local $/; open my $p, "-|", "true" or die; sleep 1; sh("empty", scalar <$p>); sh("again", scalar <$p>); close $p }
{ local $/; open my $p, "-|", "printf x; sleep 1; printf y" or die; sh("running", scalar <$p>); sh("again", scalar <$p>); close $p }
{ local $/; open my $p, "-|", "printf 'l1\\nl2\\n'" or die; my @l = <$p>; print "list=", scalar(@l), " "; close $p }
{ local $/; open my $p, "-|", "true" or die; my @l = <$p>; print "elist=", scalar(@l), " "; close $p }
{ open my $p, "-|", "printf abc" or die; my $b = ""; 1 while read($p, $b, 2, length $b); local $/;
  sh("read", $b); sh("then", scalar <$p>); sh("again", scalar <$p>); close $p }
{ local $/; open my $p, "-|", "true" or die; my $k = 0; while (defined(my $x = <$p>)) { last if ++$k > 3 } print "loop=$k "; close $p }
{ local $/; pipe(my $r, my $w) or die; close $w; sh("pipe()", scalar <$r>); sh("again", scalar <$r>); close $r }
print "\n";
my $f = "/tmp/pcl_660p_$$";
sub app { my ($trunc, @d) = @_; my $fh;
  if ($trunc) { sysopen($fh, $f, O_WRONLY | O_CREAT) or die } else { open $fh, ">>", $f or die }
  flock($fh, LOCK_EX | LOCK_NB) or return "EX-HELD"; truncate($fh, 0) if $trunc; print {$fh} @d; close $fh; "ok" }
sub slurp { open my $fh, "<", $f or die; flock($fh, LOCK_SH | LOCK_NB) or return "SH-HELD"; local $/; scalar <$fh> }
print "app=", app(0, "L1\n", "L2\n"), " "; sh("slurp", length slurp());
print "trunc=", app(1, "T\n"), " "; sh("slurp", slurp());
print "empty=", app(1), " "; sh("slurp", slurp()); print "\n";
unlink $f;
PERL
}

# --- Test 22: glob filehandle aliasing (*FH = $glob) ---
# Regression: p-glob-copy copied CODE/SCALAR/ARRAY/HASH slots but not the IO
# (filehandle) slot, so `*FH = shift` (a passed *HANDLE glob) then <FH> read
# nothing.  Used by base/rs.t's test_string/test_record helpers.
{
    test_io('glob assignment aliases the filehandle (*FH = $glob)', <<'PERL');
open(SRC, '>', "/tmp/pcl_glob_$$.dat") or die;
print SRC "line1\nline2\nline3\n";
close SRC;
open(SRC, '<', "/tmp/pcl_glob_$$.dat") or die;
sub read_two { *FH = shift; my $a = <FH>; my $b = <FH>; return "$a$b"; }
print "got: ", read_two(*SRC);
close SRC;
unlink "/tmp/pcl_glob_$$.dat";
PERL
}

# --- Test 23: symbolic filehandle — open($scalar) where $scalar holds a NAME ---
# `$TST = "TST"; open($TST, ...)` opens the *named* glob (*TST) and leaves $TST
# holding the string — it does NOT autovivify a lexical handle.  Both the
# bareword form (<TST>, eof(TST)) and the scalar form (<$TST>) reach the handle.
# (tell.t / old-style perl idiom.)
{
    test_io('open($s) with $s holding a NAME opens the symbolic glob', <<'PERL');
my $path = "/tmp/pcl_sym_$$.dat";
open(my $w, '>', $path) or die; print $w "aaa\nbbb\n"; close $w;
$TST = "TST";
open($TST, '<', $path) or die "open: $!";
print "still-string=", ($TST eq "TST" ? 1 : 0), "\n";
print "eof-fresh=", (eof(TST) ? 1 : 0), "\n";        # 0 — file is non-empty
my $l1 = <TST>;                                       # via bareword
my $l2 = <$TST>;                                      # via the scalar name
print "l1=$l1l2=$l2";
print "eof-end=", (eof(TST) ? 1 : 0), "\n";          # 1 — both lines consumed
close TST;
unlink $path;
PERL
}

# --- Test 24: argument-less eof tests the LAST filehandle read ---
# Bare `eof` (and `eof` inside `while (<FH>)`) refers to the last file read, not
# STDIN.  Regression: %p-eof-impl used *standard-input* for the no-arg form.
{
    test_io('argument-less eof tests the last handle read', <<'PERL');
my $path = "/tmp/pcl_eof_$$.dat";
open(my $w, '>', $path) or die; print $w "x\ny\nz\n"; close $w;
open(IN, '<', $path) or die;
my $n = 0;
while (<IN>) { $n++ if eof; }    # eof (no arg) = eof(IN)
print "eofs-seen=$n\n";          # exactly 1, on the last line
close IN;
unlink $path;
PERL
}

# --- Test 25: bareword FH whose open went through the scalar form still reads ---
# Mixed/lower-case names round-trip: open($h="Log123", ...) then <Log123> must
# resolve the SAME handle (the funcall-wrapped bareword case-recovery in
# %p-fh-arg).
{
    test_io('symbolic-open then bareword read agree on the handle name', <<'PERL');
my $path = "/tmp/pcl_name_$$.dat";
open(my $w, '>', $path) or die; print $w "one\ntwo\n"; close $w;
my $h = "Log123";
open($h, '<', $path) or die "open: $!";
print "a=", scalar(<Log123>);
print "b=", scalar(<Log123>);
close Log123;
unlink $path;
PERL
}

# --- Test 26: umask round-trips and returns the previous mask ---
{
    test_io('umask sets and returns the previous mask', <<'PERL');
my $old = umask(0022);
printf "set=%04o prev_is_num=%d cur=%04o\n", umask(), ($old =~ /^\d+$/ ? 1 : 0), umask();
umask($old);
PERL
}

# --- Test 27: link / symlink / readlink ---
{
    test_io('link, symlink and readlink', <<'PERL');
my $f = "/tmp/pcl_lnk_$$"; my $hard = "$f.hard"; my $sym = "$f.sym";
open(my $w, '>', $f) or die; print $w "data\n"; close $w;
print "link=",    (link($f, $hard)    ? 1 : 0), "\n";
print "symlink=", (symlink($f, $sym)  ? 1 : 0), "\n";
# Compare to $f (not the raw path) — the path embeds $$, which differs between
# the perl and pcl processes the harness runs.
print "readlink-ok=", (readlink($sym) eq $f ? 1 : 0), "\n";
print "hard-content=", do { open(my $r, '<', $hard); my $l = <$r>; close $r; $l };
unlink $f, $hard, $sym;
PERL
}

# --- Test 28: stat reports real fields (size, Unix-epoch atime/mtime) ---
# Regression: stat used CL's 1900-epoch file-write-date for both atime and
# mtime (off by 2208988800 and identical), and stubbed inode/size/mode.
{
    test_io('stat returns real size + Unix-epoch atime/mtime after utime', <<'PERL');
my $f = "/tmp/pcl_stat_$$";
open(my $w, '>', $f) or die; print $w "hello"; close $w;
utime(500000001, 500000002, $f);
my @s = stat($f);
printf "size=%d atime=%d mtime=%d ino_nonzero=%d nlink=%d\n",
       $s[7], $s[8], $s[9], ($s[1] ? 1 : 0), $s[3];
# a filehandle stats the same open file
open(my $r, '<', $f) or die; my @h = stat($r); close $r;
print "fh_size=$h[7]\n";
unlink $f;
PERL
}

# --- Test 29: truncate by name and by filehandle; bareword no path fallback ---
# A bareword filehandle that is not open must FAIL rather than truncate a file
# named after the bareword.
{
    test_io('truncate(name) and truncate($fh) shrink the file', <<'PERL');
my $f = "/tmp/pcl_trunc_$$";
open(my $w, '>', $f) or die; print $w "x" x 200; close $w;
truncate($f, 5);
print "by_name=", -s $f, "\n";
open(my $rw, '+<', $f) or die; truncate($rw, 2); close $rw;
print "by_fh=", -s $f, "\n";
unlink $f;
PERL
}

# --- Test 30: $. is the line counter of the LAST-ACCESSED filehandle ---
# Perl's $. is not a global counter: it tracks IoLINES of whichever handle was
# last read/tell/seek/eof'd, and `local $.` saves/restores that association.
{
    test_io('$. tracks last-accessed handle; local $. saves/restores it', <<'PERL');
my $f = "/tmp/pcl_dot_$$";
open(my $w, '>', $f) or die; print $w "1\n2\n3\n4\n5\n"; close $w;
open(my $A, '<', $f) or die;
open(my $B, '<', $f) or die;
scalar <$A>; scalar <$A>;             # $A at line 2
print "A=$.\n";                       # 2 (A is current)
scalar <$B>;                          # $B at line 1
print "B=$.\n";                       # 1 (B is current now)
{
    local $.;
    print "loc_before=$.\n";          # still B's count (1) — B stays current
    $. = 41; scalar <$B>;             # B -> 42
    print "loc_after=$.\n";           # 42
}
# local $. restores only the CURRENT-HANDLE pointer, not the line counter, so
# B's counter (42) persists; B was current at exit, so $. still reads 42.
print "restored=$.\n";                # 42
tell $A;                              # make A current again without reading
print "A_again=$.\n";                 # 2
close $A; close $B; unlink $f;
PERL
}

# --- Test 30b (#3518, s521d): with NO handle current, $. is its own SV --
# an assignment is kept and read back (IO::Uncompress::Base sets $. after a
# read() that makes no handle current); `local $.` restores it.
{
    test_io('$. keeps an assigned value while no handle is current (#3518)', <<'PERL');
package F; sub g { $. = ++$main::n } package main; F->g for 1..3;
print "$.\n"; $. = 7; print "$.\n";
{ local $. = 9; print "$.\n"; } print "$.\n";
{ local $.; $. = 11; print "$.\n"; } print "$.\n";
PERL
}

# --- Test 31: lower/mixed-case bareword filehandle (print foo LIST) ---
# Perl allows any-case bareword handles via open(foo,...).  PCL previously only
# recognised ALL-CAPS barewords after print/say, so `print foo "..."` parse-errored.
{
    test_io('lowercase bareword filehandle: open(foo,...); print foo LIST', <<'PERL');
my $f = "/tmp/pcl_bareword_$$";
open(foo, '>', $f) or die;
print foo "line1\n";
say foo "line2";
close(foo);
open(foo, '<', $f) or die;
print while <foo>;
close(foo);
unlink $f;
PERL
}

# --- Test 32: symbolic filehandle from a scalar holding a name ---
# `$TST = 'TST'; open($TST, ...)` opens the NAMED glob (*TST), leaving $TST
# holding the string.  Both the bareword form (<TST>/eof(TST)) and the scalar
# form (<$TST>/eof($TST)) must resolve the SAME handle, so eof state is shared.
# Previously the in-memory open branch autovivified a lexical handle into the
# box, so eof(TST) saw a different (empty→eof) handle than eof($TST).
{
    test_io('symbolic filehandle: $TST="TST"; open($TST,...) shares state', <<'PERL');
my $data = "line1\nline2\nline3\n";
$TST = 'TST';
open($TST, '<', \$data) or die "open: $!";
my $first = <$TST>;         # scalar-form read
print "first=[$first]";
seek(TST, 0, 1);            # bareword seek, SEEK_CUR +0 (mid-file)
print "eof_bareword=", (eof(TST)  ? 1 : 0), "\n";   # 0
print "eof_scalar=",   (eof($TST) ? 1 : 0), "\n";   # 0
my $second = <TST>;         # bareword read continues from same position
print "second=[$second]";
close(TST);
PERL
}

# --- Test 33: fdopen of a CLOSED descriptor fails EBADF (task #358) ---
# perl's `open FH, "<&=N"` fails with EBADF when fd N is not open.  PCL used to
# hand back a stream on the dead descriptor, whose first read then retried
# EBADF forever — a SPIN, not an error.  That is also why t/run/cloexec.t hung
# under a PCL child (#346): the file exists to have the child open an fd it was
# deliberately NOT given.  The numeric errno is compared, not its text.
{
    my $tmpfile = make_temp_data_file("alpha\n", "beta\n");
    test_io('fdopen a closed fd fails EBADF, does not hang', <<"PERL");
open(my \$f, '<', '$tmpfile') or die "open: \$!";
my \$n = fileno(\$f);
close \$f;
my \$ok = open(my \$g, "<&=\$n");
print \$ok ? "opened\n" : "failed errno=" . (0 + \$!) . "\n";
my \$ok2 = open(my \$h, ">&=\$n");
print \$ok2 ? "opened2\n" : "failed2 errno=" . (0 + \$!) . "\n";
PERL
}

# --- Test 34: fdopen of a LIVE descriptor still works (the inverse guard) ---
{
    my $tmpfile = make_temp_data_file("alpha\n", "beta\n");
    test_io('fdopen a live fd still reads through it', <<"PERL");
open(my \$f, '<', '$tmpfile') or die "open: \$!";
my \$n = fileno(\$f);
open(my \$g, "<&=\$n") or die "dup: \$!";
my \$line = <\$g>;
print "got=[\$line]";
close \$g;
PERL
}

# --- Tests 35-40: sysopen (task #730) ---------------------------------------
# `sysopen FH, PATH, FLAGS [, PERMS]` is perl's raw open(2): the mode is an O_*
# bitmask, not a mode string.  It was ABSENT, so the bareword lowered to an
# ordinary sub call and died "Undefined subroutine &Pkg::sysopen" — which is
# what File::Temp's DEFAULT `tempfile()` runs into (row 40 is that end-to-end
# check, and it is why the row exists here rather than only in a shim test).
# Every row is compared against perl by test_io, so the O_* numbers, the umask
# interaction and the errno all come from perl, not from this file.

# 35: create + write + read back, with explicit PERMS (the mode bits land).
{
    test_io('sysopen: O_WRONLY|O_CREAT|O_TRUNC writes, PERMS 0600 lands', <<'PERL');
use Fcntl;
my $f = "/tmp/pcl-fileio02-sysopen-a-$$.tmp";
unlink $f;
my $ok = sysopen(my $fh, $f, O_WRONLY|O_CREAT|O_TRUNC, 0600);
print "ok=", ($ok ? 1 : 0), "\n";
print $fh "hello\n";
close $fh;
open(my $r, '<', $f) or die "reopen: $!";
print "read=", scalar(<$r>);
close $r;
my @st = stat($f);
printf "mode=%04o\n", $st[2] & 07777;
unlink $f;
PERL
}

# 36: BAREWORD handle — the same first-argument slot `open` registers.
{
    test_io('sysopen: bareword handle, O_RDONLY', <<'PERL');
use Fcntl;
my $f = "/tmp/pcl-fileio02-sysopen-b-$$.tmp";
open(my $w, '>', $f) or die; print $w "bee\n"; close $w;
my $ok = sysopen(SYSBW, $f, O_RDONLY);
print "ok=", ($ok ? 1 : 0), " got=", scalar(<SYSBW>);
close SYSBW;
unlink $f;
PERL
}

# 37: O_APPEND does not truncate.
{
    test_io('sysopen: O_APPEND appends', <<'PERL');
use Fcntl;
my $f = "/tmp/pcl-fileio02-sysopen-c-$$.tmp";
open(my $w, '>', $f) or die; print $w "one\n"; close $w;
sysopen(my $fh, $f, O_WRONLY|O_APPEND) or die "sysopen: $!";
print $fh "two\n";
close $fh;
open(my $r, '<', $f) or die; my @l = <$r>; close $r;
print "lines=", scalar(@l), " [", join('|', map { my $x = $_; chomp $x; $x } @l), "]\n";
unlink $f;
PERL
}

# 38: the FAILURE contract — false, and $! is the syscall's errno.
{
    test_io('sysopen: O_CREAT|O_EXCL on an existing file is false, $! = EEXIST', <<'PERL');
use Fcntl;
my $f = "/tmp/pcl-fileio02-sysopen-d-$$.tmp";
open(my $w, '>', $f) or die; close $w;
my $ok = sysopen(my $fh, $f, O_WRONLY|O_CREAT|O_EXCL, 0600);
print "defined=", (defined $ok ? 1 : 0), " errno=", ($! + 0), "\n";
my $ok2 = sysopen(my $g, "/tmp/pcl-fileio02-sysopen-nope-$$/x", O_RDONLY);
print "defined2=", (defined $ok2 ? 1 : 0), " errno2=", ($! + 0), "\n";
unlink $f;
PERL
}

# 39: O_RDWR is ONE handle read and written through.
{
    test_io('sysopen: O_RDWR round-trips through one handle', <<'PERL');
use Fcntl;
my $f = "/tmp/pcl-fileio02-sysopen-e-$$.tmp";
unlink $f;
sysopen(my $fh, $f, O_RDWR|O_CREAT, 0644) or die "sysopen: $!";
print $fh "abc\n";
seek($fh, 0, 0);
print "back=", scalar(<$fh>);
close $fh;
unlink $f;
PERL
}

# 40: what #730 was filed FOR — File::Temp's default tempfile() needs sysopen.
{
    test_io('sysopen: File::Temp tempfile() (the DEFAULT, OPEN => 1) works', <<'PERL');
use File::Temp qw(tempfile);
my ($fh, $f) = tempfile();
print "named=", (defined $f && length $f ? 1 : 0), "\n";
print $fh "tmp\n";
close $fh;
open(my $r, '<', $f) or die "reopen: $!";
print "content=", scalar(<$r>);
close $r;
print "exists=", (-e $f ? 1 : 0), "\n";
unlink $f;
PERL
}

# 41-43: #2006 (a) — an `open` into a handle that ALREADY HOLDS AN OPEN STREAM
# closes it first.  `open(FH, ">", $f); print FH "x"; open(FH, "<", $f); <FH>`
# read NOTHING: the second open replaced the handle's value and the first
# stream's buffer was never flushed.  `%p-close-previous-stream` runs from the
# two points perl's ORDER distinguishes — the top of the open (so a FAILED
# reopen has still flushed and closed the old stream) and `%p-install-fh` (so
# socket / accept / pipe follow it too).  `$?` is SAVED AND RESTORED across it,
# which is perl's answer and not the obvious one: an EXPLICIT `close` of a
# fork-pipe publishes the child's status, an IMPLICIT one leaves `$?` alone
# (probed 5.40.3).  Half (b) — closing a lexical handle at SCOPE exit — is a
# separate design item and is deliberately not touched here.
test_io('#2006(a): re-open flushes and closes the previous stream', <<'PERL');
my $f = "/tmp/pcl-t-reopen-$$";
open(FH, ">", $f) or die; print FH "bareword"; open(FH, "<", $f) or die;
my $got = <FH>; close FH; print "1 [", ($got // ""), "]\n";
open(my $h, ">", $f) or die; print $h "lexical"; open($h, "<", $f) or die;
my $g = <$h>; close $h; print "2 [", ($g // ""), "]\n";
open(my $a, ">", $f) or die; print $a "one\n"; open($a, ">>", $f) or die;
print $a "two\n"; open($a, "<", $f) or die; my @l = <$a>; close $a;
print "3 ", scalar(@l), "\n";
unlink $f;
PERL

test_io('#2006(a): a FAILED re-open has still closed the old stream', <<'PERL');
my $f = "/tmp/pcl-t-reopen2-$$";
open(my $r, ">", $f) or die; print $r "gone";
my $ok = open($r, "<", "/nonexistent-dir-xyz/file");
print "1 ", ($ok ? "opened" : "failed"), " size=", (-s $f), "\n";
unlink $f;
PERL

# #630 (closed s543c; fixed by the #2006(a) close-first rule above, verified on
# 7ea827a6): the HANDLE after a failed re-open -- perl closed it first, so
# fileno is undef and a read gets nothing; PCL used to keep the OLD stream
# bound and readable.  Lexical and bareword, plus a dup that fails.
test_io('#630: a FAILED re-open leaves the handle closed, not reading the old file', <<'PERL');
my $f = "/tmp/pcl-t-reopen630-$$";
open(my $o, ">", $f) or die; print $o "old line\n"; close $o;
open(my $k, "<", $f) or die;
my $r = open($k, "<", "/nonexistent-dir-xyz/file");
my $l = <$k>;
print "1 ret=", (defined $r ? $r : "undef"), " fileno=", (defined fileno($k) ? "def" : "undef"),
      " read=", (defined $l ? "line" : "undef"), "\n";
open(F, "<", $f) or die; open(F, "<", "/nonexistent-dir-xyz/file");
print "2 fileno=", (defined fileno(F) ? "def" : "undef"), " read=", (defined(scalar <F>) ? "line" : "undef"), "\n";
my $keep; open($keep, "<", $f) or die; open($keep, "<&NOSUCH");
print "3 fileno=", (defined fileno($keep) ? "def" : "undef"), "\n";
unlink $f;
PERL

# #1420 (closed s543c; fixed by an unknown earlier change, verified on
# 64353611): the INLINE-`my` spelling of a dup open -- `open(my $d, "<&", $a)`
# -- read an unrenamed `$a` (the package variable), so the dup failed and
# `"<&="` died.  Pl/t/handle-place-01.t pre-declares its dup target on purpose.
test_io('#1420: an inline-my dup open keeps its SOURCE (<&, <& fileno, <&=)', <<'PERL');
my $f = "/tmp/pcl-t-dup1420-$$";
open(my $o, ">", $f) or die; print $o "one\ntwo\n"; close $o;
open(my $a, "<", $f) or die;
my $ok = open(my $d2, "<&", $a); print "1 ", ($ok ? "ok" : "fail"), "\n";
my $ok3 = eval { open(my $d3, "<&", fileno($a)) }; print "2 ", ($ok3 ? "ok" : "fail"), "\n";
my $ok4 = eval { open(my $d4, "<&=", $a) }; print "3 ", ($ok4 ? "ok" : "fail"), "\n";
my $l = <$d2>; print "4 ", (defined $l ? $l : "undef\n");
close $a; unlink $f;
PERL

test_io('#2006(a) negatives: a dup SOURCE stays open; a loop of opens is unaffected', <<'PERL');
my $f = "/tmp/pcl-t-reopen3-$$";
open(my $s, ">", $f) or die; print $s "dup-src\n";
open(my $d, ">&", $s) or die; print $d "dup-wrote\n"; close $d; close $s;
open(my $rd, "<", $f) or die; my @dl = <$rd>; close $rd;
print "1 ", scalar(@dl), "\n";
open(my $t, ">", $f) or die; close $t;
for my $i (1 .. 3) { open(my $w, ">>", $f) or die; print $w "line $i\n"; close $w }
open(my $u, "<", $f) or die; my @ul = <$u>; close $u; print "2 ", scalar(@ul), "\n";
opendir(my $dh, "/tmp") or die; my $e1 = readdir($dh);
opendir($dh, "/") or die; my @root = readdir($dh); closedir($dh);
print "3 ", (scalar(@root) > 2 ? "ok" : "BAD"), "\n";
unlink $f;
PERL
# ── s492c, task #2081: `flock` did not exist ──────────────────────────────
# lib/Fcntl.pm exported the LOCK_* constants and the runtime's prototype table
# listed `flock (*$)`, but there was no p-flock, so every lock file, pid file
# and append-to-a-shared-log died "Undefined subroutine &main::flock called".
# sb-posix HAS the symbol and never defines the function, so the route is the
# C entry point -- flock(2) on Linux and macOS alike, with the same operation
# bits, so lib/Fcntl.pm's constants travel unchanged.  Expectations probed
# against perl 5.40.3 (scratch probe flock1.pl).
is(run_cl(<<'PERL'), "locked unlocked shared upgraded\nchild blocked\nfalse\nsh-on-read\n",
use strict; use warnings;
use Fcntl qw(:flock);
$| = 1;
my $path = "/tmp/pcl-flock-guard-$$";
open(my $fh, ">", $path) or die "open: $!";
print +(flock($fh, LOCK_EX) ? "locked" : "FAILED"), " ",
      (flock($fh, LOCK_UN) ? "unlocked" : "FAILED"), " ",
      (flock($fh, LOCK_SH) ? "shared" : "FAILED"), " ",
      (flock($fh, LOCK_EX | LOCK_NB) ? "upgraded" : "nb-failed"), "\n";
my $pid = fork();
if (!$pid) {
    open(my $c, ">>", $path) or die;
    print "child ", (flock($c, LOCK_EX | LOCK_NB) ? "GOT-IT" : "blocked"), "\n";
    close $c;
    exit 0;
}
waitpid($pid, 0);
flock($fh, LOCK_UN);
close $fh;
print +(flock($fh, LOCK_EX) ? "SILENT-SUCCESS" : "false"), "\n";
open(my $g, "<", $path) or die;
print +(flock($g, LOCK_SH) ? "sh-on-read" : "FAILED"), "\n";
close $g;
unlink $path;
PERL
   '#2081: flock locks, unlocks, blocks a contending process, and answers '
 . 'FALSE (never a silent success) on a closed handle');

# #3451 (s543n): `utime ATIME, MTIME, LIST` takes a FILEHANDLE in the list --
# a lexical, a glob, a glob ref -- as perl's futimes on its descriptor; PCL
# stringified the handle into a file name nothing had and answered 0.  The
# times are set through the path the handle was opened on (a closed handle is
# EBADF; buffered output written later still moves the time, as in perl).
# Expected = perl at test time.
test_io('#3451: utime on a filehandle sets its file\'s times', <<'PERL');
my $d = "/tmp/pcl_utime_fh_$$"; mkdir $d;
open my $fh, '>', "$d/a" or die;
print "01 ", utime(10, 20, $fh), " ", (stat "$d/a")[9], "\n";
open(FH, '>', "$d/b") or die; print "02 glob ", utime(50, 60, *FH), " ", (stat "$d/b")[9], "\n";
print "03 globref ", utime(70, 80, \*FH), " ", (stat "$d/b")[9], "\n";
print "04 mixed ", utime(90, 100, $fh, "$d/b", "$d/none"), " ", (stat "$d/a")[9], " ", (stat "$d/b")[9], "\n";
close $fh; $! = 0; print "05 closed ", utime(1, 2, $fh), " err=", ($!+0), "\n";
open my $w, '>', "$d/f" or die; print $w "data\n"; utime(7, 8, $w); close $w; print "06 moved=", ((stat "$d/f")[9] > 100 ? 1 : 0), "\n";
close FH; unlink glob("$d/*"); rmdir $d;
PERL

# #5760 (s556o): utime answers the number of files it CHANGED and sets $! for the
# others; without times it counted every name, so `utime(...) or die' never died
# and the touch idiom never made its file.  Expected = perl at test time.
test_io('#5760: utime counts the files it changed; `or die` runs; touch makes the file', <<'PERL');
my $d = "/tmp/pcl_utime_count_$$"; mkdir $d; chdir $d or die; for (qw(f g)) { open my $o, '>', $_ or die }
sub row { print "$_[0] r=$_[1] e=", $! + 0, "\n"; $! = 0 } $! = 0;
row('missing', utime(undef, undef, 'no')); row('one of two', utime(undef, undef, 'f', 'no')); row('missing first', utime(undef, undef, 'no', 'f', 'g'));
row('times', utime(5, 6, 'no', 'f')); row('notdir', utime(undef, undef, 'f/x')); row('empty name', utime(undef, undef, '')); row('no files', utime(undef, undef));
symlink 'nowhere', 'dang'; $! = 0; row('dangling', utime(undef, undef, 'dang')); row('ref', (\&CORE::utime)->(undef, undef, 'no', 'f'));
print eval { utime(undef, undef, 'no') or die "died\n"; 1 } ? "lived\n" : $@;
for my $f ('new') { utime(undef, undef, $f) or do { open my $o, '>>', $f or die } } print -e 'new' ? "made\n" : "not made\n";
chdir '/'; unlink glob("$d/*"); rmdir $d;
PERL

# #5760: only perl's OWN undef in BOTH times is "now"; any other undef is 0.
test_io('#5760: which undefined times of utime are "now" and which are 0', <<'PERL');
my $f = "/tmp/pcl_utime_undef_$$"; open my $o, '>', $f or die; close $o;
sub row { my ($n, $r) = @_; print "$n r=$r ", join('/', map { $_ > 1e9 ? 'now' : $_ } (stat $f)[8, 9]), "\n"; utime(77, 88, $f) } utime(77, 88, $f);
my ($x, $y, %o, @a); my %u = (a => undef); my @u = (undef, undef); sub u { return undef }
row('literal', utime(undef, undef, $f)); row('undef 9', utime(undef, 9, $f)); row('9 undef', utime(9, undef, $f)); row('variables', utime($x, $y, $f)); row('one variable', utime($x, undef, $f));
row('missing keys', utime($o{a}, $o{m}, $f)); row('missing elements', utime($a[0], $a[1], $f)); row('undef values', utime($u{a}, $u[0], $f)); row('array', utime(@u, $f)); row('sub', utime(u(), u(), $f));
sub opt { my ($n, $t) = @_; utime($t, $t, $n) } row('parameter', opt($f)); sub raw { my $t; utime($t, $t, $f) } row('lexical', raw());
sub all { utime(@_) } sub sh { utime(shift, shift, @_) } sub el { utime($_[0], $_[1], $_[2]) }
for my $s (\&all, \&sh, \&el, \&CORE::utime) { row('wrapped literal', $s->(undef, undef, $f)); row('wrapped variables', $s->($x, $y, $f)) }
row('?:', utime(@a ? 1 : undef, @a ? 1 : undef, $f)); row('list', utime((undef, undef), $f)); unlink $f;
PERL

# #5760: the wrappers hand their arguments on, so a literal undef is still "now".
test_io('#5760: autodie and Time::HiRes: utime(undef, undef, FILE) is now', <<'PERL');
use Time::HiRes (); my $f = "/tmp/pcl_utime_wrap_$$"; { open my $o, '>', $f or die } my ($x, $y);
sub row { my ($n, $r) = @_; print "$n r=$r ", join('/', map { $_ > 1e9 ? 'now' : $_ } (stat $f)[8, 9]), "\n"; CORE::utime(77, 88, $f) }
row('hires', Time::HiRes::utime(undef, undef, $f)); row('hires vars', Time::HiRes::utime($x, $y, $f)); row('hires missing', Time::HiRes::utime(undef, undef, "$f.no"));
{ use autodie qw(utime); no warnings; main::row('autodie', utime(undef, undef, $f)); print eval { utime(undef, undef, "$f.no"); 1 } ? "lived\n" : "died\n"; }
unlink $f;
PERL

# #7900 (s555b): the MODE left out is 0777, and the umask applies to it.
# Each umask is set by the row itself and the old one put back.
test_io('#7900: mkdir without a MODE makes 0777 & ~umask', <<'PERL');
my $old = umask 022; my $d = "/tmp/pcl_mkdir_mode_$$"; mkdir $d, 0755 or die;
for my $u (022, 002, 077, 0) {
  umask $u; my $p = sprintf "%s/%03o", $d, $u;
  mkdir "$p-a"; mkdir "$p-b", 0777; mkdir("$p-c", 0750); $_ = "$p-d"; mkdir;
  print join(" ", map { sprintf "%04o", (stat "$p-$_")[2] & 07777 } "a" .. "d"), "\n";
}
umask $old; rmdir $_ for glob("$d/*"); print rmdir($d), "\n";
PERL

# #7902 #5810 (s555b): a builtin's FAILURE is one value -- 0, undef or perl's
# false by the builtin (closed-set/builtins-returns.tsv) -- in list context too.
test_io('#7902 #5810: a failing file builtin answers its own ONE value, in scalar and list context', <<'PERL');
use Fcntl; my $d = "/tmp/pcl_fail_value_$$"; mkdir $d or die; chdir $d or die; $SIG{__WARN__} = sub { };
{ open my $o, ">", "f"; print $o "ab"; } open my $c, "<", "f"; close $c; open my $in, "<", "f"; my $n;
sub row { my ($l, $c) = @_; $! = 0; my $r = $c->(); my $e = $! + 0; my @r = $c->(); my %h = (k => $c->(), z => 1);
  print "$l ", defined $r ? "[$r]" : "undef", " $e ", scalar(@r), $h{z} // "U", "\n" }
row(mkdir => sub { mkdir "f" }); row(mkdir2 => sub { mkdir "no/x" }); row(rmdir => sub { rmdir "no" }); row(rename => sub { rename "no", "x" });
row(chdir => sub { chdir "no" }); { delete local @ENV{qw(HOME LOGDIR)}; row(chdir0 => sub { chdir }) } row(link => sub { link "no", "x" });
row(symlink => sub { symlink "a", "no/x" }); row(open => sub { open $n, "<", "no" }); row(open2 => sub { open $n, "no" });
row(layer => sub { open $n, "<:nosuch", "f" }); row(dup => sub { open $n, "<&", $c }); row(dupfd => sub { open $n, "<&=77" });
row(pipe => sub { open $n, "-|", "" }); row(mem => sub { open $n, "<:nosuch", \"x" }); row(sysopen => sub { sysopen $n, "no", O_RDONLY });
row(opendir => sub { opendir $n, "f" }); row(binmode => sub { binmode $c }); row(binmode2 => sub { binmode $in, ":nosuch" });
row(seek => sub { seek $c, 0, 0 }); row(seek2 => sub { seek $in, -5, 0 }); row(truncate => sub { truncate $c, 0 }); row(getc => sub { getc $c });
row(syswrite => sub { syswrite $c, "x" }); row(flock => sub { flock $c, 2 }); row(exec => sub { exec "/no/such" });
unlink "f"; chdir "/"; print rmdir($d), "\n";
PERL

# #7904 #7906 (s555b): what cannot be done on a handle says why in $!.
test_io('#7904 #7906: an I/O call on a handle that cannot do it sets $! (EBADF, EINVAL, ESPIPE, the errno of write(2))', <<'PERL');
my $f = "/tmp/pcl_fail_errno_$$"; open my $out, ">", $f or die; open my $in, "<", $f or die; open my $c, "<", $f; close $c;
opendir my $cd, "/" or die; closedir $cd; my $b; $SIG{PIPE} = "IGNORE"; $SIG{__WARN__} = sub { };
sub row { my ($l, $c) = @_; $! = 0; my $r = $c->(); print "$l ", defined $r ? "[$r]" : "undef", " ", $! + 0, "\n" }
row(syswrite => sub { syswrite $in, "x" }); row(sysread => sub { sysread $out, $b, 2 }); row(read => sub { read $out, $b, 2 });
row(readline => sub { scalar <$out> }); row(rlclosed => sub { scalar <$c> }); row(tell => sub { tell $c }); row(getc => sub { getc $c }); row(sysseek => sub { sysseek $c, 0, 0 });
row(sysseek2 => sub { sysseek $in, -5, 0 }); row(readdir => sub { scalar readdir $cd }); row(rewinddir => sub { rewinddir $cd });
row("whence $_" => do { my $n = $_; sub { seek $in, 0, $n } }), row("syswhence $_" => do { my $n = $_; sub { sysseek $in, 0, $n } }) for 9, -1, "2", undef; # 9 -1: #2941
pipe my $r, my $w; row(seek => sub { seek $r, 0, 0 }); row(seekcur => sub { seek $r, 1, 1 }); row(sysseek3 => sub { sysseek $r, 0, 0 });
close $r; row(epipe => sub { syswrite $w, "x" }); unlink $f;
PERL

# s555b: a standard handle is a synonym stream, open for ever: `close STDIN;
# seek STDIN, 0, 0' ended the program with a Lisp backtrace.
test_io('a CLOSED standard handle answers as any closed handle and the program goes on; SEEK_END on an open one', <<'PERL');
my $f = "/tmp/pcl_std_closed_$$"; open my $keep, ">&", \*STDOUT or die; my ($b, @log); { open my $o, ">", $f or die; print $o "one\ntwo\n" }
sub row { my ($l, $c) = @_; $! = 0; my $r = $c->(); my $e = $! + 0; my @r = $c->(); push @log, "$l " . (defined $r ? "[$r]" : "undef") . " $e " . @r . "\n" }
open STDIN, "<", $f or die; row(seekend => sub { seek STDIN, -4, 2 }); print scalar(<STDIN>); open STDOUT, "+>", $f or die; print "abcdef"; row(trunc => sub { truncate STDOUT, 3 });
row(size => sub { -s $f }); close STDIN; close STDOUT; close STDERR;
for (["in", \*STDIN], ["out", \*STDOUT], ["err", \*STDERR]) { my ($n, $h) = @$_;
  row("$n seek $_" => do { my $w = $_; sub { seek $h, 0, $w } }) for 0 .. 2; row("$n tell" => sub { tell $h }); row("$n sysseek" => sub { sysseek $h, 0, 0 }); row("$n eof" => sub { eof $h });
  row("$n getc" => sub { getc $h }); row("$n read" => sub { read $h, $b, 2 }); row("$n sysread" => sub { sysread $h, $b, 2 }); row("$n readline" => sub { scalar readline $h });
  row("$n print" => sub { print $h "x" }); row("$n printf" => sub { printf $h "x" }); row("$n syswrite" => sub { syswrite $h, "x" }); row("$n truncate" => sub { truncate $h, 0 });
  row("$n binmode" => sub { binmode $h }); row("$n fileno" => sub { fileno $h }); row("$n flock" => sub { flock $h, 2 }); row("$n stat" => sub { my @s = stat $h; scalar @s }); row("$n -t" => sub { -t $h }) }
row("bare tell" => sub { tell }); row("bare getc" => sub { getc }); row("bare print" => sub { print "x" }); row("bare printf" => sub { printf "x" }); unlink $f;
print $keep @log, "end\n"; close $keep; exit 0;
PERL
