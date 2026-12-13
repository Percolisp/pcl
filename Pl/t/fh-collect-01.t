#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# fh-collect-01.t -- the COLLECTOR closes a filehandle the program can no longer
# reach (task #2006 PART 2, s540c; docs/ir-spec.md §6.5b).
#
# A handle that ESCAPED the block that opened it (returned by a sub, passed to
# a helper) used to stay open until exit, keeping its descriptor and any
# `flock' it held: Path::Tiny's `slurp' (a returned LOCK_SH handle) followed by
# a locked `append' waited on the program's own lock forever, and a loop over
# more files than the descriptor limit died.  Now a finalizer flushes and
# closes a stream nothing reaches, and the two places the program would block
# or fail without it -- a `flock' that would block on a file this process has
# locked, an opener out of descriptors -- run the collector and try once more.
#
# Each program runs under perl (the oracle) and under PCL, under `timeout' so
# that the base -- which HANGS on the blocking row -- fails instead of
# stopping the gate.

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempdir);
use File::Spec;
use FindBin qw($RealBin);

my $root = File::Spec->rel2abs("$RealBin/../..");
my $pcl  = "$root/pcl";

plan skip_all => "pcl not found"  if !-x $pcl;
plan skip_all => "sbcl not found" if !`which sbcl 2>/dev/null`;

plan tests => 17;

my $dir = tempdir(CLEANUP => 1);

sub write_prog {
    my ($name, $body) = @_;
    my $path = File::Spec->catfile($dir, $name);
    open my $fh, '>', $path or die "write $path: $!";
    print $fh $body;
    close $fh;
    return $path;
}

sub run_both {
    my ($prog, $pre) = @_;
    $pre //= '';
    my $perl = `$pre timeout 60 $^X '$prog' 2>&1`;
    my $pcl_out = `$pre timeout 100 '$pcl' '$prog' 2>&1`;
    $pcl_out =~ s/^PCL Runtime loaded\n//gm;
    return ($perl, $pcl_out);
}

# 1: the lock shapes.  A handle dropped (returned and let go, held by a dup that
# is then dropped, captured by a closure that is then dropped) releases its
# lock; one still held (in a hash, by a live dup, by a live closure) keeps it.
# LOCK_NB answers the question without blocking.
my $locks = write_prog('locks.pl', <<'PL');
use strict; use warnings;
use Fcntl qw(:flock);
my $f = "$ARGV[0]/locks.$$";
{ open my $w, ">", $f or die; print $w "x\n"; close $w }
sub lockfh { my ($mode, $how) = @_; open my $fh, $how // "<", $f or die; flock($fh, $mode) or die "flock: $!"; return $fh }
sub probe {
    my ($tag) = @_;
    open my $o, ">>", $f or die "open: $!";
    my $ok = flock($o, LOCK_EX | LOCK_NB);
    print "$tag: ", ($ok ? "got it" : "WOULD BLOCK"), "\n";
    close $o;
}
sub slurp { my $fh = lockfh(LOCK_SH); local $/; my $b = <$fh>; return $b }
slurp(); probe("dropped");
my %keep;
sub keepit { $keep{h} = lockfh(LOCK_SH); probe("kept-in-hash"); delete $keep{h}; 1 }
keepit(); probe("deleted-from-hash");
my $dup;
sub dupit { my $fh = lockfh(LOCK_SH); open $dup, "<&", $fh or die "dup: $!"; 1 }
dupit(); probe("dup-alive");
sub dropdup { undef $dup; 1 } dropdup(); probe("dup-dropped");
my $cl;
sub mkclos { my $fh = lockfh(LOCK_SH); $cl = sub { $fh }; 1 }
mkclos(); probe("live-closure");
sub dropcl { undef $cl; 1 } dropcl(); probe("closure-dropped");
sub mkcl { my $fh = lockfh(LOCK_SH); my $c = sub { scalar <$fh> }; $c->(); return 1 }
mkcl(); probe("dead-closure");
unlink $f;
PL
{
    my ($perl, $pcl_out) = run_both("$locks' '$dir");
    is($pcl_out, $perl, 'lock shapes: a dropped handle releases its flock, a held one keeps it');
}

# 2: a BLOCKING flock after the program dropped a handle that holds LOCK_EX on
# the same file -- perl gets the lock; PCL used to wait for itself forever.
# The dropped write handle's bytes are in the file afterwards.
my $block = write_prog('block.pl', <<'PL');
use strict; use warnings;
use Fcntl qw(:flock);
my $f = "$ARGV[0]/block.$$";
{ open my $w, ">", $f or die; print $w "x\n"; close $w }
sub exfh { open my $fh, ">>", $f or die; flock($fh, LOCK_EX) or die; return $fh }
sub usex { my $fh = exfh(); print $fh "y\n"; return 1 }
usex();
open my $r, "<", $f or die;
print "blocking flock: ", (flock($r, LOCK_SH) ? "got it" : "failed $!"), "\n";
close $r;
print "size: ", -s $f, "\n";
unlink $f;
PL
{
    my ($perl, $pcl_out) = run_both("$block' '$dir");
    is($pcl_out, $perl, 'a blocking flock after a dropped LOCK_EX handle: no self-deadlock, bytes flushed');
}

# 3-4: more opens than the descriptor limit, each handle ESCAPING its block
# (passed to a helper; returned by one).  Under `ulimit -n 256' PCL died at
# ~250 opens; the out-of-descriptors retry collects and goes on.  Every line a
# dropped write handle buffered is in the file once the program has exited.
my $fds = write_prog('fds.pl', <<'PL');
use strict; use warnings;
sub first_line { my ($h) = @_; my $l = <$h>; return length($l // '') }
my $n = 1000;
my $s = 0;
for my $i (1 .. $n) { open(my $fh, "<", $0) or die "open failed at i=$i: $!\n"; $s += first_line($fh) }
my $f = "$ARGV[0]/fds.out";
unlink $f;
sub app { open my $fh, ">>", $f or die "append failed: $!\n"; return $fh }
for my $i (1 .. $n) { my $fh = app(); print $fh "$i\n" }
print "done $n sum=$s\n";
PL
{
    my $pre = "ulimit -n 256 &&";
    my $out_f = "$dir/fds.out";
    my $perl = `bash -c "$pre timeout 60 $^X '$fds' '$dir'" 2>&1`;
    my $plines = do { open my $in, '<', $out_f or die; my @l = <$in>; scalar @l };
    unlink $out_f;
    my $pcl_out = `bash -c "$pre timeout 100 '$pcl' '$fds' '$dir'" 2>&1`;
    $pcl_out =~ s/^PCL Runtime loaded\n//gm;
    my $lines = -e $out_f ? do { open my $in, '<', $out_f or die; my @l = <$in>; scalar @l } : 0;
    is($pcl_out, $perl, 'ulimit -n 256: 1000 escaping read handles + 1000 escaping write handles');
    is($lines, $plines, 'every line a dropped write handle buffered reached the file (1000)');
}

# 5: a fork after a dropped write handle: its bytes are written ONCE.
my $fork = write_prog('fork.pl', <<'PL');
use strict; use warnings;
my $g = "$ARGV[0]/fork.out";
unlink $g;
sub gw { open my $fh, ">>", $g or die; print $fh "once\n"; return $fh }
sub gdrop { my $fh = gw(); return 1 }
gdrop();
my $pid = fork();
if ($pid == 0) { exit 0 }
waitpid($pid, 0);
open my $in, "<", $g or die; my @l = <$in>; close $in;
print "lines after fork: ", scalar(@l), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$fork' '$dir");
    is($pcl_out, $perl, 'fork after a dropped write handle: its bytes are written once');
}

# 6: a lock held through a lexical that is IN SCOPE but never used again (the
# lock-guard idiom) stays held while its scope runs, through collections.  The
# collector cannot tell such a guard from a dropped handle (SBCL keeps no dead
# variable alive), so a finalizer that CLOSED at the collection released it at
# a random moment -- Path-Tiny locking.t, s541; SBCL's own `open' finalizer did
# the same on main for the open spelling.  A child asks with LOCK_NB.
my $guard = write_prog('guard.pl', <<'PL');
use strict; use warnings; use Fcntl qw(:flock O_WRONLY O_CREAT);
my $b = "$ARGV[0]/guard.lock";
sub child_got { system($^X, "-e", 'use Fcntl ":flock"; open my $h, "<", $ARGV[0] or die; exit(flock($h, LOCK_SH|LOCK_NB) ? 1 : 0)', $b); $? >> 8 }
sub churn { my @junk; push @junk, [ (1) x 50 ] for 1 .. 300_000; select(undef, undef, undef, 0.2) }
sub work { sysopen(my $g, $b, O_WRONLY|O_CREAT, 0666) or die; flock($g, LOCK_EX) or die; churn(); return child_got() }
sub guard { open(my $g, ">", $b) or die; flock($g, LOCK_EX) or die; return $g }
sub work2 { my $guard = guard(); churn(); return child_got() }
print "sysopen in a sub: ", work(), "\n";
print "guard from a helper: ", work2(), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$guard' '$dir");
    is($pcl_out, $perl, 'a lock held by an in-scope lexical guard survives collections (no child gets it)');
}

# 7: #4794 (s543b) -- `undef $fh;' / `undef($fh);' / `$fh = undef;' on a
# handle that ESCAPED its opening block (a helper returned it) FLUSHES it right
# there: the read-back idiom sees the bytes (perl closes at the last reference;
# PCL, without reference counts, writes the buffer and never closes).  At file
# level too; a tied scalar is not FETCHed.  The handle-in-a-hash `delete' and
# the object holding a handle are NOT covered (no statement names the handle).
# INVERSE: main c5f618f2 printed 0 for rows a b c d.
my $undef = write_prog('undef.pl', <<'PL');
use strict; use warnings;
my $f = "$ARGV[0]/undef.out";
sub mk { open my $fh, ">", $f or die; $fh }
sub size { -s $f // 0 }
{ my $fh = mk(); print $fh "hello";  undef $fh;   print "a ", size(), "\n"; }
{ my $fh = mk(); print $fh "hello!"; $fh = undef; print "b ", size(), "\n"; }
{ my $fh = mk(); print $fh "paren7"; undef($fh);  print "c ", size(), "\n"; }
{ open my $fh, ">", $f or die; print $fh "local77"; undef $fh; print "e ", size(), "\n"; }
{ package TS; our @log; sub TIESCALAR { bless {}, shift } sub FETCH { push @log, "F"; 1 } sub STORE { push @log, "S" } }
{ tie my $t, "TS"; undef $t; $t = undef; print "f ", join(",", @TS::log), "\n"; }
my $top = mk(); print $top "file13"; undef $top; print "d ", size(), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$undef' '$dir");
    is($pcl_out, $perl, '#4794: undef / = undef of an escaped handle flushes it (read-back sees the bytes)');
}
# 8: #5128 (s543g) -- the same statements INSIDE A SUB (or a closure, a
# nested sub, on a `state` scalar) on a lexical the sub CAPTURES: the binder
# answers "a my / state scalar" wherever it was declared, and the statement
# flushes it.  An inner `my` of the same name is the one dropped.  Line h: a
# lexical the block-package requalifier spells `$main::p` (a `package Q { }`
# in its block) is flushed through its lowered form `main::$p` -- the first
# cut emitted the token's spelling and the reader died (perl-tests/scalar.t,
# caught by the sweep).  INVERSE: main 8959afae printed 0 on every row.
my $capt = write_prog('capt.pl', <<'PL');
use strict; use warnings; use feature "state";
my $f = "$ARGV[0]/capt.out"; my $f2 = "$ARGV[0]/capt2.out";
sub mk { open my $fh, ">", $_[0] // $f or die; $fh }
sub size { -s ($_[0] // $f) // 0 }
my $g = mk(); sub drop_g { undef $g; print "a ", size(), "\n" } print $g "first"; drop_g();
my $h = mk(); sub drop_h { $h = undef; print "b ", size(), "\n" } print $h "second!"; drop_h();
my $k = mk(); sub drop_k { undef($k) } print $k "third...."; drop_k(); print "c ", size(), "\n";
my $m = mk(); sub outer { my $x = sub { inner() }; $x->() } sub inner { undef $m; print "d ", size(), "\n" }
print $m "nest"; outer();
my $n = mk(); print $n "closure"; my $c = sub { $n = undef; print "e ", size(), "\n" }; $c->();
sub st { state $s = mk(); print $s "state!"; my $d = sub { undef $s; print "f ", size(), "\n" }; $d->() } st();
my $o = mk(); print $o "outer";
sub sh { my $o = mk($f2); print $o "inner!"; my $e = sub { undef $o; print "g ", size(), " ", size($f2), "\n" }; $e->() } sh();
{ my $p = mk(); package QQ { use overload fallback => 1, q("") => sub { "q" } } print $p "pkgblk"; undef $p; print "h ", size(), "\n"; }
PL
{
    my ($perl, $pcl_out) = run_both("$capt' '$dir");
    is($pcl_out, $perl, '#5128: undef / = undef of a CAPTURED lexical inside a sub flushes the escaped handle');
}
# 9: #5160 (s543g) -- a GLOB handle (`IO::File->new`, `Symbol::gensym` + open,
# an fdopen alias `IO::Handle->new_from_fd`) dropped by `undef $x;` / `$x =
# undef;` is flushed through the glob's IO slot (the handle table, no method
# called; a tied handle runs no FETCH / CLOSE).  INVERSE: main 8959afae printed
# 0 for a b c d e.
my $glob = write_prog('glob.pl', <<'PL');
use strict; use warnings; use IO::File; use IO::Handle; use Symbol;
my $f = "$ARGV[0]/glob.out";
sub size { -s $f // 0 }
my $io = IO::File->new($f, "w"); print $io "io\n"; undef $io; print "a ", size(), "\n";
$io = IO::File->new($f, "w"); $io->print("io2\n"); $io = undef; print "b ", size(), "\n";
my $g = gensym; open $g, ">", $f or die; print $g "gensym"; undef $g; print "c ", size(), "\n";
open my $raw, ">", $f or die; my $h = IO::Handle->new_from_fd(fileno($raw), "w"); print $h "fromfd!";
undef $h; print "d ", size(), "\n"; close $raw;
sub w { my $s = IO::File->new($f, "w"); print $s "scoped12"; return $s } my $k = w(); undef $k; print "e ", size(), "\n";
{ package TH; our @log; sub TIEHANDLE { bless {}, shift } sub PRINT { push @log, "P"; 1 } sub FETCH { push @log, "F" } sub CLOSE { push @log, "C" } }
my $t = gensym; tie *$t, "TH"; print $t "x"; undef $t; print "f @TH::log\n";
PL
{
    my ($perl, $pcl_out) = run_both("$glob' '$dir");
    is($pcl_out, $perl, '#5160: undef / = undef of a GLOB handle (IO::File, gensym, an fdopen alias) flushes it');
}

# 10: #4794 shapes 4 and 5 (s543g) -- `delete $h{K};` / `delete $r->{K};` as a
# void statement flushes the dropped element (the delete's own value, read
# once: a tied hash's DELETE runs once, no FETCH), and `undef $obj;` /
# `$obj = undef;` flushes a handle held ONE level inside the dropped hash or
# array (an object holding its handle: Pod::Simple::HTMLBatch's `undef($page)`);
# a handle two levels down is not reached.  INVERSE: main 8959afae printed 0
# for a b c d e f.
my $obj = write_prog('obj.pl', <<'PL');
use strict; use warnings; use IO::File;
my $f = "$ARGV[0]/obj.out";
sub mk { open my $fh, ">", $f or die; $fh }
sub size { -s $f // 0 }
{ my %h; $h{fh} = mk(); print { $h{fh} } "inhash88"; delete $h{fh}; print "a ", size(), "\n"; }
{ my $r = { fh => mk() }; print { $r->{fh} } "hashref9"; delete $r->{fh}; print "b ", size(), "\n"; }
{ my $o = bless { fh => mk() }, "Obj"; print { $o->{fh} } "object1010"; undef $o; print "c ", size(), "\n"; }
{ my $o = bless [1, mk()], "Arr"; print { $o->[1] } "blessarr"; $o = undef; print "d ", size(), "\n"; }
{ my $o = { io => IO::File->new($f, "w") }; $o->{io}->print("ioobj"); undef $o; print "e ", size(), "\n"; }
{ my %h = (io => IO::File->new($f, "w")); $h{io}->print("iohash!"); delete $h{io}; print "f ", size(), "\n"; }
my %d = (a => 1, b => 2); delete $d{a}; print "g ", join(",", sort keys %d), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$obj' '$dir");
    is($pcl_out, $perl, '#4794: delete $h{fh} / delete $r->{fh} and undef $obj (one level) flush the dropped handle');
}

# 11: #5254 (s543j) -- the same statements on a PACKAGE variable: an `our`
# alias (in a sub), a qualified `$Foo::fh`, a `local`ized global, a `use vars`
# one, an object in a package variable, another package's `our`; the core's
# special variables (`$@` `$_` `$/` `$!`) keep their plain emission.
# INVERSE: main b58114ca printed 0 for a b c d e f g.
my $pkg = write_prog('pkg.pl', <<'PL');
use strict; use warnings; use vars qw($uv);
my $f = "$ARGV[0]/pkg.out";
sub mk { open my $fh, ">", $f or die; $fh }
sub size { -s $f // 0 }
our $g = mk(); print $g "our1"; sub dg { undef $g; print "a ", size(), "\n" } dg();
$Foo::fh = mk(); print {$Foo::fh} "pkg22"; undef $Foo::fh; print "b ", size(), "\n";
our $l = 5; { local $l = mk(); print $l "loc333"; undef $l; print "c ", size(), "\n"; }
$uv = mk(); print $uv "vars4444"; $uv = undef; print "d ", size(), "\n";
our $o = { fh => mk() }; print { $o->{fh} } "object555"; undef $o; print "e ", size(), "\n";
{ package Bar; our $q = main::mk(); print $q "barq66"; undef $q; print "f ", main::size(), "\n"; }
our $t = mk(); print $t "assign777"; $t = undef; print "g ", size(), "\n";
$@ = "x"; undef $@; $_ = "y"; $_ = undef; { local $/; undef $/; } print "h ", (defined $@ ? "D" : "U"), (defined $_ ? "D" : "U"), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$pkg' '$dir");
    is($pcl_out, $perl, '#5254: undef / = undef of a PACKAGE variable (our, $Foo::fh, local, use vars) flushes the escaped handle');
}

# 12: #5255 (s543k) -- the same statements INSIDE A STRING EVAL on the eval
# SITE's lexical (the binder's kind `outer`: the thunk parameter bound to the
# caller's container): a file lexical, a sub's lexical, `= undef`, a nested
# eval, a closure's capture, `evalbytes`, a handle one level inside an object;
# the text's own `my` and a non-handle are the controls; i j k: a void
# `delete` as the eval text's LAST statement (lowered `inherit`: the review's
# k-09).  INVERSE: main 4a0fd0ec printed 0 for a b c d e f i j k.
my $evs = write_prog('evs.pl', <<'PL');
use strict; use warnings; use feature 'evalbytes';
my $f = "$ARGV[0]/evs.out";
sub mk { open my $fh, ">", $f or die; $fh }
sub size { -s $f // 0 }
my $g = mk(); print $g "evalx"; sub da { eval q{ undef $g; }; print "a ", size(), "\n" } da();
sub db { my $h = mk(); print $h "subxy"; eval q{ $h = undef; }; print "b ", size(), "\n" } db();
sub dc { my $h = mk(); print $h "nested"; eval q{ eval q{ undef $h; }; }; print "c ", size(), "\n" } dc();
my $cl = do { my $h = mk(); print $h "closure!"; sub { print $h ""; eval q{ undef $h; }; size() } }; print "d ", $cl->(), "\n";
sub de { my $h = mk(); print $h "bytes"; evalbytes q{ undef $h; }; print "e ", size(), "\n" } de();
sub df { my $o = { fh => mk() }; print { $o->{fh} } "inobj"; eval q{ undef $o; }; print "f ", size(), "\n" } df();
sub dg { my $h = mk(); print $h "g1"; eval q{ my $k = mk(); print $k "own-my"; undef $k; print "g ", size(), "\n"; } } dg();
sub dh { my $x = 5; eval q{ undef $x; }; print "h ", defined($x) ? "def" : "undef", "\n" } dh();
my %eh; { open my $t, ">", $f or die; print $t "hdata!"; $eh{fh} = $t; } eval q{ delete $eh{fh}; }; print "i ", size(), "\n";
my @ea; { open my $t, ">", $f or die; print $t "adata!!"; $ea[0] = $t; } eval q{ delete $ea[0]; }; print "j ", size(), "\n";
my $er = {}; { open my $t, ">", $f or die; print $t "rdata!!!"; $er->{fh} = $t; } eval q{ delete $er->{fh} }; print "k ", size(), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$evs' '$dir");
    is($pcl_out, $perl, '#5255: undef / = undef inside a string eval of the SITE\'s lexical flushes the escaped handle');
}

# 13. #5354 (s543m): a CONTAINER cleared or shrunk drops the handles it held:
# `%h = ()` / `undef %h` / `@a = ()` / `undef @a` read the old contents (one
# level, +p-flush-walk-limit+ elements) before the store; a void `pop` /
# `shift` / `splice` flushes the element(s) it takes off (its value, read
# once; a void splice is lowered in list context).  l m: the values are
# unchanged.  NOT taken (#5354's residue): an element overwritten with
# `undef`, a sub's tail `delete`.  INVERSE: the base 9fc6583b printed 0 for
# a .. j.
my $cnt = write_prog('cnt.pl', <<'PL');
no warnings;
my $f = "$ARGV[0]/cnt.out";
sub sz { my $s = -s $f; unlink $f; defined $s ? $s : "none" }
{ my %h; { open my $t, ">", $f or die; print $t "hdata"; $h{fh} = $t; } %h = (); print "a ", sz(), "\n"; }
{ my %h; { open my $t, ">", $f or die; print $t "hdata"; $h{fh} = $t; } undef %h; print "b ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; $a[0] = $t; } @a = (); print "c ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; $a[0] = $t; } undef @a; print "d ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; push @a, 1, $t; } splice(@a, 0, 2); print "e ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; $a[0] = $t; } pop @a; print "f ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; $a[0] = $t; } shift @a; print "g ", sz(), "\n"; }
{ my @a; { open my $t, ">", $f or die; print $t "hdata"; @a = ($t); } splice @a, 0; print "h ", sz(), "\n"; }
our %G; { open my $t, ">", $f or die; print $t "hdata"; $G{fh} = $t; } %G = (); print "i ", sz(), "\n";
sub dropper { my @q = @_; { open my $t, ">", $f or die; print $t "hdata"; push @q, $t; } shift @q for 1 .. 2; return scalar @q } print "j ", dropper(1), " ", sz(), "\n";
{ my %h = (a => 1, b => 2); %h = (); print "k ", scalar(keys %h), "\n"; my @a = (1, 2, 3); my $p = pop @a; my $s = shift @a; my @r = splice(@a, 0); print "l $p $s @r ", scalar(@a), "\n"; }
{ my @a = (5, 6, 7); sub tailpop { pop @{$_[0]} } print "m ", tailpop(\@a), "\n"; }
PL
{
    my ($perl, $pcl_out) = run_both("$cnt' '$dir");
    is($pcl_out, $perl, '#5354: a cleared / shrunk container flushes the escaped handles it held');
}

# 14. #5405 (s543m): an element OVERWRITTEN with undef (`$h{fh} = undef;`,
# `$r->{fh} = undef;`, `$a[0] = undef;`, `$self->{fh} = undef` as a method's
# tail) flushes the old element -- the key once, the slot peeked (l: a tied
# hash sees one STORE and no FETCH; i: a side-effecting key runs once; j k:
# the store still vivifies); a sub's TAIL `delete $s->{fh}` flushes when the
# caller discards it (e) and NOT when the caller keeps it (f: perl's 0 -- the
# handle lives on in $v); g h m: the tail's value is unchanged.  INVERSE: the
# base 9fc6583b printed 0 for a b c d e.
my $est = write_prog('est.pl', <<'PL');
no warnings;
my $f = "$ARGV[0]/est.out";
sub sz { my $s = -s $f; unlink $f; defined $s ? $s : "none" }
sub mk { open my $t, ">", $f or die; print $t "hdata"; $t }
{ my %h; $h{fh} = mk(); $h{fh} = undef; print "a ", sz(), " ", (exists $h{fh} ? "e" : "-"), "\n"; }
{ my @a; $a[0] = mk(); $a[0] = undef; print "b ", sz(), " ", scalar(@a), "\n"; }
{ my $r = {}; $r->{fh} = mk(); $r->{fh} = undef; print "c ", sz(), "\n"; }
{ my $r = []; push @$r, 1, mk(); $r->[-1] = undef; print "d ", sz(), " ", scalar(@$r), "\n"; }
package Logger { sub new { my $c = shift; bless { fh => main::mk() }, $c } sub log { print { $_[0]{fh} } $_[1] } sub close_it { my $s = shift; $s->{fh} = undef } sub drop { my $s = shift; delete $s->{fh} } }
{ my $o = Logger->new; $o->log("x"); $o->close_it; print "e ", main::sz(), "\n"; }
{ my $o = Logger->new; $o->log("x"); my $v = $o->drop; print "f ", main::sz(), " ", (ref($v) ? "GLOB" : "no"), "\n"; }
{ my $o = Logger->new; $o->log("x"); $o->drop; print "f2 ", main::sz(), "\n"; }
{ my %h = (k => 7); sub dk { delete $h{k} } my $v = dk(); print "g $v\n"; my @l = (1, 2); sub pp { pop @l } print "h ", pp(), " ", scalar(@l), "\n"; }
{ my %h; my $i = 0; $h{$i++} = undef; print "i $i ", join(",", keys %h), "\n"; }
{ my $u; $u->{k} = undef; print "j ", ref($u), "\n"; my $w; $w->[2] = undef; print "k ", scalar(@$w), "\n"; }
package TH { sub TIEHASH { bless {}, shift } sub FETCH { $main::fetch++; 1 } sub STORE { $main::store++ } sub EXISTS { 1 } sub DELETE { 1 } }
{ tie my %t, 'TH'; $t{k} = undef; print "l fetch=", ($main::fetch // 0), " store=", ($main::store // 0), "\n"; }
{ my %h = (a => 1); sub rv { $h{a} = undef } my @r = (rv()); print "m ", scalar(@r), defined $r[0] ? "d" : "u", "\n"; }
PL
{
    my ($perl, $pcl_out) = run_both("$est' '$dir");
    is($pcl_out, $perl, '#5405: an element overwritten with undef and a sub-tail delete flush the dropped handle');
}

# 15. The s543m review (F1): the element store's flush asks the HOLDER question
# the clear's flush asks (Parser2::_drop_holder_cl_p), not which store operator
# the lowering chose -- an `our` hash / array (a b), a file-level `my` a NAMED
# sub uses (c d: a promoted cell), a qualified global (e), a package block's
# `our` (f) take `p-setf` and were not flushed; an `if` / `unless` modifier
# wraps the flushing form (g i j k), an untaken one flushes nothing (h: the
# handle is still open and writes).  l: a -deref store through `$_` (no
# special holder question); m: `%ENV` keeps its emission; o: a tied `our` hash
# sees one STORE and no FETCH; p: a side-effecting key runs once; r: a
# modifier that reads the element.  INVERSE: the base 9a3ce86f printed 0 for
# a .. g and i .. l; the stop sha bfa405a5 printed 0 for a .. g and i .. k.
my $f1 = write_prog('f1.pl', <<'PL');
no warnings;
my $f = "$ARGV[0]/f1.out";
sub sz { my $s = -s $f; unlink $f; defined $s ? $s : "none" }
sub mk { open my $t, ">", $f or die; print $t "hdata"; $t }
our %g; $g{fh} = mk(); $g{fh} = undef; print "a ", sz(), "\n";
our @ga; $ga[1] = mk(); $ga[1] = undef; print "b ", sz(), " ", scalar(@ga), "\n";
my %c; sub usec { scalar keys %c } $c{fh} = mk(); $c{fh} = undef; print "c ", sz(), " ", (exists $c{fh} ? "e" : "-"), "\n";
my @ca; sub useca { scalar @ca } $ca[0] = mk(); $ca[0] = undef; print "d ", sz(), "\n";
$Q::h{fh} = mk(); $Q::h{fh} = undef; print "e ", sz(), "\n";
package Q { our %q; sub run { $q{fh} = main::mk(); $q{fh} = undef; print "f ", main::sz(), "\n" } } Q::run();
my %m; $m{fh} = mk(); $m{fh} = undef if 1; print "g ", sz(), "\n";
my %m2; $m2{fh} = mk(); $m2{fh} = undef if 0; print { $m2{fh} } "more"; close $m2{fh}; print "h ", sz(), "\n";
my %m3; $m3{fh} = mk(); delete $m3{fh} unless 0; print "i ", sz(), "\n";
my @m4 = (mk()); pop @m4 if @m4; print "j ", sz(), "\n";
my @m5 = (1, mk()); splice(@m5, 0) if 1; print "k ", sz(), "\n";
my @objs = ({ fh => mk() }); for (@objs) { $_->{fh} = undef } print "l ", sz(), "\n";
$ENV{S543M_X} = "v"; $ENV{S543M_X} = undef; print "m ", (defined $ENV{S543M_X} ? "def" : "undef"), "\n";
package TH { sub TIEHASH { bless {}, shift } sub FETCH { $main::fetch++; 1 } sub STORE { $main::store++ } }
our %t; tie %t, "TH"; $t{k} = undef; print "o fetch=", ($main::fetch // 0), " store=", ($main::store // 0), "\n";
our %v; my $i = 0; $v{$i++} = undef; print "p $i ", join(",", keys %v), "\n";
our %w; $w{k} = 5; $w{k} = undef if $w{k} > 1; print "r ", (defined $w{k} ? "d" : "u"), "\n";
PL
{
    my ($perl, $pcl_out) = run_both("$f1' '$dir");
    is($pcl_out, $perl, 'F1 (s543m review): an element store of undef flushes on an our / promoted / qualified holder and under an if / unless modifier');
}

# 16. #5407 (s548b): a container cleared THROUGH A REFERENCE drops the handles
# its referent held, as the named clear does (#5354) -- `%$self = ();` in a
# logger's close (d), `@$ar = ();`, `undef %$r;` / `undef @$r;`, the block
# spellings `%{$h} = ();` and `@{ $self->{l} } = ();` (the ONE element holding
# the reference is peeked: c g t u v), an `our` holder (r), a `for` alias (s),
# a reference to a named hash / array (o p).  The flush reads the reference
# and never dereferences it: an undef holder still vivifies (e w w2), a tied
# hash sees CLEAR and no FETCH (m), a symbolic name under `no strict` does not
# die (x), a hash without handles is just cleared (q).  INVERSE: the base
# 74de43a1 printed 0 for a .. d, f, g, i, j, l, o, p, r .. v.
my $f16 = write_prog('f16.pl', <<'PL');
no warnings;
my $f = "$ARGV[0]/f16.out";
sub mk { open my $t, ">", $f or die; print $t "hdata"; $t }
sub sz { my $s = -s $f; unlink $f; $s // "none" }
my $hr = { fh => mk() }; %$hr = (); print "a ", sz(), "\n";
my $ar = [ mk() ]; @$ar = (); print "b ", sz(), "\n";
my $self = { l => [ mk() ] }; @{$self->{l}} = (); print "c ", sz(), "\n";
package Log { sub new { bless { fh => main::mk() }, shift } sub close { my $s = shift; %$s = () } } my $lg = Log->new; $lg->close; print "d ", sz(), "\n";
my $u; %$u = (); print "e ", ref($u), "\n";
{ my $h = { fh => mk() }; %{$h} = (); print "f ", sz(), "\n"; }
{ my $s = { h => { fh => mk() } }; %{$s->{h}} = (); print "g ", sz(), " ", scalar(keys %{$s->{h}}), "\n"; }
{ my $h = { fh => mk() }; undef %$h; print "i ", sz(), "\n"; }
{ my $a = [ mk() ]; undef @$a; print "j ", sz(), "\n"; }
package Obj { sub new { bless { inner => { fh => main::mk() }, fh2 => main::mk() }, shift } sub reset { my $s = shift; %$s = () } }
{ my $o = Obj->new; $o->reset; print "l ", sz(), "\n"; }
package TH { sub TIEHASH { bless { fh => main::mk() }, shift } sub FETCH { $main::fetch++; $_[0]{$_[1]} } sub STORE { $main::store++ } sub CLEAR { $main::clear++ } sub FIRSTKEY { undef } }
{ tie my %t, 'TH'; my $tr = \%t; %$tr = (); print "m ", sz(), " fetch=", ($main::fetch // 0), " clear=", ($main::clear // 0), "\n"; }
{ my %h = (fh => mk()); my $r = \%h; %$r = (); print "o ", sz(), " ", scalar(keys %h), "\n"; }
{ my @a = (mk()); my $r = \@a; @$r = (); print "p ", sz(), " ", scalar(@a), "\n"; }
{ my $h = { a => 1, b => 2 }; %$h = (); my $a = [1, 2, 3]; @$a = (); print "q ", scalar(keys %$h), " ", scalar(@$a), "\n"; }
our $gr = { fh => mk() }; %$gr = (); print "r ", sz(), "\n";
{ my @l = ({ fh => mk() }); for my $x (@l) { %$x = () } print "s ", sz(), "\n"; }
{ my $self = { l => [ mk() ] }; sub clr { my $s = shift; @{ $s->{l} } = () } clr($self); print "t ", sz(), "\n"; }
{ my $self = [ [ mk() ] ]; @{ $self->[0] } = (); print "u ", sz(), "\n"; }
{ my %h = (l => [ mk() ]); @{ $h{l} } = (); print "v ", sz(), "\n"; }
{ my $v; @$v = (); print "w ", ref($v), "\n"; my %e; %{ $e{k} } = (); print "w2 ", ref($e{k}), "\n"; }
{ use strict; my $s = "name"; my $ok = eval { no strict 'refs'; %$s = (); 1 } ? "ok" : "died"; print "x $ok\n"; }
PL
{
    my ($perl, $pcl_out) = run_both("$f16' '$dir");
    is($pcl_out, $perl, '#5407: a container cleared through a reference (`%$self = ();`, `@{ $self->{l} } = ();`, `undef @$r;`) flushes the handles its referent held');
}

# 17: a GLOB handle dropped unclosed gives its descriptor back at the trigger
# (#6521 + #6522, s551c).  IO::File / IO::Socket objects are Symbol::gensym
# globs whose IO PCL files under the glob's name, so a dropped one stayed open
# until exit ("named in the handle table") and the program ran out of
# descriptors after `ulimit -n' of them.  The glob a stash delete removes now
# has a private name released once its last value is gone -- at the
# descriptor trigger's collection at the latest -- and the trigger then
# collects its IO.  A kept object still reads at the end.  The 1754e489 base
# dies "Too many open files" at the ~60th open.
my $f17 = write_prog('globfh.pl', <<'PL');
use strict; use warnings; use IO::File;
my ($n, $keep) = (0);
for my $i (1 .. 400) {
    my $fh = IO::File->new($0, "r") or die "open $i: $!\n";
    my $l = <$fh>; $n++ if defined $l;
    $keep = $fh if $i == 1;
}
my $l2 = <$keep>;
print "read $n, kept ", (defined $l2 ? "reads" : "eof"), "\n";
PL
{
    my ($perl, $pcl_out) = run_both($f17, "ulimit -n 64 &&");
    is($pcl_out, $perl, '#6521/#6522: 400 IO::File objects dropped unclosed under ulimit -n 64; a kept one still reads');
}
