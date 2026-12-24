#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# io-shim-01.t — the IO/IO::Handle shim (task #197) and the core-semantics
# gaps it uncovered: exit/fork flushing, real select(), per-handle $|,
# open() on a glob handle, `use Foo ()`, `require Foo if COND`, and the
# symbolic-designator exists/delete family.
#
# Every row here is a case that ran SILENTLY WRONG or crashed before s326,
# so each one carries its inverse where the inverse is the interesting half
# (e.g. `use Foo;` must still import; $| off must still buffer).

use v5.30;
use strict;
use warnings;
use Test::More;
use File::Temp qw(tempfile tempdir);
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

my $dir = tempdir(CLEANUP => 1);

# ── exists/delete through a symbolic (string) designator ──────────────────
# Read and write already resolved these; exists answered NO and delete
# crashed SBCL's GETHASH on the string.

test_cl('exists $$name{k} resolves the symbolic hash',
        qq{no strict 'refs';\n}
      . qq{%Foo::h = (a => 1);\n}
      . qq{my \$n = "Foo::h";\n}
      . qq{print exists \$\$n{a} ? "yes" : "no", "\\n";\n},
        "yes\n");

test_cl('delete $$name{k} returns the value and removes it',
        qq{no strict 'refs';\n}
      . qq{%Foo::h = (a => 1, b => 2);\n}
      . qq{my \$n = "Foo::h";\n}
      . qq{my \$v = delete \$\$n{b};\n}
      . qq{print "\$v-", (exists \$Foo::h{b} ? "still" : "gone"), "\\n";\n},
        "2-gone\n");

test_cl('exists $$name[i] resolves the symbolic array',
        qq{no strict 'refs';\n}
      . qq{\@Foo::l = (10, 20, 30);\n}
      . qq{my \$n = "Foo::l";\n}
      . qq{print exists \$\$n[2] ? "yes" : "no", "\\n";\n},
        "yes\n");

test_cl('"Pkg::" is a stash, not a package hash named ""',
        qq{no strict 'refs';\n}
      . qq{sub Foo::hi { 1 }\n}
      . qq{my \$p = "Foo::";\n}
      . qq{print exists \$\$p{hi} ? "yes" : "no", "\\n";\n},
        "yes\n");

# ── delete on an array element through a REF (arity crash before s326) ────
test_cl('delete $ref->[i] and delete $$ref[i] delete the element',
        qq{my \$r = [1,2,3];\n}
      . qq{my \$a = delete \$r->[2];\n}
      . qq{my \$b = delete \$\$r[1];\n}
      . qq{print "\$a-\$b-", scalar(\@\$r), "\\n";\n},
        "3-2-1\n");

# ── every handle is flushed at exit, not just the standard three ──────────
{
    my $f = "$dir/exitflush.txt";
    run_cl(qq{open(my \$g, ">", "$f") or die;\nprint {\$g} "no close\\n";\n});
    open my $in, '<', $f or die "opening $f: $!";
    is(scalar <$in>, "no close\n",
       'an unclosed output handle is flushed at exit');
    close $in;
}

# ── select() is real: it switches the default handle, and back ────────────
{
    my $f = "$dir/selected.txt";
    my $out = run_cl(qq{open(my \$g, ">", "$f") or die;\n}
                   . qq{my \$old = select(\$g);\n}
                   . qq{print "to the file\\n";\n}
                   . qq{select(\$old);\n}
                   . qq{print "to stdout\\n";\n}
                   . qq{close(\$g);\n});
    is($out, "to stdout\n", 'select(FH) redirects the default print target');
    open my $in, '<', $f or die "opening $f: $!";
    is(scalar <$in>, "to the file\n",
       'select() returns the previous handle, so select($old) restores it');
    close $in;
}

# ── $| is per-handle: on flushes now, off keeps buffering ─────────────────
{
    my $f = "$dir/pipe-on.txt";
    run_cl(qq{open(my \$g, ">", "$f") or die;\n}
         . qq{print {\$g} "buffered\\n";\n}
         . qq{my \$old = select(\$g); \$| = 1; select(\$old);\n}
         . qq{open(my \$r, "<", "$f") or die;\n}
         . qq{print "seen=", scalar(<\$r>);\n});
    open my $in, '<', $f or die "opening $f: $!";
    is(scalar <$in>, "buffered\n", 'setting $| flushes the selected handle');
    close $in;
}
{
    # INVERSE: with $| left alone the write must still be buffered, i.e. a
    # reader inside the same program sees nothing yet.
    my $f = "$dir/pipe-off.txt";
    my $out = run_cl(qq{open(my \$g, ">", "$f") or die;\n}
                   . qq{print {\$g} "buffered\\n";\n}
                   . qq{open(my \$r, "<", "$f") or die;\n}
                   . qq{my \$l = <\$r>;\n}
                   . qq{print "seen=", (defined \$l ? \$l : "nothing"), "\\n";\n});
    is($out, "seen=nothing\n", 'without $| the write stays buffered');
}

# ── open() on a glob handle keeps the scalar (and its class) ──────────────
test_cl('open on a blessed globref does not overwrite the object',
        qq{no strict 'refs';\n}
      . qq{my \$io = bless \\*{"My::G1"}, 'IO::Handle';\n}
      . qq{open(\$io, ">", "$dir/globref.txt") or die;\n}
      . qq{print {\$io} "x\\n";\n}
      . qq{close(\$io);\n}
      . qq{print ref(\$io), "\\n";\n},
        "IO::Handle\n");

# ── use Foo () / qw() must not call import; bare use still must ───────────
{
    my $lib = "$dir/lib";
    mkdir $lib;
    open my $m, '>', "$lib/TImp.pm" or die $!;
    print $m "package TImp;\nsub import { print \"IMPORTED\\n\" }\n1;\n";
    close $m;
    is(run_cl(qq{use lib "$lib";\nuse TImp ();\nprint "done\\n";\n}),
       "done\n", 'use Foo () loads without calling import');
    is(run_cl(qq{use lib "$lib";\nuse TImp;\nprint "done\\n";\n}),
       "IMPORTED\ndone\n", 'INVERSE: bare use Foo still calls import');
}

# ── s327 review findings ──────────────────────────────────────────────────
# close() on a symbolic (name-string) handle must mirror open(): the by-name
# entry goes away, the SCALAR keeps its string ($fh still reads "FOO").
test_cl('close on a name-string handle keeps the string in the scalar',
        qq{no strict;\n}
      . qq{my \$fh = 'FOO';\n}
      . qq{open(\$fh, ">", "$dir/namestr.txt") or die;\n}
      . qq{print \$fh "x\\n";\n}
      . qq{close(\$fh);\n}
      . qq{print "fh=[", (defined \$fh ? \$fh : "undef"), "]\\n";\n},
        "fh=[FOO]\n");

# `use Foo VERSION ...`: PPI's \$stmt->version is empty for MODULE versions,
# so the version token must be recognized positionally — and only when no
# operator follows (`use Foo 1.5, 'x'` makes the number a list element).
{
    my $lib = "$dir/lib2";
    mkdir $lib;
    open my $m, '>', "$lib/TVer.pm" or die $!;
    print $m "package TVer;\nour \$VERSION = 9;\n"
           . "sub import { shift; print \@_ ? \"ARGS(\@_)\\n\" : \"NOARGS\\n\" }\n1;\n";
    close $m;
    is(run_cl(qq{use lib "$lib";\nuse TVer 1.0 ();\nprint "done\\n";\n}),
       "done\n", 'use Foo VERSION () still skips import');
    is(run_cl(qq{use lib "$lib";\nuse TVer 1.0 qw(a b);\nprint "done\\n";\n}),
       "ARGS(a b)\ndone\n",
       'use Foo VERSION qw(...) imports the LIST, version dropped');
    is(run_cl(qq{use lib "$lib";\nuse TVer 1.5, "x";\nprint "done\\n";\n}),
       "ARGS(1.5 x)\ndone\n",
       'INVERSE: a comma after the number makes it a plain list element');
}

# ── a statement modifier gates require ────────────────────────────────────
test_cl('require Foo if COND does not run when COND is false',
        qq{require No::Such::Module if 0;\nprint "survived\\n";\n},
        "survived\n");

test_cl('INVERSE: require Foo if COND does run when COND is true',
        qq{require Carp if 1;\n}
      . qq{print defined(&Carp::croak) ? "loaded" : "missing", "\\n";\n},
        "loaded\n");

# ── the shim itself: IO::Handle->new, ->flush, ->autoflush ────────────────
{
    my $f = "$dir/iohandle.txt";
    my $out = run_cl(qq{use IO::Handle ();\n}
                   . qq{my \$fh = IO::Handle->new;\n}
                   . qq{open(\$fh, ">", "$f") or die;\n}
                   . qq{print {\$fh} "one\\n";\n}
                   . qq{\$fh->flush;\n}
                   . qq{open(my \$r, "<", "$f") or die;\n}
                   . qq{print "after-flush=", scalar(<\$r>);\n}
                   . qq{\$fh->autoflush(1);\n}
                   . qq{print {\$fh} "two\\n";\n}
                   . qq{open(my \$r2, "<", "$f") or die;\n}
                   . qq{my \@all = <\$r2>;\n}
                   . qq{print "lines=", scalar(\@all), "\\n";\n});
    is($out, "after-flush=one\nlines=2\n",
       'IO::Handle->new / ->flush / ->autoflush work, and autoflush RESTORES '
     . 'the selection (SelectSaver needs DESTROY, which PCL lacks)');
}

# ── s492c, task #2000: IO::Seekable's getpos/setpos and IO::File::new_tmpfile
# Core FileHandle.pm imports `seek tell getpos setpos` from IO::Seekable BY
# GLOB at load and DIES on the first name with no CODE slot, so `use
# FileHandle;` -- and IPC::Cmd, and everything else that loads it -- died with
# "IO::Seekable::getpos missing at .../FileHandle.pm line 60".  Both names are
# XS in perl (IO.xs's fgetpos/fsetpos and tmpfile(3)); they are plain Perl in
# PCL's lib/IO.pm, which is where the rest of IO.xs's half already lives.
{
    my $out = run_cl(qq{use FileHandle;\n}
                   . qq{open(my \$w, ">", "$dir/fh.txt") or die; print \$w "l1\\nl2\\nl3\\n"; close \$w;\n}
                   . qq{my \$fh = FileHandle->new("< $dir/fh.txt") or die "open: \$!";\n}
                   . qq{my \$first = <\$fh>;\n}
                   . qq{my \$pos = \$fh->getpos;\n}
                   . qq{my \$second = <\$fh>;\n}
                   . qq{\$fh->setpos(\$pos);\n}
                   . qq{my \$again = <\$fh>;\n}
                   . qq{\$fh->close;\n}
                   . qq{print "first=\$first";\n}
                   . qq{print "replay=", (\$again eq \$second ? "ok" : "bad"), "\\n";\n});
    is($out, "first=l1\nreplay=ok\n",
       '#2000: `use FileHandle` loads, and getpos/setpos replay a line');
}

{
    my $out = run_cl(qq{use IO::File;\n}
                   . qq{my \$t = IO::File->new_tmpfile or die "no tmpfile";\n}
                   . qq{print \$t "scratch\\n"; seek(\$t, 0, 0);\n}
                   . qq{my \$back = <\$t>; close \$t;\n}
                   . qq{print "tmpfile=", (\$back eq "scratch\\n" ? "ok" : "bad"), "\\n";\n});
    is($out, "tmpfile=ok\n",
       '... and IO::File->new_tmpfile is a real anonymous read/write handle');
}

# #3262 (s517a): SEEK_END on an anonymous temp file needs its SIZE, and the
# stream is made from a bare descriptor (created, unlinked, wrapped by fd), so
# SBCL's file-length refused it -- "not a stream associated with a file", a raw
# Lisp error out of a builtin.  The size comes from fstat now (perl: 5 / [o!!] / 4).
{
    my $out = run_cl(qq{use IO::File; use Fcntl qw(SEEK_SET SEEK_END);\n}
                   . qq{my \$t = IO::File->new_tmpfile or die; print {\$t} "hello";\n}
                   . qq{seek(\$t, 0, SEEK_END); print tell(\$t), "\\n"; print {\$t} "!!";\n}
                   . qq{seek(\$t, -3, SEEK_END); read(\$t, my \$b, 10); print "[\$b]\\n";\n}
                   . qq{open(my \$g, "+>", undef) or die; print \$g "abcd"; seek(\$g, 0, SEEK_END); print tell(\$g), "\\n";\n});
    is($out, "5\n[o!!]\n4\n", '#3262 SEEK_END on an anonymous temp file (new_tmpfile, open +> undef) takes its size from fstat');
}

# #3023 (s521b): SEEK_END takes EVERY descriptor handle's size from fstat after
# the buffered output is written.  FILE-LENGTH read the size ON DISK, so a
# NAMED file opened `+>` with its five octets still buffered sought to 0 (perl
# 5); the sysopen / File::Temp / `>&`-dup handles of the task are the same path.
# perl 5.40.3: 3 2 / 5 / 3 / 5.
{
    my $out = run_cl(qq{use Fcntl; use File::Temp;\n}
                   . qq{my \$p = "/tmp/pcl-3023-\$\$"; unlink \$p;\n}
                   . qq{sysopen(my \$fh, \$p, O_RDWR|O_CREAT|O_EXCL, 0600) or die; print {\$fh} "abc";\n}
                   . qq{seek(\$fh, 0, 2); print tell(\$fh), " "; seek(\$fh, -1, 2); print tell(\$fh), "\\n";\n}
                   . qq{open(my \$o, "+>", "\$p.o") or die; print {\$o} "xyz12"; seek(\$o, 0, 2); print tell(\$o), "\\n";\n}
                   . qq{open(my \$d, ">&", \$fh) or die; seek(\$d, 0, 2); print tell(\$d), "\\n";\n}
                   . qq{my \$t = File::Temp->new; print {\$t} "hello"; seek(\$t, 0, 2); print tell(\$t), "\\n";\n}
                   . qq{close \$fh; close \$o; close \$d; unlink \$p, "\$p.o";\n});
    is($out, "3 2\n5\n3\n5\n", '#3023 SEEK_END on sysopen / named +> / dup / File::Temp handles takes the size from fstat after the flush');
}

# s552d: IO::Handle::blocking (#2011) and IO::Poll's XS half (IO.xs, lib/IO.pm),
# each compared with THIS host's perl (the poll bits and revents are per OS).
sub perl_vs_cl {
    my ($name, $code) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $want = `$^X $pl_file 2>&1`;
    $want =~ s/^\s*\n//gm;
    is(run_cl($code), $want, $name);
}

# blocking() reads and sets O_NONBLOCK, answering the state BEFORE (1/0), undef
# + EBADF for a closed or in-memory handle.  The base croaked "not implemented".
perl_vs_cl('#2011 IO::Handle::blocking: query, set, the previous state, EBADF (closed, in-memory), a socket',
    qq{use IO::Handle; use Socket;\n}
  . qq{pipe(my \$r, my \$w) or die; my \@o;\n}
  . qq{push \@o, "q=" . \$r->blocking, "set0=" . \$r->blocking(0), "q=" . \$r->blocking;\n}
  . qq{push \@o, "again=" . \$r->blocking(0), "set1=" . \$r->blocking(1), "q=" . \$r->blocking;\n}
  . qq{push \@o, "str=" . \$w->blocking(""), "wq=" . \$w->blocking;\n}
  . qq{close \$r; my \$c = \$r->blocking; push \@o, "closed=" . (defined \$c ? \$c : "undef:" . (\$! + 0));\n}
  . qq{open my \$m, '<', \\"abc"; my \$mm = \$m->blocking; push \@o, "mem=" . (defined \$mm ? \$mm : "undef:" . (\$! + 0));\n}
  . qq{socketpair(my \$s1, my \$s2, AF_UNIX, SOCK_STREAM, 0) or die; push \@o, "sock=" . \$s1->blocking(0) . "," . \$s1->blocking;\n}
  . qq{syswrite(\$s2, "hi"); my \$n = sysread(\$s1, my \$b, 10); push \@o, "ready=\$n:\$b";\n}
  . qq{print join(" ", \@o), "\\n";\n});

# sysread on a NON-blocking descriptor with nothing ready answers undef with
# EAGAIN at once (SBCL's fd-stream would have waited); data, EOF and a
# blocking pipe are unchanged.
perl_vs_cl('#2011 sysread on a non-blocking pipe: EAGAIN when empty, the data when ready, 0 at EOF',
    qq{use IO::Handle;\n}
  . qq{pipe(my \$r, my \$w) or die; \$r->blocking(0);\n}
  . qq{my \$rv = sysread(\$r, my \$buf, 10); print "empty=", (defined \$rv ? \$rv : "undef:" . (\$!{EAGAIN} ? "EAGAIN" : \$! + 0)), "\\n";\n}
  . qq{syswrite(\$w, "xy"); \$rv = sysread(\$r, \$buf, 10); print "ready=\$rv:\$buf\\n";\n}
  . qq{\$rv = sysread(\$r, \$buf, 10); print "again=", (defined \$rv ? \$rv : "undef:" . (\$!{EAGAIN} ? "EAGAIN" : \$! + 0)), "\\n";\n}
  . qq{close \$w; \$rv = sysread(\$r, \$buf, 10); print "eof=", (defined \$rv ? \$rv : "undef"), "\\n";\n});

# The inverse: a BLOCKING descriptor's sysread still WAITS for its data -- a
# child writes after a pause; one that was set non-blocking and back waits too.
perl_vs_cl('#2011 sysread on a BLOCKING pipe (also one set non-blocking and back) waits for a late writer', <<'PL');
use IO::Handle;
for my $flip (0, 1) {
  pipe(my $r, my $w) or die;
  if ($flip) { $r->blocking(0); $r->blocking(1) }
  my $pid = fork; die if !defined $pid;
  if (!$pid) { close $r; select(undef, undef, undef, 0.3); syswrite $w, "late"; exit 0 }
  close $w; my $n = sysread($r, my $buf, 10); waitpid $pid, 0;
  print "flip=$flip n=", (defined $n ? $n : "undef:" . ($! + 0)), " buf=$buf\n";
}
PL

# IO::Poll: the ten event bits, _poll writing revents back into its arguments,
# HUP / NVAL / the empty call, and core IO/Poll.pm's object API over it.  The
# base had neither the constants nor _poll.
perl_vs_cl('IO::Poll (IO.xs half): the POLL* bits, _poll in place, HUP, NVAL, the object API',
    qq{use strict; use warnings; use IO::Handle;\n}
  . qq{use IO::Poll qw(POLLIN POLLOUT POLLERR POLLHUP POLLNVAL POLLPRI POLLRDNORM POLLWRNORM POLLRDBAND POLLWRBAND);\n}
  . qq{print join(" ", POLLIN, POLLPRI, POLLOUT, POLLERR, POLLHUP, POLLNVAL, POLLRDNORM, POLLWRNORM, POLLRDBAND, POLLWRBAND), "\\n";\n}
  . qq{pipe(my \$r, my \$w) or die;\n}
  . qq{my \@p = (fileno \$r, POLLIN, fileno \$w, POLLOUT); my \$n = IO::Poll::_poll(0, \@p); print "n=\$n rev=\@p[1,3]\\n";\n}
  . qq{syswrite \$w, "x"; \@p = (fileno \$r, POLLIN | POLLPRI, fileno \$w, POLLOUT); \$n = IO::Poll::_poll(100, \@p); print "n=\$n rev=\@p[1,3]\\n";\n}
  . qq{close \$w; \@p = (fileno \$r, POLLIN); \$n = IO::Poll::_poll(0, \@p); print "hup n=\$n rev=\$p[1]\\n";\n}
  . qq{\@p = (9999, POLLIN); \$n = IO::Poll::_poll(0, \@p); print "nval n=\$n rev=\$p[1]\\n";\n}
  . qq{\$n = IO::Poll::_poll(10); print "empty n=\$n\\n";\n}
  . qq{pipe(my \$r2, my \$w2) or die; syswrite \$w2, "yy";\n}
  . qq{my \$poll = IO::Poll->new; \$poll->mask(\$r2 => POLLIN); \$poll->mask(\$w2 => POLLOUT);\n}
  . qq{my \$c = \$poll->poll(0.5); print "obj n=\$c in=", scalar(\$poll->handles(POLLIN)), " out=", scalar(\$poll->handles(POLLOUT)), " ev=", \$poll->events(\$r2), "\\n";\n});

# A handle from `open` is an IO::File, whose @ISA reaches IO::Seekable (#7407,
# s555f): seek / tell / getpos / setpos / sysseek / open died "Can't locate
# object method" (the class was IO::Handle).
perl_vs_cl('#7407 $fh->seek / tell / getpos / setpos on a plain handle: lexical, bareword, glob, in-memory, closed, tied, STDIN', <<'PL');
use strict; no warnings; my $f0 = "/tmp/pcl-io-shim-seek-$$"; open my $o, '>', $f0 or die; print $o "line1\nline2\nline3\n"; close $o;
sub t { my ($n, $c) = @_; my @r = eval { $c->() }; my $e = $@; $e =~ s/ at .*//s; $e =~ s/ \(perhaps.*//s; print "$n: ", ($e ne '' ? "DIED $e" : join('|', @r)), "\n" }
open my $f, '<', $f0 or die; <$f>;
t tell => sub { ($f->tell, $f->seek(0, 0), scalar <$f>) =~ s/\n//r };
t pos => sub { my $p = $f->getpos; <$f>; my $r = $f->setpos($p); my $l = <$f>; chomp $l; ($r, $l) };
t sysseek => sub { $f->sysseek(3, 0) };
t can => sub { map { $f->can($_) ? "can" : "no" } qw(seek tell getpos setpos print open nosuch) };
t nosuch => sub { $f->nosuch }; t usage => sub { $f->seek(1) };
open FH, '<', $f0 or die; <FH>; t bare => sub { (FH->tell, FH->seek(0, 0), FH->tell, *FH->tell, (\*FH)->tell) };
t stdin => sub { STDIN->can('seek') ? 1 : 0 };
t mem => sub { open my $m, '<', \"abc\ndef\n" or die; <$m>; ($m->tell, $m->seek(1, 0), $m->getline) =~ s/\n//r };
t closed => sub { open my $c, '<', $f0; close $c; ($c->tell, $c->seek(0, 0) ? 1 : 0) };
{ package TH; sub TIEHANDLE { bless {}, shift } sub TELL { "T-tell" } sub SEEK { "T-seek @_[1,2]" } }
t tied => sub { tie *TFH, 'TH'; ((\*TFH)->tell, (\*TFH)->seek(4, 1), TFH->tell) };
unlink $f0;
PL

# IO::Handle::sync is fsync(2) (#7446, s555f): it croaked "no fsync", so
# File::AtomicWrite wrote no file.  The errno where it fails is perl's.
perl_vs_cl('#7446 $fh->sync: a file, File::Temp, a read handle, a directory; EINVAL for /dev/null, a pipe, a closed handle; EBADF in memory', <<'PL');
use strict; no warnings; use IO::Handle; use File::Temp; my $f0 = "/tmp/pcl-io-shim-sync-$$";
sub t { my ($n, $c) = @_; my $r = eval { $c->() }; my $en = defined $r ? "" : " errno=" . (0 + $!); print "$n: ", ($@ ? "DIED" : $r // 'undef'), $@ ? "" : $en, "\n" }
open my $f, '>', $f0 or die; print $f "xyz"; t file => sub { $f->sync }; close $f; print "size ", -s $f0, "\n";
t temp => sub { my $t = File::Temp->new; print $t "x"; $t->sync };
t read => sub { open my $r, '<', $f0 or die; $r->sync }; t dir => sub { open my $d, '<', '/tmp' or die; $d->sync };
t null => sub { open my $n, '>', '/dev/null' or die; $n->sync }; t pipe => sub { pipe(my $r, my $w) or die; $w->sync };
t closed => sub { open my $c, '<', $f0 or die; close $c; $c->sync }; t mem => sub { open my $m, '>', \my $b or die; $m->sync };
t bare => sub { open FH, '>', $f0 or die; FH->sync }; t usage => sub { $f->sync(1) };
unlink $f0;
PL
