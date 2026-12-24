# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

package IO;

# PCL shim for core IO.pm.
#
# In perl, IO.pm is two things: a convenience loader (`use IO qw(Handle File)`)
# and `XSLoader::load 'IO'`, which installs the XS half of IO::Handle into that
# package.  PCL has no IO.so, so `use IO::Handle` — core's own pure-Perl file,
# which starts with `use IO ()` — died with
#   Can't locate loadable object for module IO in @INC
# and took every module that autoflushes or dups a handle with it (all 23 of
# Capture-Tiny's test files, task #197).
#
# This file supplies that XS half in plain Perl.  Core's IO/Handle.pm is then
# used UNCHANGED on top of it, which is the point: the shim is the missing data
# (the C-level subs), not a reimplementation of the module.
#
# Anything that cannot be expressed without the C layer croaks by name rather
# than returning a plausible value (CLAUDE.md rule 12).

use strict;
use warnings;
use Carp ();

our $VERSION = "1.55";

sub import {
    shift;
    # Same loader as core: `use IO qw(Handle File)` pulls in IO::Handle,
    # IO::File.  Parameterless `use IO` is deprecated in perl but still loads
    # the historical set.
    my @l = @_ ? @_ : qw(Handle Seekable File Pipe Socket Dir);
    eval join("", map { "require IO::" . (/(\w+)/)[0] . ";\n" } @l)
      or Carp::croak($@);
}

package IO::Handle;

use Carp ();

#--------------------------------------------------------------------------#
# Constants (IO.xs supplies these; IO/Handle.pm re-exports them)
#--------------------------------------------------------------------------#

sub SEEK_SET () { 0 }
sub SEEK_CUR () { 1 }
sub SEEK_END () { 2 }

sub _IOFBF () { 0 }
sub _IOLBF () { 1 }
sub _IONBF () { 2 }

#--------------------------------------------------------------------------#
# Flushing and buffering
#--------------------------------------------------------------------------#

# The pre-XS pure-Perl flush, and still exact: assigning a true value to $|
# flushes the currently selected handle.  Returns perl's "0 but true".
sub flush {
    @_ == 1 or Carp::croak('usage: $io->flush()');
    my ($io) = @_;
    my $old  = select($io);
    my $prev = $|;
    $| = 1;
    $| = $prev;
    select($old);
    return "0 but true";
}

# setbuf/setvbuf select a buffering DISCIPLINE.  PCL exposes exactly one knob
# for that, $| (flush after every write), so the unbuffered and line-buffered
# modes map onto autoflush and the fully-buffered mode maps onto its absence.
# The buffer argument is perl's caller-supplied storage; PCL owns its buffers,
# so it is accepted and ignored — same observable behaviour, no C buffer.
sub setvbuf {
    @_ == 4 or Carp::croak('usage: $io->setvbuf(BUF, TYPE, SIZE)');
    my ($io, undef, $type, undef) = @_;
    $io->autoflush($type == _IOFBF() ? 0 : 1);
    return "0 but true";
}

sub setbuf {
    ( @_ == 1 or @_ == 2 ) or Carp::croak('usage: $io->setbuf([BUF])');
    my ($io) = @_;
    $io->autoflush(0);
    return "0 but true";
}

#--------------------------------------------------------------------------#
# Line input
#--------------------------------------------------------------------------#

sub getline {
    @_ == 1 or Carp::croak('usage: $io->getline()');
    my ($io) = @_;
    return scalar <$io>;
}

sub getlines {
    @_ == 1 or Carp::croak('usage: $io->getlines()');
    wantarray or Carp::croak('Can\'t call $io->getlines in a scalar context');
    my ($io) = @_;
    return <$io>;
}

# gets() is perl's deprecated spelling of getline().
sub gets {
    my ($io) = @_;
    return $io->getline;
}

#--------------------------------------------------------------------------#
# Error state
#--------------------------------------------------------------------------#

# perl latches a sticky error flag in the C FILE*; PCL has no such flag — a
# failed read/write reports itself at the call, through a false return and $!.
# So there is never a latched error to report or to clear, and both of these
# answer that honestly (0 = "no error", perl's own success value for clearerr).
sub error    { 0 }
sub clearerr { 0 }

#--------------------------------------------------------------------------#
# Blocking mode
#--------------------------------------------------------------------------#

# IO.xs's io_blocking: the descriptor's O_NONBLOCK flag, read and, with an
# argument, set (true: blocking, false: non-blocking).  The answer is the
# state BEFORE -- 1 or 0 -- or undef with $! (#2011, s552d).  The runtime
# reads the flag; a read on a non-blocking handle still WAITS for its first
# byte where perl answers undef with EAGAIN (docs/not-supported.md
# ns-nonblocking-read).
sub blocking {
    my $fh = shift;
    return @_ ? builtin::blocking($fh, $_[0] ? 1 : 0) : builtin::blocking($fh);
}

# PCL does not implement taint mode, so no handle is ever tainted and there is
# nothing to untaint: 0 is perl's success value.
sub untaint { 0 }

# IO.xs's io_sync: fsync(2) on the handle's descriptor (#7446).  "0 but true",
# or undef with $!.  What the handle still holds is written first; perl leaves
# it in its buffer (docs/not-supported.md ns-sync-flushes).
sub sync {
    @_ == 1 or Carp::croak('usage: $io->sync()');
    return builtin::fsync($_[0]);
}

#--------------------------------------------------------------------------#
# Not expressible without the C layer — these croak rather than lie
#--------------------------------------------------------------------------#

sub ungetc {
    Carp::croak('IO::Handle::ungetc is not implemented under PCL');
}

#--------------------------------------------------------------------------#
# IO::Seekable's XS half (task #2000)
#--------------------------------------------------------------------------#
# Core FileHandle.pm imports `seek tell getpos setpos` from IO::Seekable BY
# GLOB at load and DIES on the first name with no CODE slot, so the two that
# are XS in perl (IO.xs's fgetpos/fsetpos) took `use FileHandle;` -- and
# IPC::Cmd, and everything else that loads it -- down with them:
#     IO::Seekable::getpos missing at .../FileHandle.pm line 60
# perl's own position token is opaque and in practice is the byte offset, so
# these are `tell` and `seek(..., SEEK_SET)`, which is what perl's documented
# contract ("the value is only useful to setpos") allows.

package IO::Seekable;

sub getpos {
    my $fh = shift;
    my $pos = CORE::tell($fh);
    return $pos < 0 ? undef : $pos;
}

sub setpos {
    my ($fh, $pos) = @_;
    return undef if !defined $pos;
    return CORE::seek($fh, $pos, 0) ? "0 but true" : undef;   # IO.xs: a SysRet
}

#--------------------------------------------------------------------------#
# IO::File's XS half (task #2000, the name after getpos in the same list)
#--------------------------------------------------------------------------#

package IO::File;

# tmpfile(3): an anonymous read/write handle that disappears when it is
# closed.  perl's is XS; the portable spelling is a temp file opened and then
# UNLINKED while the handle is still open, which is what tmpfile(3) itself
# does on Unix.
sub new_tmpfile {
    my $class = shift || 'IO::File';
    require File::Temp;
    my ($fh, $name) = File::Temp::tempfile();
    return undef if !$fh;
    unlink $name;
    bless $fh, ref($class) || $class;
    return $fh;
}

#--------------------------------------------------------------------------#
# IO::Poll's XS half (s552d): the POLL* constants and _poll
#--------------------------------------------------------------------------#

package IO::Poll;

# The numbers poll(2) sees.  SBCL's grovel answers what it has
# (builtin::poll_constant); the rest come from the platform's <poll.h>,
# per OS (the shape of lib/Socket.pm's table).  Linux: asm-generic/poll.h;
# macOS: sys/poll.h, where POLLWRNORM is POLLOUT.  perl's IO::Poll on Linux
# has no POLLNORM (`IO::Poll::POLLNORM` is an undefined sub there too).
my %POLL_OS = (
    linux  => { POLLIN => 0x001, POLLPRI => 0x002, POLLOUT => 0x004,
                POLLERR => 0x008, POLLHUP => 0x010, POLLNVAL => 0x020,
                POLLRDNORM => 0x040, POLLRDBAND => 0x080,
                POLLWRNORM => 0x100, POLLWRBAND => 0x200 },
    darwin => { POLLIN => 0x001, POLLPRI => 0x002, POLLOUT => 0x004,
                POLLERR => 0x008, POLLHUP => 0x010, POLLNVAL => 0x020,
                POLLRDNORM => 0x040, POLLRDBAND => 0x080,
                POLLWRNORM => 0x004, POLLWRBAND => 0x100 },
);
for my $name (qw(POLLIN POLLPRI POLLOUT POLLERR POLLHUP POLLNVAL
                 POLLRDNORM POLLWRNORM POLLRDBAND POLLWRBAND)) {
    my $v = builtin::poll_constant($name);
    $v = $POLL_OS{$^O}{$name} if !defined $v;
    no strict 'refs';
    if (defined $v) {
        *{"IO::Poll::$name"} = sub () { $v };
    }
    else {
        *{"IO::Poll::$name"} = sub () {
            Carp::croak("IO::Poll::$name: PCL knows no value of it on $^O");
        };
    }
}

# _poll(TIMEOUT_MS, FD, EVENTS, FD, EVENTS, ...): poll(2); on success each
# EVENTS argument is overwritten with its revents (and each FD rewritten),
# as IO.xs does through ST(i).  Answers poll's count, -1 with $! on failure.
sub _poll {
    my $timeout = shift;
    my ($ret, @out) = builtin::poll($timeout, @_);
    if ($ret >= 0) {
        $_[$_] = $out[$_] for 0 .. $#out;
    }
    return $ret;
}

1;
