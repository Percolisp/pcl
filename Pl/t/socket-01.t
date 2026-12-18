#!/usr/bin/env perl
# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# Regression tests for socket support (AF_INET / AF_UNIX, SOCK_STREAM / SOCK_DGRAM).
#
# The address-packing helpers (inet_aton/inet_ntoa/sockaddr_in/…) are pure Perl
# in lib/Socket.pm; the core builtins (socket/bind/connect/listen/accept/send/
# recv/shutdown/getsockname/getpeername/getprotobyname/setsockopt) are runtime
# functions backed by sb-bsd-sockets.  See docs/socket-impl-plan.md.
#
# Every case is checked DIFFERENTIALLY against real perl (which uses its own XS
# Socket).  The TCP cases use a single-process ephemeral-port loopback (server
# bind+listen, client connect, accept) so they need no fork and no fixed port —
# deterministic and safe under `prove -j8`.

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

# Differential: run the snippet through real perl and through PCL, compare.
sub test_sock {
    my ($name, $code) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $perl_out = `perl $file 2>&1`;
    my $cl_out   = run_cl($code);
    is($cl_out, $perl_out, $name) or diag("Perl: [$perl_out]\nCL:   [$cl_out]");
}

# --- Socket.pm address helpers (pure Perl, pack/unpack) ----------------------
test_sock('inet_aton/inet_ntoa round-trip and sockaddr_in pack/unpack',
    'use Socket;
     my $a = inet_aton("127.0.0.1");
     print inet_ntoa($a), "\n";
     my $sa = sockaddr_in(8080, $a);
     my ($port, $addr) = sockaddr_in($sa);
     print "$port ", inet_ntoa($addr), "\n";
     print AF_INET, " ", SOCK_STREAM, " ", SO_REUSEADDR, "\n";
     print inet_ntoa(INADDR_LOOPBACK), "\n";');

# --- full TCP loopback in one process ---------------------------------------
test_sock('TCP loopback: socket/bind/listen/connect/accept + bidirectional I/O',
    'use Socket;
     socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die "socket: $!";
     setsockopt($srv, SOL_SOCKET, SO_REUSEADDR, 1);
     bind($srv, sockaddr_in(0, INADDR_LOOPBACK)) or die "bind: $!";
     listen($srv, 5) or die "listen: $!";
     my ($port, $host) = sockaddr_in(getsockname($srv));
     print "port_positive ", ($port > 0 ? 1 : 0), "\n";
     print "host ", inet_ntoa($host), "\n";
     socket(my $cli, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die "socket2: $!";
     connect($cli, sockaddr_in($port, INADDR_LOOPBACK)) or die "connect: $!";
     accept(my $acc, $srv) or die "accept: $!";
     my ($cport, $caddr) = sockaddr_in(getpeername($acc));
     print "peer ", inet_ntoa($caddr), "\n";
     syswrite($cli, "ping\n");
     my $l1 = <$acc>;
     print "server_got $l1";
     syswrite($acc, "pong\n");
     my $l2 = <$cli>;
     print "client_got $l2";
     close $cli; close $acc; close $srv;
     print "done\n";');

# --- send/recv over a connected TCP socket ----------------------------------
test_sock('send/recv truncates to the bytes actually received',
    'use Socket;
     socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     setsockopt($srv, SOL_SOCKET, SO_REUSEADDR, 1);
     bind($srv, sockaddr_in(0, INADDR_LOOPBACK)) or die;
     listen($srv, 5) or die;
     my ($port) = sockaddr_in(getsockname($srv));
     socket(my $cli, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     connect($cli, sockaddr_in($port, INADDR_LOOPBACK)) or die;
     accept(my $acc, $srv) or die;
     send($cli, "data42\n", 0);
     my $buf;
     recv($acc, $buf, 16, 0);
     print "recv_got $buf";
     print "len ", length($buf), "\n";
     close $cli; close $acc; close $srv;
     print "ok\n";');

# --- failure modes set $! and return false ----------------------------------
test_sock('connect to a closed port fails and sets $!',
    'use Socket;
     socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     setsockopt($srv, SOL_SOCKET, SO_REUSEADDR, 1);
     bind($srv, sockaddr_in(0, INADDR_LOOPBACK)) or die;
     listen($srv, 1) or die;
     my ($port) = sockaddr_in(getsockname($srv));
     close $srv;
     socket(my $cli, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     my $ok = connect($cli, sockaddr_in($port, INADDR_LOOPBACK));
     print "connect_failed ", ($ok ? 0 : 1), "\n";');

# --- core Net::Ping's import list (#6146, s550f) -----------------------------
# Net::Ping's own `use Socket` lines, then the :addrinfo tag and the numeric
# getaddrinfo / getnameinfo shapes it calls (no name or service database: the
# answers do not depend on the machine).  A name Socket lacks still dies at
# the import, naming it.
test_sock('Socket exports what core Net::Ping imports (IP_TOS IP_TTL getnameinfo, :addrinfo)',
    'use Socket 2.007;
     use Socket qw( SOCK_DGRAM SOCK_STREAM SOCK_RAW AF_INET PF_INET IPPROTO_TCP
                    SOL_SOCKET SO_ERROR SO_BROADCAST IPPROTO_IP IP_TOS IP_TTL
                    inet_ntoa inet_aton getnameinfo sockaddr_in );
     use Socket qw(:addrinfo IPPROTO_ICMP unpack_sockaddr_in);
     print join(" ", IP_TOS, IP_TTL, IPPROTO_ICMP, AI_NUMERICHOST, AI_PASSIVE,
                NI_NUMERICHOST, NI_NUMERICSERV, NIx_NOSERV, EAI_NONAME), "\n";
     my $sa = sockaddr_in(80, inet_aton("127.0.0.1"));
     my ($err, $host, $serv) = getnameinfo($sa, NI_NUMERICHOST | NI_NUMERICSERV);
     print "gni err=[", $err + 0, "|$err] $host $serv\n";
     ($err, $host, $serv) = getnameinfo($sa, NI_NUMERICHOST, NIx_NOSERV);
     print "gni noserv $host ", defined $serv ? "d" : "u", "\n";
     my ($e2, @r) = getaddrinfo("127.0.0.1", 80, { socktype => SOCK_STREAM, flags => AI_NUMERICHOST });
     my ($p, $a) = unpack_sockaddr_in($r[0]{addr});
     print "gai err=[", $e2 + 0, "] n=", scalar(@r), " $r[0]{family} $r[0]{socktype} $r[0]{protocol} ", inet_ntoa($a), ":$p\n";
     my ($e3) = getaddrinfo("no.such.invalid", 80, { flags => AI_NUMERICHOST });
     print "gai bad=[", $e3 + 0, "|$e3]\n";
     print "def ", (defined &Socket::EAI_BADHINTS ? 1 : 0), " exists ", (exists &Socket::EAI_BADHINTS ? 1 : 0), "\n";
     eval "use Socket qw(NO_SUCH_NAME); 1" or print "import: ", $@ =~ /"NO_SUCH_NAME" is not exported by the Socket module/ ? "dies" : "?", "\n";');

# --- a read after a REFUSED non-blocking connect (#6146, s550f) -------------
# Net::Ping's tcp ping connects non-blocking and reads one byte: the refusal
# arrives as the read's errno.  sysread / read / readline set $! to
# ECONNREFUSED as perl does (it was left 0); getc's failure is EBADF, perl's
# do_eof exit.
test_sock('a read after a refused non-blocking connect sets $! (sysread read readline; getc EBADF)',
    'use Socket;
     use Fcntl qw(F_GETFL F_SETFL O_NONBLOCK);
     use POSIX qw(ECONNREFUSED EBADF);
     socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     bind($srv, sockaddr_in(0, INADDR_LOOPBACK)) or die;
     listen($srv, 1) or die;
     my ($port) = sockaddr_in(getsockname($srv));
     close $srv;
     sub refused {
       socket(my $fh, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
       fcntl($fh, F_SETFL, fcntl($fh, F_GETFL, 0) | O_NONBLOCK);
       connect($fh, sockaddr_in($port, INADDR_LOOPBACK));
       my $w = ""; vec($w, fileno($fh), 1) = 1;
       select(undef, my $wo = $w, undef, 2);
       return $fh;
     }
     my $buf;
     my $s = refused(); $! = 0; my $r = sysread($s, $buf, 1);
     print "sysread ", defined $r ? $r : "u", " refused=", ($! == ECONNREFUSED ? 1 : 0), "\n";
     $! = 0; $r = sysread($s, $buf, 1);
     print "again ", defined $r ? $r : "u", " errno=", $! + 0, "\n";
     $s = refused(); $! = 0; $r = read($s, $buf, 4);
     print "read ", defined $r ? $r : "u", " refused=", ($! == ECONNREFUSED ? 1 : 0), "\n";
     $s = refused(); $! = 0; my $l = <$s>;
     print "readline ", defined $l ? "d" : "u", " refused=", ($! == ECONNREFUSED ? 1 : 0), "\n";
     $s = refused(); $! = 0; my $c = getc($s);
     print "getc ", defined $c ? "d" : "u", " ebadf=", ($! == EBADF ? 1 : 0), "\n";');

# --- setsockopt / getsockopt are the system calls (#6146, s550f) -----------
# Only SO_REUSEADDR was wired: every other option (Net::Ping's IP_TTL /
# IP_TOS) succeeded as a silent no-op, getsockopt ignored the LEVEL and read
# 0.  A number OPTVAL is a native int (a stringified one too, GH #18642; a
# boolean), a string its bytes (a dualvar's string half: pp_ssockopt's
# SvPOK); getsockopt answers the bytes the call wrote; a failure is undef
# with $!.
test_sock('setsockopt / getsockopt reach the system call (IP_TTL IP_TOS SO_KEEPALIVE TCP_NODELAY, a failure)',
    'use Socket qw(:DEFAULT IPPROTO_IP IP_TTL IP_TOS SO_KEEPALIVE SO_LINGER IPPROTO_TCP TCP_NODELAY);
     socket(my $s, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     sub get_i { unpack("i", getsockopt($s, $_[0], $_[1])) }
     print "ttl ", (setsockopt($s, IPPROTO_IP, IP_TTL, 7) ? 1 : 0), " ", get_i(IPPROTO_IP, IP_TTL), "\n";
     my $t = 9; my $str = "$t";
     print "ttl-str ", (setsockopt($s, IPPROTO_IP, IP_TTL, $t) ? 1 : 0), " ", get_i(IPPROTO_IP, IP_TTL), "\n";
     print "tos ", (setsockopt($s, IPPROTO_IP, IP_TOS, pack("I", 16)) ? 1 : 0), " ", get_i(IPPROTO_IP, IP_TOS), "\n";
     print "keepalive ", setsockopt($s, SOL_SOCKET, SO_KEEPALIVE, 1), " ", get_i(SOL_SOCKET, SO_KEEPALIVE), "\n";
     print "nodelay ", get_i(IPPROTO_TCP, TCP_NODELAY), " ", (setsockopt($s, IPPROTO_TCP, TCP_NODELAY, 1) ? 1 : 0), " ", get_i(IPPROTO_TCP, TCP_NODELAY), "\n";
     print "linger ", length(getsockopt($s, SOL_SOCKET, SO_LINGER)), "\n";
     print "bool ", (setsockopt($s, SOL_SOCKET, SO_REUSEADDR, !1) ? 1 : 0), " ", get_i(SOL_SOCKET, SO_REUSEADDR), " ", (setsockopt($s, SOL_SOCKET, SO_REUSEADDR, !0) ? 1 : 0), " ", get_i(SOL_SOCKET, SO_REUSEADDR), "\n";
     use Scalar::Util qw(dualvar);
     print "dual-str ", (setsockopt($s, SOL_SOCKET, SO_REUSEADDR, dualvar(1, "")) ? 1 : 0), " str ", (setsockopt($s, SOL_SOCKET, SO_REUSEADDR, "1") ? 1 : 0), "\n";
     $! = 0; my $r = setsockopt($s, 9999, 1, 1);
     print "bad ", (defined $r ? "d" : "u"), " ", ($! ? 1 : 0), "\n";
     $! = 0; my $g = getsockopt($s, 9999, 1);
     print "bad-get ", (defined $g ? "d" : "u"), " ", ($! ? 1 : 0), "\n";');

# --- A closed stream leaves the line-count table (#6523, s551c) -------------
# The table `$.` reads (*p-fh-lines*) is a PLAIN table, and its entry kept
# every stream ever read alive: a socket's explicit close and an implicit
# close (a scope exit, a reopen) left theirs, so a server kept one closed
# socket stream per connection (822 MB at 1.56 M requests) that no collection
# could take.  A MECHANISM row: the program runs, then the table is counted
# (the Lisp form appended after it).  400 loopback connections closed
# explicitly leave none; 600 handles closed by their scope stay under the
# prune bound (256, doubling from what is left).  The 1754e489 base counts
# 1400.
sub run_cl_then {
    my ($code, $form) = @_;
    my ($fh, $pl_file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $code;
    close $fh;
    my $cl_code = PCLCore::transpile(qq{$pl2cl $pl_file}) . "\n$form\n";
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $output = `sbcl @sbcl_rt --load $cl_file 2>&1`;
    $output =~ s/^;.*\n//gm;
    $output =~ s/^PCL Runtime loaded\n//gm;
    $output =~ s/^\s*\n//gm;
    return $output;
}
is(run_cl_then(<<'PL', <<'LISP'), "got 400 600\npins lines=bounded eof=bounded\n",
use Socket; use File::Temp qw(tempfile);
my ($tfh, $tf) = tempfile(UNLINK => 1); print $tfh "line\n" x 3; close $tfh;
socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
setsockopt($srv, SOL_SOCKET, SO_REUSEADDR, 1);
bind($srv, sockaddr_in(0, INADDR_LOOPBACK)) or die; listen($srv, 5) or die;
my ($port) = sockaddr_in(getsockname($srv));
my ($got, $files) = (0, 0);
for my $i (1 .. 400) {
    socket(my $c, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
    connect($c, sockaddr_in($port, INADDR_LOOPBACK)) or die "connect: $!";
    accept(my $s, $srv) or die "accept: $!";
    my $old = select($c); $| = 1; select($s); $| = 1; select($old);
    print $c "ping $i\n"; my $line = <$s>; $got++ if $line eq "ping $i\n";
    print $s "pong\n"; my $r = <$c>;
    close $s; close $c;
}
for my $i (1 .. 600) { open(my $fh, "<", $tf) or die; my $l = <$fh>; $files++ if $l eq "line\n" }
print "got $got $files\n";
PL
(format t "pins lines=~a eof=~a~%"
        (let ((n (hash-table-count pcl::*p-fh-lines*))) (if (<= n 257) "bounded" n))
        (let ((n (hash-table-count pcl::*p-eof-seen*))) (if (<= n 257) "bounded" n)))
LISP
    '#6523: an explicitly closed socket and a scope-closed handle leave the line-count table');

# --- A socket dropped without close gives its descriptor back (#6522, s551c) --
# The stream cache *p-socket-streams* was a STRONG table, and making a socket's
# stream cancels the socket object's own finalizer (sb-bsd-sockets): a socket
# read or written once and dropped unclosed kept its descriptor for good, so a
# server whose accepted socket is a loop lexical died `Too many open files'
# after `ulimit -n' connections.  The cache is weak in the socket and the
# stream closes its descriptor when collected (:auto-close), so the
# descriptor comes back at the descriptor trigger, as a dropped file
# handle's.  Under `ulimit -n 64': 300 connections whose two sockets are
# dropped unclosed, while the first pair, KEPT, still works at the end.
# Differential (perl under the same limit); the 1754e489 base dies at the
# 30th connection.
{
    my $prog = <<'PL';
use strict; use warnings; use Socket;
socket(my $srv, PF_INET, SOCK_STREAM, getprotobyname('tcp')) or die "socket: $!";
setsockopt($srv, SOL_SOCKET, SO_REUSEADDR, 1);
bind($srv, pack_sockaddr_in(0, inet_aton('127.0.0.1'))) or die "bind: $!";
listen($srv, 64) or die "listen: $!";
my ($port) = unpack_sockaddr_in(getsockname($srv));
my ($got, @keep) = (0);
for my $i (1 .. 300) {
    socket(my $cl, PF_INET, SOCK_STREAM, getprotobyname('tcp')) or die "socket $i: $!";
    connect($cl, pack_sockaddr_in($port, inet_aton('127.0.0.1'))) or die "connect $i: $!";
    accept(my $c, $srv) or die "accept $i: $!";
    my $o = select($cl); $| = 1; select($c); $| = 1; select($o);
    print $cl "hi $i\n"; my $l = <$c>; print $c "ok\n"; my $r = <$cl>;
    $got++ if $l eq "hi $i\n" && $r eq "ok\n";
    @keep = ($c, $cl) if $i == 1;
}
my ($c, $cl) = @keep;
print $c "late\n"; my $l = <$cl>;
print "served $got kept ", (defined fileno($c) ? "open" : "closed"), " $l";
PL
    my ($perl_out, $cl_out) = run_both_ulimit64($prog);
    is($cl_out, $perl_out, '#6522: ulimit -n 64, 300 connections dropped unclosed; the kept pair still works');
}

# PROG under real perl and under PCL, each with the soft descriptor limit 64.
sub run_both_ulimit64 {
    my ($prog) = @_;
    my ($fh, $file) = tempfile(SUFFIX => '.pl', UNLINK => 1);
    print $fh $prog;
    close $fh;
    my $perl_out = `sh -c 'ulimit -S -n 64; exec perl $file' 2>&1`;
    my $cl_code = PCLCore::transpile(qq{$pl2cl $file});
    my ($cl_fh, $cl_file) = tempfile(SUFFIX => '.lisp', UNLINK => 1);
    print $cl_fh $cl_code;
    close $cl_fh;
    my $cl_out = `sh -c 'ulimit -S -n 64; exec sbcl @sbcl_rt --load $cl_file' 2>&1`;
    $cl_out =~ s/^;.*\n//gm;
    $cl_out =~ s/^PCL Runtime loaded\n//gm;
    $cl_out =~ s/^\s*\n//gm;
    return ($perl_out, $cl_out);
}

# --- socketpair has the openers' descriptor retry too (s552 review of #6522) --
# socket and accept ran under %p-with-fd-retry, socketpair (an emulation over
# a loopback listener) did not: a pair dropped unclosed never gave its two
# descriptors back.  Under `ulimit -n 64': 300 pairs dropped, every other one
# written and read first, the first pair KEPT and still working at the end.
# Differential; the ad838cc9 base dies at the 30th pair.
{
    my ($perl_out, $cl_out) = run_both_ulimit64(<<'PL');
use strict; use warnings; use Socket;
my ($used, $unused, @keep) = (0, 0);
for my $i (1 .. 300) {
    socketpair(my $x, my $y, AF_UNIX, SOCK_STREAM, PF_UNSPEC) or die "socketpair $i: $!";
    if ($i % 2) {
        my $o = select($x); $| = 1; select($o);
        print $x "x$i\n"; my $l = <$y>; $used++ if $l eq "x$i\n";
    } else { $unused++ }
    @keep = ($x, $y) if $i == 1;
}
my ($x, $y) = @keep;
print $x "late\n"; my $l = <$y>;
print "pairs $used used $unused unused, kept ", (defined fileno($x) ? "open" : "closed"), " $l";
PL
    is($cl_out, $perl_out, 'socketpair under ulimit -n 64: 300 pairs dropped unclosed; the kept pair still works');
}

done_testing();
