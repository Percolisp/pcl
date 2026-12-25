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

# --- the Socket names core IO::Socket::IP and Mojolicious import (#6635, s552d) --
# inet_pton / inet_ntop (glibc's text forms: no leading zero in a dotted quad,
# one `::`, a dotted tail, the longest zero run compressed), sockaddr_in6,
# sockaddr_family, the :crlf tag, the three per-OS options, and the dies of
# malformed arguments (perl's value, not its text).  Main dies at the import.
test_sock('Socket: inet_pton / inet_ntop / sockaddr_in6 / sockaddr_family / :crlf / SO_REUSEPORT IPV6_V6ONLY SO_PROTOCOL (#6635)',
    'use Socket qw(:DEFAULT inet_pton inet_ntop IPV6_V6ONLY :crlf);
     for my $s ("127.0.0.1", "256.1.1.1", "01.2.3.4", "1.2.3.4.", "1.2.3") {
       my $r = inet_pton(AF_INET, $s); print "4 $s ", defined $r ? inet_ntop(AF_INET, $r) : "undef", "\n" }
     for my $s ("::1", "::", "1::", "1:2:3:4:5:6:7::", "::ffff:1.2.3.4", "::1.2.3.4", "1:0:0:2:0:0:0:3",
                "2001:0db8:0000:0000:0000:ff00:0042:8329", "1::2::3", ":::", "1:", "::12345", "::1.2.3.256", "1:2:3:4:5:6:7:8::") {
       my $r = inet_pton(AF_INET6, $s); print "6 $s ", defined $r ? unpack("H*", $r) . " " . inet_ntop(AF_INET6, $r) : "undef", "\n" }
     my $sa = pack_sockaddr_in6(8080, inet_pton(AF_INET6, "fe80::1"), 3, 7);
     my @u = unpack_sockaddr_in6($sa);
     print unpack("H*", $sa), " ", sockaddr_family($sa), " $u[0] $u[2] $u[3] ", inet_ntop(AF_INET6, scalar unpack_sockaddr_in6($sa)), "\n";
     print sockaddr_family(pack_sockaddr_in(80, inet_aton("127.0.0.1"))), " ", unpack("H*", CR . LF . CRLF . $CRLF), "\n";
     print join(" ", SO_REUSEPORT, IPV6_V6ONLY, SO_PROTOCOL), "\n";
     for my $c (sub { inet_pton(99, "1.2.3.4") }, sub { inet_ntop(AF_INET, "abc") }, sub { sockaddr_family("x") },
                sub { pack_sockaddr_in6(1, "abc") }, sub { unpack_sockaddr_in6("x" x 27) }, sub { my $x = sockaddr_in6($sa) }) {
       print eval { $c->(); 1 } ? "lived" : "died", "\n" }');

test_sock('setsockopt SO_REUSEPORT: a second listener on the same port; SO_PROTOCOL reads 6 / 17 (#6635)',
    'use Socket;
     sub l { my ($p, $reuse) = @_;
       socket(my $s, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
       setsockopt($s, SOL_SOCKET, SO_REUSEPORT, 1) or die "set: $!" if $reuse;
       return (bind($s, pack_sockaddr_in($p, inet_aton("127.0.0.1"))) && listen($s, 5)) ? $s : undef }
     my $a = l(0, 1); my ($port) = unpack_sockaddr_in(getsockname($a));
     print "get ", unpack("i", getsockopt($a, SOL_SOCKET, SO_REUSEPORT)), "\n";
     print "second ", (l($port, 1) ? "bound" : "refused"), " third ", (l($port, 0) ? "bound" : "refused"), "\n";
     socket(my $u, PF_INET, SOCK_DGRAM, getprotobyname("udp")) or die;
     print "proto ", unpack("i", getsockopt($a, SOL_SOCKET, SO_PROTOCOL)), " ", unpack("i", getsockopt($u, SOL_SOCKET, SO_PROTOCOL)), "\n";');

# --- a socket PCL cannot make FAILS, never another kind (#6702, s552d) ----------
# AF_INET6 made an IPv4 socket and answered true, SOCK_RAW a stream (rule 12).
# Now the failure a host without the family gives.  Not differential: perl
# makes the IPv6 socket (docs/not-supported.md ns-socket-subset).
is(run_cl('use Socket; use POSIX qw(EAFNOSUPPORT ESOCKTNOSUPPORT);
           print socket(my $s, PF_INET6, SOCK_STREAM, 0) ? "made" : "failed", " ", ($! == EAFNOSUPPORT ? "EAFNOSUPPORT" : 0 + $!), "\n";
           print socket(my $r, PF_INET, SOCK_RAW, 1) ? "made" : "failed", " ", ($! == ESOCKTNOSUPPORT ? "ESOCKTNOSUPPORT" : 0 + $!), "\n";
           print socket(my $t, PF_INET, SOCK_STREAM, 0) ? "made" : "failed", "\n";'),
   "failed EAFNOSUPPORT\nfailed ESOCKTNOSUPPORT\nmade\n",
   'socket(AF_INET6) / socket(SOCK_RAW) fail with EAFNOSUPPORT / ESOCKTNOSUPPORT instead of making an IPv4 stream (#6702)');

# --- the socket numbers are the OS's own, from ONE source (#6701, s552d) --------
# lib/Socket.pm types no number the OS sees: its constants and the socket
# builtins read the runtime's one table (builtin::socket_constant over SBCL's
# grovel).  Every row here is OS-independent by construction: differential
# against perl on the same host, or a consistency / source check, never a
# number of one OS.
test_sock('setsockopt / getsockopt round trips, raw and IO::Socket::INET loopback, shutdown HOW, a sockaddr of another family (#6701)',
    'use Socket qw(:DEFAULT IPPROTO_TCP IPPROTO_IP TCP_NODELAY); use IO::Socket::INET; use POSIX qw(EAFNOSUPPORT EINVAL);
     socket(my $s, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die "socket: $!";
     sub rt { my ($lvl, $opt, $val, $name, $fmt) = @_; $fmt ||= "i";
       my $ok = setsockopt($s, $lvl, $opt, $val); my $g = getsockopt($s, $lvl, $opt);
       print "$name ", ($ok ? 1 : "fail"), " ", (defined $g ? join(",", unpack($fmt, $g)) : "undef"), "\n" }
     rt(SOL_SOCKET, SO_REUSEADDR, 1, "SO_REUSEADDR"); rt(SOL_SOCKET, SO_KEEPALIVE, 1, "SO_KEEPALIVE");
     rt(SOL_SOCKET, SO_KEEPALIVE, 0, "SO_KEEPALIVE-off"); rt(SOL_SOCKET, SO_RCVBUF, 65536, "SO_RCVBUF");
     rt(SOL_SOCKET, SO_SNDBUF, 65536, "SO_SNDBUF"); rt(IPPROTO_TCP, TCP_NODELAY, 1, "TCP_NODELAY");
     rt(SOL_SOCKET, SO_LINGER, pack("ii", 1, 7), "SO_LINGER", "ii"); rt(SOL_SOCKET, SO_BROADCAST, 1, "SO_BROADCAST");
     rt(IPPROTO_IP, IP_TTL, 33, "IP_TTL"); rt(IPPROTO_IP, IP_TOS, 16, "IP_TOS");
     print "SO_TYPE ", unpack("i", getsockopt($s, SOL_SOCKET, SO_TYPE)) == SOCK_STREAM ? "STREAM" : "other",
           " SO_ERROR ", unpack("i", getsockopt($s, SOL_SOCKET, SO_ERROR)), "\n";
     bind($s, sockaddr_in(0, INADDR_LOOPBACK)) or die "bind: $!"; listen($s, SOMAXCONN) or die "listen: $!";
     my ($port) = sockaddr_in(getsockname($s));
     socket(my $c, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     connect($c, sockaddr_in($port, INADDR_LOOPBACK)) or die "connect: $!";
     my $peer = accept(my $a, $s) or die "accept: $!";
     print "accept ", sockaddr_family($peer) == AF_INET ? "AF_INET" : "other", " ", inet_ntoa((sockaddr_in($peer))[1]), "\n";
     syswrite($c, "hi\n"); my $l = <$a>; print "raw $l";
     print "shutdown WR ", (shutdown($c, SHUT_WR) ? 1 : 0), " eof ", (defined(<$a>) ? 0 : 1), "\n";
     print "shutdown 7 ", (shutdown($a, 7) ? 1 : ($! == EINVAL ? "EINVAL" : 0 + $!)), " RDWR ", (shutdown($a, SHUT_RDWR) ? 1 : 0), "\n";
     socket(my $b, PF_INET, SOCK_STREAM, getprotobyname("tcp")) or die;
     print "bind in6 ", (bind($b, pack_sockaddr_in6(0, "\0" x 16)) ? 1 : ($! == EAFNOSUPPORT ? "EAFNOSUPPORT" : 0 + $!)), "\n";
     print "connect short ", (connect($b, "x") ? 1 : ($! == EINVAL ? "EINVAL" : 0 + $!)), "\n";
     my $srv = IO::Socket::INET->new(Listen => 5, LocalAddr => "127.0.0.1", LocalPort => 0, ReuseAddr => 1, Proto => "tcp") or die "srv: $@";
     my $cli = IO::Socket::INET->new(PeerAddr => "127.0.0.1", PeerPort => $srv->sockport, Proto => "tcp") or die "cli: $@";
     my $acc = $srv->accept or die "acc"; print $cli "via INET\n"; $cli->flush; my $m = <$acc>; print "INET $m";
     print "INET ", $srv->sockdomain == AF_INET ? "AF_INET" : "other", " ", $srv->socktype == SOCK_STREAM ? "STREAM" : "other",
           " ", $srv->protocol == IPPROTO_TCP ? "TCP" : "other", " ", $acc->peerhost, "\n";
     my $u = IO::Socket::INET->new(Proto => "udp", LocalAddr => "127.0.0.1", LocalPort => 0) or die "udp: $@";
     print "UDP ", $u->socktype == SOCK_DGRAM ? "DGRAM" : "other", " ", $u->protocol == IPPROTO_UDP ? "UDP" : "other", "\n";');

test_sock('Socket: every constant the OS sees has perl\'s value on this host (#6701)',
    'use Socket ();
     for my $n (qw(PF_INET PF_INET6 PF_UNIX PF_UNSPEC AF_INET AF_INET6 AF_UNIX AF_UNSPEC SOCK_STREAM SOCK_DGRAM SOCK_RAW
                   SOL_SOCKET SO_REUSEADDR SO_KEEPALIVE SO_BROADCAST SO_ERROR SO_RCVBUF SO_SNDBUF SO_TYPE SO_LINGER
                   SO_RCVTIMEO SO_SNDTIMEO SHUT_RD SHUT_WR SHUT_RDWR IPPROTO_IP IPPROTO_TCP IPPROTO_UDP IPPROTO_ICMP IPPROTO_IPV6 TCP_NODELAY
                   IP_TOS IP_TTL SO_REUSEPORT IPV6_V6ONLY)) {
       no strict "refs"; my $v = eval { &{"Socket::$n"}() }; print "$n ", defined $v ? $v : "dies", "\n" }');

is(run_cl('use Socket qw(:DEFAULT IPPROTO_TCP IPPROTO_IP TCP_NODELAY);
           my @bad = grep { builtin::socket_constant($_) != eval "Socket::$_()" }
             qw(AF_INET AF_INET6 AF_UNIX AF_UNSPEC SOCK_STREAM SOCK_DGRAM SOCK_RAW SOL_SOCKET SO_REUSEADDR SO_TYPE
                SO_ERROR SO_BROADCAST SO_SNDBUF SO_RCVBUF SO_KEEPALIVE SO_LINGER SO_RCVTIMEO SO_SNDTIMEO TCP_NODELAY IPPROTO_IP IPPROTO_TCP
                IPPROTO_UDP SHUT_RD SHUT_WR SHUT_RDWR);
           print "differ: @bad\n";
           print PF_INET == AF_INET && PF_UNIX == AF_UNIX ? "pf=af\n" : "pf!=af\n";
           print eval { builtin::socket_constant("SO_NOSUCH"); 1 } ? "lived\n" : ($@ =~ /SO_NOSUCH is not a socket constant/ ? "died naming it\n" : "died: $@");'),
   "differ: \npf=af\ndied naming it\n",
   'Socket\'s constants ARE the runtime\'s socket table; an unknown name dies (#6701, rule 12)');

# --- core IO::Socket::IP loads and works (#6635 + #6646, s552d) -----------------
# It imports sockaddr_family / IPV6_V6ONLY / SO_REUSEPORT from Socket and dup2
# from POSIX (main died at the import).  Loopback listen / connect / accept, and
# its own dup2 path: socket() on an object that has a descriptor re-makes the
# socket ONTO that number, and the object then connects through it.
test_sock('core IO::Socket::IP: loopback listen / connect / accept, and its socket() re-made by dup2 (#6635 #6646)',
    'use IO::Socket::IP; use Socket qw(AF_INET SOCK_STREAM pack_sockaddr_in inet_aton);
     my $srv = IO::Socket::IP->new(LocalHost => "127.0.0.1", LocalPort => 0, Listen => 5, ReuseAddr => 1) or die "srv: $@";
     print "listen ", $srv->sockhost, " ", ($srv->sockdomain == AF_INET ? "AF_INET" : "other"), "\n";
     my $port = $srv->sockport;
     my $cli = IO::Socket::IP->new(PeerHost => "127.0.0.1", PeerPort => $port, Type => SOCK_STREAM) or die "cli: $@";
     my $acc = $srv->accept or die "accept: $!";
     print $cli "hello via IP\n"; $cli->flush; my $l = <$acc>; print "got $l";
     print $acc "reply\n"; $acc->flush; my $r = <$cli>; print "cli got $r", "peer ", $acc->peerhost, "\n";
     close $cli; close $acc;
     my $s = IO::Socket::IP->new(LocalHost => "127.0.0.1", LocalPort => 0, Proto => "tcp") or die "s: $@";
     my $fd = fileno($s); $s->socket(AF_INET, SOCK_STREAM, 0) or die "re-socket: $!";
     print "same fd ", (fileno($s) == $fd ? 1 : 0), "\n";
     $s->connect(pack_sockaddr_in($port, inet_aton("127.0.0.1"))) or die "connect: $!";
     my $a2 = $srv->accept or die; syswrite($s, "after dup2\n"); my $l2 = <$a2>; print "got $l2";
     my $dead = IO::Socket::IP->new(LocalHost => "127.0.0.1", LocalPort => 0, Proto => "tcp") or die;
     my $dport = $dead->sockport; close $dead;
     print "refused ", (IO::Socket::IP->new(PeerHost => "127.0.0.1", PeerPort => $dport, Proto => "tcp") ? "connected" : "failed"), "\n";');

# --- a socket is a BYTE handle: the octets ON THE WIRE (#7400, s555f) ----------
# The peer is real perl in a child, because PCL on both ends hid it: the stream
# had SBCL's default UTF-8, so print / syswrite / send put c3 b8 on the wire for
# \xf8 and a PCL sysread decoded the same way.  On the base "peer got" and recv
# show two octets for one, and the reads give U+263A as one character.
test_sock('a socket carries octets: send / syswrite / print / recv / sysread / readline against a perl peer, datagrams, a :utf8 layer (#7400)',
    'use strict; use Socket; $| = 1; my $perl = ' . "'$^X'" . ';' . <<'PL');
my $con = 'socket(my $c,AF_INET,SOCK_STREAM,0); connect($c, pack_sockaddr_in($ARGV[0], INADDR_LOOPBACK)) or die;';
sub srv { my ($code) = @_; socket(my $s, AF_INET, SOCK_STREAM, 0) or die; bind($s, pack_sockaddr_in(0, INADDR_LOOPBACK)) or die; listen($s, 1) or die;
  my ($port) = unpack_sockaddr_in(getsockname($s)); my $pid = fork; if (!$pid) { exec $perl, "-MSocket", "-e", $con . $code, $port; exit 1 }
  accept(my $a, $s) or die; return ($a, $pid) }
my $m = "A\xf8\x84"; my @warn; local $SIG{__WARN__} = sub { push @warn, $_[0] =~ /^(Wide character in \w+)/ };
for my $how (qw(send syswrite print wide layer)) {
  my ($a, $pid) = srv('my $b = ""; 1 while sysread($c, $b, 100, length $b); print "peer got ", unpack("H*", $b), "\n"');
  if ($how eq "send") { print "n=", send($a, $m, 0), "\n" } elsif ($how eq "syswrite") { print "n=", syswrite($a, $m), "\n" }
  elsif ($how eq "print") { print $a $m } elsif ($how eq "wide") { print $a "\x{263a}\xe9" } else { binmode $a, ":utf8"; print $a "\x{263a}\xe9" }
  close $a; waitpid $pid, 0; print "$how done\n";
}
print "warned: @warn\n";
for my $how (qw(recv sysread readline layer)) {
  my ($a, $pid) = srv('syswrite $c, "A\xf8\xe2\x98\xba\n";'); my $r; waitpid $pid, 0;
  if ($how eq "recv") { recv($a, $r, 100, 0) } elsif ($how eq "sysread") { sysread($a, $r, 100) } elsif ($how eq "readline") { $r = <$a> }
  else { close $a; ($a, $pid) = srv('syswrite $c, "\xe2\x98\xba\xc3\xa9\n";'); waitpid $pid, 0; binmode $a, ":encoding(UTF-8)"; $r = <$a> }
  print "$how ", join(",", map { sprintf "%x", ord } split //, $r), "\n";
}
socket(my $u, AF_INET, SOCK_DGRAM, 0) or die; bind($u, pack_sockaddr_in(0, INADDR_LOOPBACK)) or die; my $to = getsockname($u);
socket(my $v, AF_INET, SOCK_DGRAM, 0) or die; bind($v, pack_sockaddr_in(0, INADDR_LOOPBACK)) or die;
for my $d ($m, "", join("", map chr, 0 .. 255)) { my $r = "old"; my $n = send($v, $d, 0, $to); my $f = recv($u, $r, 1000, 0);
  print "dgram $n ", length($r), " ", ($r eq $d ? "same" : "differ"), " ", ($f eq getsockname($v) ? "from ok" : "from no"), "\n" }
print defined(eval { send($v, "\x{263a}", 0, $to) }) ? "sent\n" : $@ =~ /^(Wide character in send)/ ? "$1\n" : "died $@";
PL

{
    open my $fh, '<', "$project_root/lib/Socket.pm" or die "lib/Socket.pm: $!";
    my @typed = grep { /^\s*use constant (?:AF|PF|SOCK|SOL|SO|IPPROTO|SHUT|TCP|IP|IPV6)_\w+\s*=>\s*\d/ } <$fh>;
    is(join('', @typed), '', 'lib/Socket.pm types no socket number the OS sees: they come from builtin::socket_constant or the per-OS table (#6701)');
}

# --- AF_UNIX addresses (s555l, #7427, #7522) --------------------------------
# sockaddr_un decided by its argument COUNT (one either way), so a scalar
# sockaddr_un($path) unpacked and IO::Socket::UNIX->new answered undef; and
# accept / recv / getsockname / getpeername packed every address as IPv4, so
# they failed on a local socket.
test_sock('sockaddr_un packs in scalar and unpacks in list context; the builtins answer a local address',
    'use Socket; my $f = "/tmp/pcl-un1.$$";
     my $a = sockaddr_un($f); my ($p) = sockaddr_un($a);
     print length($a), " ", ($p eq $f ? "same" : "differs"), " ", sockaddr_family($a) == AF_UNIX ? "unix" : "other", "\n";
     for my $c (sub { my $x = sockaddr_un() }, sub { my @x = sockaddr_un(1, 2) }, sub { my @x = sockaddr_un("/tmp/x") }) {
       eval { $c->() }; print $@ =~ s/ at .*//sr, "\n";
     }
     socket(my $s, AF_UNIX, SOCK_STREAM, 0) or die; print bind($s, sockaddr_un($f)) ? "bound" : "no $!", "\n"; listen($s, 1);
     socket(my $c, AF_UNIX, SOCK_STREAM, 0) or die; print connect($c, sockaddr_un($f)) ? "conn" : "no $!", "\n";
     my $from = accept(my $n, $s); print $from ? length $from : "accept: $!", "\n";
     print((sockaddr_un(getsockname $s))[0] eq $f ? "name\n" : "no name\n"); print((sockaddr_un(getpeername $c))[0] eq $f ? "peer\n" : "no peer\n");
     print length(getsockname $s) - length($f), " ", length(getsockname $c), " ", length(getpeername $n), "\n"; unlink $f;');

test_sock('IO::Socket::UNIX: listener, client, accept, hostpath / peerpath, datagrams, refusals, the Domain form',
    'use IO::Socket; my $d = "/tmp/pcl-un2.$$"; mkdir $d; my $p = "$d/s";
     sub r { print join(" ", map { defined $_ ? $_ =~ s/\Q$d\E/D/gr : "undef" } @_), "\n" }
     my $l = IO::Socket::UNIX->new(Local => $p, Listen => 1); r($l ? ref $l : "undef $!"); r($l->hostpath, $l->sockdomain == AF_UNIX);
     r(IO::Socket::UNIX->new(Local => $p, Listen => 1) ? "obj" : "undef $!");
     my $c = IO::Socket::UNIX->new(Peer => $p); r($c ? ref $c : "undef $!"); my $a = $l->accept; r($a ? ref $a : "undef $!");
     r("[" . $c->peerpath . "][" . $c->hostpath . "][" . $a->peerpath . "][" . $a->hostpath . "]");
     print $c "hello\n"; print "got ", scalar <$a>; print $a "back\n"; print "got ", scalar <$c>; close $a; r(defined(scalar <$c>) ? "more" : "eof");
     close $l; r(-e $p ? "still" : "gone"); unlink $p; r(IO::Socket::UNIX->new($p) ? "obj" : "undef $!");
     my $g = IO::Socket->new(Domain => AF_UNIX, Local => $p, Listen => 1); r($g ? ref $g : "undef $!");
     my $u = IO::Socket::UNIX->new(Type => SOCK_DGRAM, Local => "$d/u"); my $v = IO::Socket::UNIX->new(Type => SOCK_DGRAM, Local => "$d/v", Peer => "$d/u");
     $v->send("dg"); my $b = ""; my $f = $u->recv($b, 100); r($b, (sockaddr_un($f))[0]);
     r(IO::Socket::UNIX->new(Listen => 1) ? "obj" : "undef $!"); r(IO::Socket::UNIX->new(Local => "$d/no/s", Listen => 1) ? "obj" : "undef $!");
     unlink glob "$d/*"; rmdir $d;');

# #7903 #7904 (s555b): a failing socket builtin is UNDEF ("" is recv's success
# on a connected stream; shutdown has 0 for a failing system call), with EBADF
# for a closed handle, ENOTSOCK for a file.
test_sock('a failing socket builtin answers undef and sets $! (#7903 #7904)', <<'PERL');
use Socket; $SIG{PIPE} = "IGNORE"; $| = 1; my $f = "/tmp/pcl_sock_fail_$$"; open my $fh, "+>", $f or die; open my $c, "<", $f; close $c; unlink $f;
socket my $cs, PF_INET, SOCK_STREAM, 0; close $cs; socket my $k, PF_INET, SOCK_STREAM, 0; my ($n, $b);
my $addr = sockaddr_in(1, INADDR_LOOPBACK);
sub row { my ($l, $c) = @_; $! = 0; my $r = $c->(); print "$l ", defined $r ? "[" . length($r) . "]" : "undef", " ", $! + 0, "\n" }
for (["closed", $c], ["file", $fh], ["closed socket", $cs]) { my ($w, $h) = @$_; print "$w\n";
  row(accept => sub { accept $n, $h }); row(bind => sub { bind $h, $addr }); row(connect => sub { connect $h, $addr }); row(listen => sub { listen $h, 1 });
  row(peer => sub { getpeername $h }); row(name => sub { getsockname $h }); row(getopt => sub { getsockopt $h, 1, 3 }); row(setopt => sub { setsockopt $h, 1, 2, 1 });
  row(recv => sub { recv $h, $b, 2, 0 }); row(send => sub { send $h, "x", 0 }); row(shutdown => sub { shutdown $h, 0 }); }
row(peer => sub { getpeername $k }); row(shutdown => sub { shutdown $k, 0 }); row(family => sub { socket $n, 99, 1, 0 });
socket my $s, PF_INET, SOCK_STREAM, 0; bind $s, sockaddr_in(0, INADDR_LOOPBACK); listen $s, 1;
socket my $a, PF_INET, SOCK_STREAM, 0; connect $a, getsockname $s or die; accept my $x, $s or die; send $a, "hi", 0;
row(recv => sub { recv $x, $b, 9, 0 }); print "$b\n"; shutdown $a, 1; row(eof => sub { recv $x, $b, 9, 0 }); print "[$b]\n";
PERL

done_testing();
