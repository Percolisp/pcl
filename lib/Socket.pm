# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module is XS.  This shim is found BEFORE @INC is
# searched, so a PERL5LIB or -I copy of the real module cannot shadow it
# (task #2462, docs/ir-spec.md 9, docs/shipped-modules.md).

# PCL shim for the (XS) Socket module.
#
# Per CLAUDE.md §9a, address handling is *module behaviour*, so it lives here:
# the constants are the OS's own numbers (from the runtime's socket table, the
# few SBCL does not grovel from a per-OS table below: s552d, #6701), and the address
# pack/unpack helpers (inet_aton/inet_ntoa/sockaddr_in/…) are pure Perl built on
# pack/unpack — PCL transpiles them like user code.  The runtime only implements
# the genuine core builtins (socket/bind/connect/accept/…), which take these
# already-packed sockaddr byte-strings.  See docs/socket-impl-plan.md.

package Socket;
use strict;
use Exporter q{import};
require Carp;
require Scalar::Util;

# perl 5.40's Socket (#1689): core IO::Socket says `use Socket 1.3`,
# IO::Socket::IP 1.97, Net::Ping 2.007.  The shim's export list is a SUBSET of
# that version's (docs/not-supported.md ns-socket-subset): a name it lacks
# dies at the IMPORT, naming the name -- loudly, never silently.
our $VERSION = '2.038';

our @EXPORT = qw(
    PF_INET PF_INET6 PF_UNIX PF_UNSPEC AF_INET AF_INET6 AF_UNIX AF_UNSPEC
    SOCK_STREAM SOCK_DGRAM SOCK_RAW
    SOL_SOCKET SO_REUSEADDR SO_KEEPALIVE SO_BROADCAST SO_ERROR
    SO_RCVBUF SO_SNDBUF SO_TYPE SO_LINGER SO_RCVTIMEO SO_SNDTIMEO
    SOMAXCONN SHUT_RD SHUT_WR SHUT_RDWR
    INADDR_ANY INADDR_BROADCAST INADDR_LOOPBACK INADDR_NONE
    inet_aton inet_ntoa
    sockaddr_in pack_sockaddr_in unpack_sockaddr_in
    sockaddr_un pack_sockaddr_un unpack_sockaddr_un
    IP_TOS IP_TTL
    sockaddr_family sockaddr_in6 pack_sockaddr_in6 unpack_sockaddr_in6
    SO_REUSEPORT SO_PROTOCOL
);

# perl 5.40 Socket's :crlf tag (#6635): the line-end bytes, as subs and variables.
our @CRLF = qw(CR LF CRLF $CR $LF $CRLF);

# perl 5.40 Socket's :addrinfo tag, in its order (#6146: core Net::Ping
# imports getnameinfo and calls getaddrinfo).
our @ADDRINFO = qw(
    getaddrinfo getnameinfo
    AI_ADDRCONFIG AI_ALL AI_CANONIDN AI_CANONNAME AI_IDN
    AI_IDN_ALLOW_UNASSIGNED AI_IDN_USE_STD3_ASCII_RULES AI_NUMERICHOST
    AI_NUMERICSERV AI_PASSIVE AI_V4MAPPED
    NI_DGRAM NI_IDN NI_IDN_ALLOW_UNASSIGNED NI_IDN_USE_STD3_ASCII_RULES
    NI_NAMEREQD NI_NOFQDN NI_NUMERICHOST NI_NUMERICSERV
    NIx_NOHOST NIx_NOSERV
    EAI_ADDRFAMILY EAI_AGAIN EAI_BADFLAGS EAI_BADHINTS EAI_FAIL EAI_FAMILY
    EAI_NODATA EAI_NONAME EAI_PROTOCOL EAI_SERVICE EAI_SOCKTYPE EAI_SYSTEM
);

our @EXPORT_OK = (@EXPORT, qw(IPPROTO_IP IPPROTO_TCP IPPROTO_UDP TCP_NODELAY IPPROTO_ICMP IPPROTO_IPV6 IPV6_V6ONLY inet_pton inet_ntop), @ADDRINFO, @CRLF);

our %EXPORT_TAGS = (addrinfo => [@ADDRINFO], crlf => [@CRLF], all => [@EXPORT_OK]);

# --- The OS's numbers (s552d, #6701) ------------------------------------------
# Every constant SBCL's sb-bsd-sockets grovels from the platform's headers comes
# from the runtime's ONE socket table (builtin::socket_constant; the socket
# builtins read the same table), never a number typed here: setsockopt /
# getsockopt hand LEVEL and OPTNAME to the system call as they are, so a Linux
# number on macOS set another option (SOL_SOCKET is 1 on Linux, 0xffff there).
# Asked once per name, at the first call; a name this platform's grovel lacks
# dies at the CALL with perl's text for a macro the platform does not define.
# PF_x is AF_x on every system the socket API runs on.
my %SYS;
sub _sys {
    my ($name) = @_;
    return $SYS{$name} if exists $SYS{$name};
    my $v = builtin::socket_constant($name);
    Carp::croak("Your vendor has not defined Socket macro $name, used") if !defined $v;
    return $SYS{$name} = $v;
}
sub AF_INET      () { _sys('AF_INET') }
sub AF_INET6     () { _sys('AF_INET6') }
sub AF_UNIX      () { _sys('AF_UNIX') }
sub AF_UNSPEC    () { _sys('AF_UNSPEC') }
sub PF_INET      () { _sys('AF_INET') }
sub PF_INET6     () { _sys('AF_INET6') }
sub PF_UNIX      () { _sys('AF_UNIX') }
sub PF_UNSPEC    () { _sys('AF_UNSPEC') }   # socketpair($a, $b, AF_UNIX, SOCK_STREAM, PF_UNSPEC): the doc idiom
sub SOCK_STREAM  () { _sys('SOCK_STREAM') }
sub SOCK_DGRAM   () { _sys('SOCK_DGRAM') }
sub SOCK_RAW     () { _sys('SOCK_RAW') }
sub SOL_SOCKET   () { _sys('SOL_SOCKET') }
sub SO_REUSEADDR () { _sys('SO_REUSEADDR') }
sub SO_TYPE      () { _sys('SO_TYPE') }
sub SO_ERROR     () { _sys('SO_ERROR') }
sub SO_BROADCAST () { _sys('SO_BROADCAST') }
sub SO_SNDBUF    () { _sys('SO_SNDBUF') }
sub SO_RCVBUF    () { _sys('SO_RCVBUF') }
sub SO_KEEPALIVE () { _sys('SO_KEEPALIVE') }
sub SO_LINGER    () { _sys('SO_LINGER') }
sub SO_RCVTIMEO  () { _sys('SO_RCVTIMEO') }
sub SO_SNDTIMEO  () { _sys('SO_SNDTIMEO') }
sub SHUT_RD      () { _sys('SHUT_RD') }
sub SHUT_WR      () { _sys('SHUT_WR') }
sub SHUT_RDWR    () { _sys('SHUT_RDWR') }
sub IPPROTO_IP   () { _sys('IPPROTO_IP') }
sub IPPROTO_TCP  () { _sys('IPPROTO_TCP') }
sub IPPROTO_UDP  () { _sys('IPPROTO_UDP') }
sub IPPROTO_ICMP () { _sys('IPPROTO_ICMP') }
sub IPPROTO_IPV6 () { _sys('IPPROTO_IPV6') }
sub TCP_NODELAY  () { _sys('TCP_NODELAY') }

# --- The options SBCL's sb-bsd-sockets does not grovel (#6635) ---------------
# core IO::Socket::IP imports SO_REUSEPORT and IPV6_V6ONLY, IO::Socket asks
# SO_PROTOCOL, Net::Ping IP_TOS and IP_TTL.  setsockopt / getsockopt hand LEVEL
# and OPTNAME to the system call as they are (cl/pcl-runtime.lisp
# %p-setsockopt-impl), so these are the OS's own numbers, per OS, from its
# headers; on an OS not listed (or one whose
# headers lack the name) the name stays declared and dies when CALLED, with
# perl's text for a macro the platform does not define.
my %OS_MACRO = (
    linux  => { SO_REUSEPORT => 15,         # <asm-generic/socket.h>
                SO_PROTOCOL  => 38,         # <asm-generic/socket.h>
                IPV6_V6ONLY  => 26,         # <linux/in6.h>
                IP_TOS => 1, IP_TTL => 2,   # <linux/in.h>
                SOMAXCONN    => 4096 },     # <bits/socket.h> (glibc 2.31+; a listen backlog the kernel clamps)
    darwin => { SO_REUSEPORT => 0x0200,     # <sys/socket.h> (it has no SO_PROTOCOL)
                IPV6_V6ONLY  => 27,         # <netinet6/in6.h>
                IP_TOS => 3, IP_TTL => 4,   # <netinet/in.h>
                SOMAXCONN    => 128 },      # <sys/socket.h>
);
my $OS_MACRO = $OS_MACRO{$^O} || {};
sub _os_macro {
    return $OS_MACRO->{$_[0]} if exists $OS_MACRO->{$_[0]};
    Carp::croak("Your vendor has not defined Socket macro $_[0], used");
}
sub SO_REUSEPORT () { _os_macro('SO_REUSEPORT') }
sub SO_PROTOCOL  () { _os_macro('SO_PROTOCOL') }
sub IPV6_V6ONLY  () { _os_macro('IPV6_V6ONLY') }
sub IP_TOS       () { _os_macro('IP_TOS') }
sub IP_TTL       () { _os_macro('IP_TTL') }
sub SOMAXCONN    () { _os_macro('SOMAXCONN') }

# --- :crlf --------------------------------------------------------------------
sub CR   () { "\015" }
sub LF   () { "\012" }
sub CRLF () { "\015\012" }
our ($CR, $LF, $CRLF) = (CR(), LF(), CRLF());

# --- getaddrinfo / getnameinfo (#6146) -----------------------------------------
# perl's :addrinfo interface, IPv4 only.  The flags and error codes are the
# Linux values, and stay typed here (s552d): the shim's own getaddrinfo /
# getnameinfo below are their only consumer -- no system call sees them -- so
# they are PCL's vocabulary on every OS and differ from perl's only when printed
# on another OS (docs/not-supported.md ns-socket-subset).  An error is a dualvar (the EAI code and gai_strerror's text),
# success the dualvar 0 / "".  Names resolve through the core gethostbyname /
# gethostbyaddr and services through getservbyname / getservbyport, as
# inet_aton above does.  An IPv6 address (a literal, a family-10 hint for a
# name, an AF_INET6 sockaddr) needs the C resolver PCL does not reach: it DIES
# at the call (docs/not-supported.md ns-socket-subset).
use constant AI_PASSIVE     => 1;
use constant AI_CANONNAME   => 2;
use constant AI_NUMERICHOST => 4;
use constant AI_ADDRCONFIG  => 32;
use constant AI_NUMERICSERV => 1024;
use constant AI_V4MAPPED    => 8;
use constant AI_ALL         => 16;
use constant AI_IDN         => 64;
use constant AI_CANONIDN    => 128;
use constant NI_IDN         => 32;
use constant NI_NUMERICHOST => 1;
use constant NI_NUMERICSERV => 2;
use constant NI_NOFQDN      => 4;
use constant NI_NAMEREQD    => 8;
use constant NI_DGRAM       => 16;
use constant NIx_NOHOST     => 1;
use constant NIx_NOSERV     => 2;
use constant EAI_BADFLAGS   => -1;
use constant EAI_NONAME     => -2;
use constant EAI_AGAIN      => -3;
use constant EAI_FAIL       => -4;
use constant EAI_NODATA     => -5;
use constant EAI_FAMILY     => -6;
use constant EAI_SOCKTYPE   => -7;
use constant EAI_SERVICE    => -8;
use constant EAI_ADDRFAMILY => -9;
use constant EAI_SYSTEM     => -11;

# The names perl's :addrinfo lists that this platform does not give: perl
# defines them and dies when one is CALLED, with these texts.
sub _gai_deprecated { Carp::croak("The addrinfo constant $_[0] is deprecated") }
sub AI_IDN_ALLOW_UNASSIGNED     { _gai_deprecated('AI_IDN_ALLOW_UNASSIGNED') }
sub AI_IDN_USE_STD3_ASCII_RULES { _gai_deprecated('AI_IDN_USE_STD3_ASCII_RULES') }
sub NI_IDN_ALLOW_UNASSIGNED     { _gai_deprecated('NI_IDN_ALLOW_UNASSIGNED') }
sub NI_IDN_USE_STD3_ASCII_RULES { _gai_deprecated('NI_IDN_USE_STD3_ASCII_RULES') }

# A macro the platform's headers lack is DECLARED and dies when called --
# perl's Socket AUTOLOAD: `exists &Socket::EAI_BADHINTS` is true, `defined`
# false.  Any other unknown Socket::NAME dies as perl's does.
sub EAI_BADHINTS;
sub EAI_PROTOCOL;
my %MISSING = map { $_ => 1 } qw(EAI_BADHINTS EAI_PROTOCOL);
our $AUTOLOAD;
sub AUTOLOAD {
    (my $name = $AUTOLOAD) =~ s/.*:://;
    return if $name eq 'DESTROY';
    Carp::croak($MISSING{$name} ? "Your vendor has not defined Socket macro $name, used"
                                : "$name is not a valid Socket macro");
}

my %GAI_TEXT = (
    -1 => 'Bad value for ai_flags',            -2 => 'Name or service not known',
    -3 => 'Temporary failure in name resolution',
    -4 => 'Non-recoverable failure in name resolution',
    -5 => 'No address associated with hostname', -6 => 'ai_family not supported',
    -7 => 'ai_socktype not supported',         -8 => 'Servname not supported for ai_socktype',
    -9 => 'Address family for hostname not supported', -11 => 'System error',
);

sub _gai_err { Scalar::Util::dualvar($_[0], $_[0] ? $GAI_TEXT{$_[0]} : '') }

sub _no_ipv6 {
    die "Socket::$_[0]: IPv6 is not supported by PCL's Socket (docs/not-supported.md ns-socket-subset)\n";
}

# The (socktype, protocol) pairs one address answers with, glibc's rule.
sub _gai_kinds {
    my ($socktype, $protocol, $service) = @_;
    return [$socktype, $protocol || ($socktype == SOCK_STREAM ? IPPROTO_TCP
                                    : $socktype == SOCK_DGRAM ? IPPROTO_UDP : 0)]
        if $socktype;
    return [SOCK_STREAM, IPPROTO_TCP] if $protocol == IPPROTO_TCP;
    return [SOCK_DGRAM,  IPPROTO_UDP] if $protocol == IPPROTO_UDP;
    return [SOCK_RAW, $protocol] if $protocol;
    return ([SOCK_STREAM, IPPROTO_TCP], [SOCK_DGRAM, IPPROTO_UDP],
            (defined $service && length $service ? () : [SOCK_RAW, 0]));
}

# The port SERVICE names for a socket type, or undef.
sub _gai_port {
    my ($service, $socktype, $flags) = @_;
    return 0 unless defined $service && length $service;
    return $service if $service =~ /^\d+$/;
    return undef if $flags & AI_NUMERICSERV;
    return undef if $socktype == SOCK_RAW;
    my $port = (getservbyname($service, $socktype == SOCK_DGRAM ? 'udp' : 'tcp'))[2];
    return $port;
}

# The IPv4 addresses HOST names: (ERRCODE) or (0, CANONNAME, ADDR...).
sub _gai_hosts {
    my ($host, $flags, $family) = @_;
    if (!defined $host || !length $host) {
        return (0, undef, $flags & AI_PASSIVE ? INADDR_ANY() : INADDR_LOOPBACK());
    }
    if ($host =~ /^(\d{1,3})\.(\d{1,3})\.(\d{1,3})\.(\d{1,3})$/
        && $1 < 256 && $2 < 256 && $3 < 256 && $4 < 256) {
        return (EAI_ADDRFAMILY) if $family == AF_INET6;
        return (0, $host, pack('C4', $1, $2, $3, $4));
    }
    _no_ipv6('getaddrinfo') if $host =~ /:/ || $family == AF_INET6;
    return (EAI_NONAME) if $flags & AI_NUMERICHOST;
    my ($name, undef, undef, undef, @addrs) = gethostbyname($host);
    return (EAI_NONAME) unless @addrs;
    return (0, $name, @addrs);
}

sub getaddrinfo {
    my ($host, $service, $hints) = @_;
    $hints ||= {};
    my $flags  = $hints->{flags} || 0;
    my $family = $hints->{family} || AF_UNSPEC;
    return _gai_err(EAI_NONAME)
        if (!defined $host || !length $host) && (!defined $service || !length $service);
    return _gai_err(EAI_FAMILY) if $family != AF_UNSPEC && $family != AF_INET && $family != AF_INET6;
    my ($err, $canon, @addrs) = _gai_hosts($host, $flags, $family);
    return _gai_err($err) if $err;
    my @res;
    my $svc_err = 0;
    for my $kind (_gai_kinds($hints->{socktype} || 0, $hints->{protocol} || 0, $service)) {
        my $port = _gai_port($service, $kind->[0], $flags);
        if (!defined $port) { $svc_err = 1; next }
        for my $a (@addrs) {
            push @res, { family => AF_INET, socktype => $kind->[0], protocol => $kind->[1],
                         addr => pack_sockaddr_in($port, $a),
                         canonname => (!@res && $flags & AI_CANONNAME) ? $canon : undef };
        }
    }
    return _gai_err($flags & AI_NUMERICSERV ? EAI_NONAME : EAI_SERVICE) if !@res && $svc_err;
    return (_gai_err(0), @res);
}

sub getnameinfo {
    my ($sockaddr, $flags, $xflags) = @_;
    $flags ||= 0;
    $xflags ||= 0;
    return _gai_err(EAI_FAMILY) unless defined $sockaddr && length($sockaddr) >= 2;
    my $fam = unpack 'S', $sockaddr;
    _no_ipv6('getnameinfo') if $fam == AF_INET6;
    return _gai_err(EAI_FAMILY) unless $fam == AF_INET && length($sockaddr) >= 16;
    my ($port, $addr) = unpack_sockaddr_in($sockaddr);
    my ($host, $serv);
    if (!($xflags & NIx_NOHOST)) {
        if ($flags & NI_NUMERICHOST) {
            $host = inet_ntoa($addr);
        } else {
            $host = scalar gethostbyaddr($addr, AF_INET);
            return _gai_err(EAI_NONAME) if !defined $host && ($flags & NI_NAMEREQD);
            if (defined $host) { $host =~ s/\..*// if $flags & NI_NOFQDN }
            else               { $host = inet_ntoa($addr) }
        }
    }
    if (!($xflags & NIx_NOSERV)) {
        $serv = $flags & NI_NUMERICSERV ? "$port"
              : (scalar getservbyport($port, $flags & NI_DGRAM ? 'udp' : 'tcp')) // "$port";
    }
    return (_gai_err(0), $host, $serv);
}

# Well-known IPv4 addresses, as 4-byte packed strings.
sub INADDR_ANY       { pack 'N', 0x00000000 }
sub INADDR_LOOPBACK  { pack 'N', 0x7F000001 }
sub INADDR_BROADCAST { pack 'N', 0xFFFFFFFF }
sub INADDR_NONE      { pack 'N', 0xFFFFFFFF }

# --- Address conversion -----------------------------------------------------

# inet_aton(STRING) -> 4-byte packed address (or undef).  A dotted quad is
# packed directly; any other name goes to the host database the way the real
# Socket's inet_aton does -- through the core gethostbyname (task #2093), so
# "localhost", /etc/hosts names and DNS all resolve, and a miss is undef.
sub inet_aton {
    my ($host) = @_;
    return undef unless defined $host;
    if ($host =~ /^(\d{1,3})\.(\d{1,3})\.(\d{1,3})\.(\d{1,3})$/) {
        return undef if $1 > 255 || $2 > 255 || $3 > 255 || $4 > 255;
        return pack 'C4', $1, $2, $3, $4;
    }
    my $addr = scalar gethostbyname($host);
    return defined $addr && length($addr) == 4 ? $addr : undef;
}

# inet_ntoa(PACKED) -> "a.b.c.d"
sub inet_ntoa {
    my ($addr) = @_;
    return undef unless defined $addr && length($addr) == 4;
    return join '.', unpack 'C4', $addr;
}

# --- sockaddr_in ------------------------------------------------------------
# struct sockaddr_in: family (native short, S) . port (network short, n)
#                     . addr (4 bytes, a4) . 8 bytes pad (x8)  = 16 bytes.

sub pack_sockaddr_in {
    my ($port, $addr) = @_;
    $addr = "\0\0\0\0" unless defined $addr && length($addr) == 4;
    return pack 'S n a4 x8', AF_INET, $port, $addr;
}

sub unpack_sockaddr_in {
    my ($sockaddr) = @_;
    my ($family, $port, $addr) = unpack 'S n a4', $sockaddr;
    return ($port, $addr);
}

# sockaddr_in(SOCKADDR) in list context unpacks; sockaddr_in(PORT, ADDR) packs.
sub sockaddr_in {
    if (@_ == 1) {
        return unpack_sockaddr_in($_[0]);
    }
    return pack_sockaddr_in($_[0], $_[1]);
}

# --- sockaddr_un (AF_UNIX) --------------------------------------------------
# struct sockaddr_un: family (native short, S) . path (NUL-padded to 108).  A
# path that BEGINS with a NUL is a Linux abstract name: exactly its own length,
# and it may hold NULs.  The rules and the messages are Socket.xs's.

sub pack_sockaddr_un {
    my ($path) = @_;
    Carp::croak('Undefined path for Socket::pack_sockaddr_un') if !defined $path;
    _bytes_arg('pack_sockaddr_un', $path);
    my $len = length $path;
    if ($len > 108) {
        Carp::carp("Path length ($len) is longer than maximum supported length (108) and will be truncated");
        $path = substr($path, 0, 108);
    }
    return pack 'S a*', AF_UNIX, $path if $len > 1 && substr($path, 0, 1) eq "\0";
    return pack 'S a108', AF_UNIX, $path;
}

sub unpack_sockaddr_un {
    my ($sockaddr) = @_;
    Carp::croak('Undefined address for Socket::unpack_sockaddr_un') if !defined $sockaddr;
    my $family = length $sockaddr < 2 ? ord $sockaddr : unpack 'S', $sockaddr;
    Carp::croak("Bad address family for Socket::unpack_sockaddr_un, got $family, should be " . AF_UNIX)
        if $family != AF_UNIX;
    my $path = length $sockaddr > 2 ? substr($sockaddr, 2) : '';
    $path =~ s/\0.*//s if substr($path, 0, 1) ne "\0";
    return $path;
}

# By CONTEXT, as perl's own (#7427): a list unpacks, a scalar packs.  Both take
# ONE argument, so a count cannot tell them apart -- `my $a = sockaddr_un($path)`
# and `bind($s, sockaddr_un($path))` (a builtin's address argument is scalar)
# unpacked the path, and IO::Socket::UNIX could not make a socket.
sub sockaddr_un {
    if (wantarray) {
        Carp::croak('usage:   (filename) = sockaddr_un(sun_sv)') if @_ != 1;
        return unpack_sockaddr_un(@_);
    }
    Carp::croak('usage:   sun_sv = sockaddr_un(filename)') if @_ != 1;
    return pack_sockaddr_un(@_);
}

# --- sockaddr_family (#6635: core IO::Socket::IP imports it, IO::Socket calls it)
# The family of any packed sockaddr: its first native short.
sub sockaddr_family {
    my ($sockaddr) = @_;
    my $len = defined $sockaddr ? length $sockaddr : 0;
    Carp::croak("Bad arg length for Socket::sockaddr_family, length is $len, should be at least 2") if $len < 2;
    return unpack 'S', $sockaddr;
}

# --- sockaddr_in6 (byte strings only: PCL's socket builtins are IPv4 / AF_UNIX)
# struct sockaddr_in6: family (S) . port (n) . flowinfo (N) . addr (a16)
#                      . scope_id (native 32-bit, L) = 28 bytes.
sub _bytes_arg {
    my ($what, $s) = @_;
    Carp::croak("Wide character in Socket::$what") if $s =~ /[^\x00-\xFF]/;
    return $s;
}

sub pack_sockaddr_in6 {
    my ($port, $addr, $scope_id, $flowinfo) = @_;
    Carp::croak('Undefined address for Socket::pack_sockaddr_in6') if !defined $addr;
    _bytes_arg('pack_sockaddr_in6', $addr);
    Carp::croak('Bad arg length Socket::pack_sockaddr_in6, length is ' . length($addr) . ', should be 16')
        if length($addr) != 16;
    $port = defined $port ? int($port) : 0;
    Carp::carp('Port number above 0xFFFF, will be truncated to ' . ($port & 0xFFFF) . ' for Socket::pack_sockaddr_in6')
        if $port > 0xFFFF;
    return pack 'S n N a16 L', AF_INET6, $port & 0xFFFF, ($flowinfo || 0) & 0xFFFFFFFF, $addr,
                ($scope_id || 0) & 0xFFFFFFFF;
}

sub unpack_sockaddr_in6 {
    my ($sin6) = @_;
    $sin6 = '' if !defined $sin6;
    my $len = length $sin6;
    Carp::croak("Bad arg length for Socket::unpack_sockaddr_in6, length is $len, should be 28") if $len != 28;
    my ($family, $port, $flowinfo, $addr, $scope_id) = unpack 'S n N a16 L', $sin6;
    Carp::croak("Bad address family for Socket::unpack_sockaddr_in6, got $family, should be " . AF_INET6)
        if $family != AF_INET6;
    return wantarray ? ($port, $addr, $scope_id, $flowinfo) : $addr;
}

sub sockaddr_in6 {              # perl's own, by context
    if (wantarray) {
        Carp::croak('usage:   (port,in6addr,scope_id,flowinfo) = sockaddr_in6(sin6_sv)') if @_ != 1;
        return unpack_sockaddr_in6(@_);
    }
    Carp::croak('usage:   sin6_sv = sockaddr_in6(port,in6addr,[scope_id,[flowinfo]])') if @_ < 2 || @_ > 4;
    return pack_sockaddr_in6(@_);
}

# --- inet_pton / inet_ntop (#6635: Mojo::Util imports inet_pton) -------------
# The C library's text forms, ported (glibc inet_pton4 / inet_pton6 /
# inet_ntop6): a dotted quad of exactly four decimal parts with no leading
# zero; an IPv6 text of at most eight groups of at most four hex digits, one
# `::`, an optional dotted-quad tail.  A malformed text answers undef.
sub _pton4 {
    my ($s) = @_;
    return undef if $s !~ /\A(0|[1-9][0-9]{0,2})\.(0|[1-9][0-9]{0,2})\.(0|[1-9][0-9]{0,2})\.(0|[1-9][0-9]{0,2})\z/;
    return undef if $1 > 255 || $2 > 255 || $3 > 255 || $4 > 255;
    return pack 'C4', $1, $2, $3, $4;
}

sub _pton6 {
    my ($s) = @_;
    return undef if !length $s;
    my $i = 0;
    if (substr($s, 0, 1) eq ':') {
        return undef if substr($s, 1, 1) ne ':';
        $i = 1;
    }
    my ($out, $colonp, $curtok, $digits, $val) = ('', undef, $i, 0, 0);
    while ($i < length $s) {
        my $ch = substr($s, $i++, 1);
        if ($ch =~ /[0-9A-Fa-f]/) {
            return undef if $digits == 4;
            $val = ($val << 4) | hex $ch;
            $digits++;
            next;
        }
        if ($ch eq ':') {
            $curtok = $i;
            if (!$digits) {
                return undef if defined $colonp;
                $colonp = length $out;
                next;
            }
            return undef if $i == length $s;
            return undef if length($out) + 2 > 16;
            $out .= pack 'n', $val;
            ($digits, $val) = (0, 0);
            next;
        }
        if ($ch eq '.' && length($out) + 4 <= 16) {
            my $v4 = _pton4(substr($s, $curtok));
            if (defined $v4) { $out .= $v4; $digits = 0; $i = length $s; last }
        }
        return undef;
    }
    if ($digits) {
        return undef if length($out) + 2 > 16;
        $out .= pack 'n', $val;
    }
    if (defined $colonp) {
        return undef if length $out == 16;
        substr($out, $colonp, 0) = "\0" x (16 - length $out);
    }
    return length $out == 16 ? $out : undef;
}

sub inet_pton {
    my ($af, $host) = @_;
    $af = defined $af ? int($af) : 0;
    Carp::croak("Bad address family for Socket::inet_pton, got $af, should be either AF_INET or AF_INET6")
        if $af != AF_INET && $af != AF_INET6;
    $host = '' if !defined $host;
    $host =~ s/\0.*//s;                       # the C string ends at its first NUL
    return $af == AF_INET ? _pton4($host) : _pton6($host);
}

sub inet_ntop {
    my ($af, $addr) = @_;
    $addr = '' if !defined $addr;
    _bytes_arg('inet_ntop', $addr);
    $af = defined $af ? int($af) : 0;
    my $len = length $addr;
    if ($af == AF_INET) {
        Carp::croak("Bad address length for Socket::inet_ntop on AF_INET; got $len, should be 4") if $len != 4;
        return join '.', unpack 'C4', $addr;
    }
    Carp::croak("Bad address family for Socket::inet_ntop, got $af, should be either AF_INET or AF_INET6")
        if $af != AF_INET6;
    Carp::croak("Bad address length for Socket::inet_ntop on AF_INET6; got $len, should be 16") if $len != 16;
    my @w = unpack 'n8', $addr;
    my ($best, $bestlen, $cur, $curlen) = (-1, 0, -1, 0);
    for my $k (0 .. 7) {
        if ($w[$k] == 0) {
            if ($cur == -1) { ($cur, $curlen) = ($k, 1) } else { $curlen++ }
        } elsif ($cur != -1) {
            ($best, $bestlen) = ($cur, $curlen) if $best == -1 || $curlen > $bestlen;
            $cur = -1;
        }
    }
    ($best, $bestlen) = ($cur, $curlen) if $cur != -1 && ($best == -1 || $curlen > $bestlen);
    $best = -1 if $best != -1 && $bestlen < 2;
    my $t = '';
    for my $k (0 .. 7) {
        if ($best != -1 && $k >= $best && $k < $best + $bestlen) {
            $t .= ':' if $k == $best;
            next;
        }
        $t .= ':' if $k;
        if ($k == 6 && $best == 0 && ($bestlen == 6 || ($bestlen == 5 && $w[5] == 0xFFFF))) {
            $t .= join '.', unpack 'C4', substr($addr, 12, 4);
            last;
        }
        $t .= sprintf '%x', $w[$k];
    }
    $t .= ':' if $best != -1 && $best + $bestlen == 8;
    return $t;
}

1;
