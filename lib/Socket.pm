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
# the constants mirror the platform C values (Linux x86_64), and the address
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
    SO_RCVBUF SO_SNDBUF SO_TYPE SO_LINGER
    SOMAXCONN SHUT_RD SHUT_WR SHUT_RDWR
    INADDR_ANY INADDR_BROADCAST INADDR_LOOPBACK INADDR_NONE
    IPPROTO_TCP IPPROTO_UDP IPPROTO_IP TCP_NODELAY
    inet_aton inet_ntoa
    sockaddr_in pack_sockaddr_in unpack_sockaddr_in
    sockaddr_un pack_sockaddr_un unpack_sockaddr_un
    IP_TOS IP_TTL
);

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

our @EXPORT_OK = (@EXPORT, qw(IPPROTO_ICMP IPPROTO_IPV6), @ADDRINFO);

our %EXPORT_TAGS = (addrinfo => [@ADDRINFO], all => [@EXPORT_OK]);

# --- Address / protocol families --------------------------------------------
use constant PF_INET   => 2;
use constant PF_INET6  => 10;
use constant PF_UNIX   => 1;
use constant AF_INET   => 2;
use constant AF_INET6  => 10;
use constant AF_UNIX   => 1;
use constant AF_UNSPEC => 0;
use constant PF_UNSPEC => 0;   # socketpair($a, $b, AF_UNIX, SOCK_STREAM, PF_UNSPEC): the doc idiom

# --- Socket types -----------------------------------------------------------
use constant SOCK_STREAM => 1;
use constant SOCK_DGRAM  => 2;
use constant SOCK_RAW    => 3;

# --- Option levels / names (SOL_SOCKET) -------------------------------------
use constant SOL_SOCKET   => 1;
use constant SO_REUSEADDR => 2;
use constant SO_TYPE      => 3;
use constant SO_ERROR     => 4;
use constant SO_BROADCAST => 6;
use constant SO_SNDBUF    => 7;
use constant SO_RCVBUF    => 8;
use constant SO_KEEPALIVE => 9;
use constant SO_LINGER    => 13;

# --- Misc -------------------------------------------------------------------
use constant SOMAXCONN => 4096;
use constant SHUT_RD   => 0;
use constant SHUT_WR   => 1;
use constant SHUT_RDWR => 2;

use constant IPPROTO_IP  => 0;
use constant IPPROTO_TCP => 6;
use constant IPPROTO_UDP => 17;
use constant TCP_NODELAY => 1;

# --- IP-level options (Net::Ping imports these; Linux values) --------------
use constant IP_TOS       => 1;
use constant IP_TTL       => 2;
use constant IPPROTO_ICMP => 1;
use constant IPPROTO_IPV6 => 41;

# --- getaddrinfo / getnameinfo (#6146) -----------------------------------------
# perl's :addrinfo interface, IPv4 only.  The flags and error codes are the
# Linux values; an error is a dualvar (the EAI code and gai_strerror's text),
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
# struct sockaddr_un: family (native short, S) . path (NUL-padded, up to ~108).

sub pack_sockaddr_un {
    my ($path) = @_;
    $path = '' unless defined $path;
    return pack 'S a108', AF_UNIX, $path;
}

sub unpack_sockaddr_un {
    my ($sockaddr) = @_;
    my ($family, $path) = unpack 'S Z108', $sockaddr;
    return $path;
}

sub sockaddr_un {
    if (@_ == 1) {
        return unpack_sockaddr_un($_[0]);
    }
    return pack_sockaddr_un($_[0]);
}

1;
