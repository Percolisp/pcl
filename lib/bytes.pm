# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: must-win -- the real module reaches its functions through &CORE::
# under a hint-bits import PCL does not read (docs/not-supported.md
# ns-use-bytes).
#
# bytes.pm's callable functions (task #6984): bytes::substr / ord / chr /
# index / rindex.  bytes::length is the runtime's (it is also `length` inside
# `use bytes`).  The PRAGMA is the compiler's: a `use bytes` line loads nothing,
# so perl's "the functions are there after `use bytes ()`" is served by the
# runtime's self-loading stubs, which require this file on the first call.
#
# The rule is the pragma's own (docs/ir-spec.md 3.2h2): a string holding a
# character above 255 is its UTF-8 octets, any other string IS its octets.

package bytes;

our $VERSION = '1.09';

$bytes::hint_bits = 0x0000_0008;

sub import   { }
sub unimport { }

# The octets of a string, as characters 0-255.
sub _octets {
    my $s = $_[0];
    utf8::encode($s) if defined $s && $s =~ /[^\x00-\xff]/;
    return $s;
}

sub chr :prototype(_) { return CORE::chr((@_ ? $_[0] : $_) & 255) }

sub ord :prototype(_) { return CORE::ord(_octets(@_ ? $_[0] : $_)) }

sub index :prototype($$;$) {
    return @_ > 2 ? CORE::index(_octets($_[0]), _octets($_[1]), $_[2])
                  : CORE::index(_octets($_[0]), _octets($_[1]));
}

sub rindex :prototype($$;$) {
    return @_ > 2 ? CORE::rindex(_octets($_[0]), _octets($_[1]), $_[2])
                  : CORE::rindex(_octets($_[0]), _octets($_[1]));
}

# `substr` inside the pragma's region is the runtime's byte twin; the
# 4-argument form writes the caller's string through $_[0], as perl's does.
sub substr :prototype($$;$$) {
    use bytes;
    return @_ > 3 ? CORE::substr($_[0], $_[1], $_[2], $_[3])
         : @_ > 2 ? CORE::substr($_[0], $_[1], $_[2])
         :          CORE::substr($_[0], $_[1]);
}

1;
