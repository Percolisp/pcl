# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module whose import is a GLOB-ASSIGNED closure (List::Gen::Lazy's shape:
# `for my $method (qw(import VERSION)) { *$method = sub { ... } }`), asked for
# with an argument only that import reads, `use AskPerlStar '*'`: the static
# reading sees no `sub import` and no record of '*', and the `(&@)` sub the
# import installs is known under another name -- Pl/t/detect-01.t (s552a).
package AskPerlStar;
use strict; use warnings;
sub _twice (&@) { my $c = shift; map { $c->($_) } @_ }
for my $method (qw(import)) {
    no strict 'refs';
    *$method = sub {
        my ($class, @what) = @_;
        my $caller = caller;
        *{"${caller}::twice_each"} = \&_twice if grep { $_ eq '*' } @what;
    };
}
1;
