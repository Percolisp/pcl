# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module with its OWN import that installs a `(&@)` sub into its caller
# (List::Gen's shape, S3 of docs/static-parse-limits-review-s512.md): no
# static reading of this file knows `twice_each` -- Pl/t/detect-01.t (s552a).
package AskPerlImport;
use strict; use warnings;
sub import {
    my $caller = caller;
    no strict 'refs';
    *{"${caller}::twice_each"} = sub (&@) { my $c = shift; map { $c->($_) } @_ };
}
1;
