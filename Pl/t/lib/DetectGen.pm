# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module that GENERATES its `()` constants through a helper and exports
# them by name (CPAN Data::Float's `_mk_constant` shape, task #4793): no
# static reading of this file knows `gen_max`, so a program that imports it
# is parsed without its prototype -- Pl/t/detect-01.t.
package DetectGen;
use strict; use warnings;
use Exporter 'import';
our @EXPORT_OK;
sub _mk_constant ($$) {
    my ($name, $value) = @_;
    no strict 'refs';
    *{__PACKAGE__ . "::" . $name} = sub () { $value };
    push @EXPORT_OK, $name;
}
_mk_constant("gen_max", 1023);
1;
