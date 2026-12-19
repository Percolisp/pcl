# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module whose import installs a sub under each NAME it is given, as
# Class::Constant's does: `use AskPerlNamed EACH;` passes the STRING "EACH" --
# perl compiles the whole `use` line before the import runs, so the name the
# line imports is not yet a sub in its own list.  The sub takes a block
# (`(&@)`), so only perl's answer parses its calls -- Pl/t/detect-01.t (s552a).
package AskPerlNamed;
sub import {
    my ($class, @names) = @_;
    my $caller = caller;
    for my $name (@names) {
        no strict 'refs';
        *{"${caller}::$name"} = sub (&@) { my $c = shift; join ",", map { $c->($_) } @_ };
    }
}
1;
