# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module that GENERATES its `()` constants through a helper (Data::Float's
# `_mk_constant` shape, as Pl/t/lib/DetectGen.pm) and, when the test names a
# marker file, writes to it at LOAD -- its own @INC included.  The row of the
# owner's guarantee (Pl/t/detect-01.t, s552a): without
# --ask-perl-about-imports the transpiler executes no user code, so the marker
# is never written at transpile time; with it, the child perl loads this file
# once and the answer cache keeps the next transpile from loading it again.
package AskPerlGen;
use strict; use warnings;
use Exporter 'import';
our @EXPORT_OK;
BEGIN {
    my $mark = $ENV{PCL_ASKPERL_TEST_MARK};
    if (defined $mark && length $mark) {
        open my $m, '>>', $mark or die "AskPerlGen: $mark: $!";
        print $m "loaded\n", map { "INC $_\n" } @INC;
        close $m;
    }
}
sub _mk_constant ($$) {
    my ($name, $value) = @_;
    no strict 'refs';
    *{__PACKAGE__ . "::" . $name} = sub () { $value };
    push @EXPORT_OK, $name;
}
_mk_constant("ask_max", 1023);
1;
