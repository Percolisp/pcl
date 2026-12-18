# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# An ORDINARY Exporter module whose every exported name the static reading
# sees (a sub with its prototype, a variable), and which writes a marker file
# at LOAD when the test names one: a line importing from it is RESOLVED, so
# --ask-perl-about-imports never asks perl about it -- Pl/t/detect-01.t (s552a).
package AskPerlPlain;
use strict; use warnings;
use Exporter 'import';
our @EXPORT_OK = qw(plain_f $plain_v);
our $plain_v = 7;
BEGIN {
    my $mark = $ENV{PCL_ASKPERL_TEST_MARK};
    if (defined $mark && length $mark) {
        open my $m, '>>', $mark or die "AskPerlPlain: $mark: $!";
        print $m "plain loaded\n";
        close $m;
    }
}
sub plain_f ($) { "f($_[0])" }
1;
