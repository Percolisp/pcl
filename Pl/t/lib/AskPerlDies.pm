# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module that dies at load: --ask-perl-about-imports cannot get an answer,
# so the static reading stands and one STDERR line says so (Pl/t/detect-01.t).
package AskPerlDies;
die "AskPerlDies refuses to load\n";
1;
