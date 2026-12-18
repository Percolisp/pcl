# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# A module that takes longer to load than the asking child may run: the child
# is killed at the timeout, the static reading stands, and one STDERR line
# says so (Pl/t/detect-01.t runs it with a short PCL_ASK_PERL_TIMEOUT).
package AskPerlSleeps;
sleep 30;
1;
