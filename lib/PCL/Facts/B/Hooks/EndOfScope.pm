# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCL FACTS OVERLAY for B::Hooks::EndOfScope (task #2878; docs/shipped-modules.md
# "Facts overlays").  Declarations only: PCL reads this beside the module's
# source; the module still runs and installs the real subs.
package B::Hooks::EndOfScope;

# The prototype-fact walk passes over every module under `B::` (perl's
# compiler backend modules hold no prototype that changes how a CALLER
# parses), and so over this one too -- PCL's own must-win shim
# (lib/B/Hooks/EndOfScope.pm) and the real module alike, whose `(&)`
# arrives at BEGIN time by a computed glob copy from ::PP or ::XS (#6645).
# Without the fact, namespace::clean's `on_scope_end { ... };` runs its
# block AT ONCE as an expression and queues the block's value.
sub on_scope_end (&);

our @EXPORT = qw(on_scope_end);
our @EXPORT_OK = qw(on_scope_end);

1;
