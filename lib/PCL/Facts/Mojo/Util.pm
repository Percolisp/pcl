# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# PCL FACTS OVERLAY for Mojo::Util (task #6849; docs/shipped-modules.md
# "Facts overlays").  Declarations only: PCL reads this beside the real
# module's source; the real module still runs and installs the real subs.
package Mojo::Util;

# Mojo::Util installs this one by a CALL at load time
# (`monkey_patch(__PACKAGE__, 'steady_time', MONOTONIC ? sub () {...} :
# \&Time::HiRes::time)`; both arms have the empty prototype), which a static
# parse does not run.  Without it `steady_time + $after` (Mojo::Reactor::Poll)
# hands `+ $after` to the sub as an argument, and every timer is due at once.
sub steady_time ();

# Installed the same way as aliases of MIME::Base64's two functions, with
# their prototypes.
sub b64_decode ($);
sub b64_encode ($;$);

1;
