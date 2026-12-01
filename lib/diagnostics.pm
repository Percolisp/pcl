# Copyright (c) 2025-2026 the PCL authors
# This is free software; you can redistribute it and/or modify it under the
# same terms as the Perl 5 programming language system itself.
# SPDX-License-Identifier: Artistic-1.0-Perl OR GPL-1.0-or-later

# pcl-shim: diagnostics -- a no-op pragma (s545c, task #5889).
#
# perl's own diagnostics.pm reads perldiag.pod from $Config{privlibexp} at its
# load and compiles ONE sub of ~1,100 arms (~150 KB of text, one substitution
# per message) through eval STRING; it then explains every warning and every
# uncaught die on STDERR.  Under PCL the eval'd sub exhausts SBCL's compiler
# heap (measured: 1 GB gone after 37 s, before the first statement), so this
# shim stands in: what reaches STDOUT and the exit status is perl's, the long
# explanations on STDERR are not provided (docs/not-supported.md
# ns-diagnostics-explanations).  Kept from perl's import: `$^W = 1`, and the
# names enable / disable.  The flags (-verbose, -traceonly, ...) are accepted.
package diagnostics;

our $VERSION = '1.40';

sub import  { $^W = 1; return }
sub enable  { $^W = 1; return }
sub disable { return }

1;
